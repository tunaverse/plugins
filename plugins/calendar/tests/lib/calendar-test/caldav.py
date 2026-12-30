"""A CalDAV server for tests: it can be slow, wrong and hostile on request.

Prints its port, then serves until stopped. POST /_ctl/... changes what it
serves and GET /_ctl/log lists the requests made, both without a password.
"""
import base64
import datetime
import http.server
import ssl
import sys
import threading
import time
import urllib.parse
from xml.sax.saxutils import escape

lock = threading.Lock()
state = {}
log = []
released = threading.Event()
held = threading.Event()


def reset():
    state.clear()
    state.update(user="robin", password="correct-horse-battery", revision=1,
                 calendars={}, modes={}, down=False)
    del log[:]
    released.set()
    released.clear()
    held.clear()


reset()

NS = ('xmlns:d="DAV:" xmlns:c="urn:ietf:params:xml:ns:caldav" '
      'xmlns:a="http://apple.com/ns/ical/" '
      'xmlns:s="http://calendarserver.org/ns/"')
PRINCIPAL = "/dav/principals/robin/"
HOME = "/dav/calendars/robin/"


def multistatus(body, token=None):
    extra = "<d:sync-token>%s</d:sync-token>" % token if token else ""
    return ('<?xml version="1.0" encoding="utf-8"?><d:multistatus %s>%s%s'
            '</d:multistatus>' % (NS, body, extra)).encode()


def response(href, props, status=None):
    if status:
        return ("<d:response><d:href>%s</d:href><d:status>HTTP/1.1 %s</d:status>"
                "</d:response>" % (escape(href), status))
    return ("<d:response><d:href>%s</d:href><d:propstat><d:prop>%s</d:prop>"
            "<d:status>HTTP/1.1 200 OK</d:status></d:propstat></d:response>"
            % (escape(href), props))


def authorization():
    """Returns the header that signs in to the server."""
    return "Basic " + base64.b64encode(("%s:%s" % (state["user"], state["password"])).encode()).decode()


def token_of(calendar):
    return "http://sync.example/%d" % calendar["revision"]


class Handler(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *arguments):
        pass

    def answer(self, status, body=b"", headers=()):
        self.send_response(status)
        for name, value in headers:
            self.send_header(name, value)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def body(self):
        length = int(self.headers.get("Content-Length") or 0)
        return self.rfile.read(length)

    def control(self, data):
        url = urllib.parse.urlsplit(self.path)
        parts = [urllib.parse.unquote(p) for p in url.path.split("/")[2:]]
        query = dict(urllib.parse.parse_qsl(url.query, keep_blank_values=True))
        # Waits for a held request without the lock a served one takes.
        if parts[0] == "held":
            return self.answer(200 if held.wait(30) else 408)
        if parts[0] == "is-held":
            return self.answer(200 if held.is_set() else 404)
        with lock:
            what = parts[0]
            if what == "reset":
                reset()
            elif what == "log":
                return self.answer(200, "\n".join(log).encode())
            elif what == "clear-log":
                del log[:]
            elif what == "up":
                state["down"] = False
            elif what == "release":
                held.clear()
                released.set()
            elif what == "get":
                event = state["calendars"].get(parts[1], {}).get("events", {}).get(parts[2])
                if event is None:
                    return self.answer(404)
                return self.answer(200, event[1].encode("utf-8", "surrogateescape"))
            elif what == "names":
                calendar = state["calendars"].get(parts[1], {})
                return self.answer(200, "\n".join(sorted(calendar.get("events", {}))).encode())
            elif what == "user":
                state["user"] = query["value"]
            elif what == "password":
                state["password"] = query["value"]
            elif what == "mode":
                if query.get("value", "") == "":
                    state["modes"].pop(query["key"], None)
                else:
                    state["modes"][query["key"]] = query["value"]
            elif what == "calendar":
                name = parts[1]
                if query.get("gone"):
                    state["calendars"].pop(name, None)
                    released.set()
                else:
                    calendar = state["calendars"].setdefault(
                        name, dict(events={}, gone={}, revision=1))
                    calendar.update(
                        name=query.get("name", name), color=query.get("color"),
                        writable=query.get("writable", "1") == "1",
                        shared=query.get("shared", "0") == "1")
            elif what == "event":
                calendar = state["calendars"][parts[1]]
                calendar["revision"] += 1
                revision = calendar["revision"]
                if self.command == "DELETE" or query.get("gone"):
                    calendar["events"].pop(parts[2], None)
                    calendar["gone"][parts[2]] = revision
                else:
                    calendar["events"][parts[2]] = (revision, data.decode("utf-8", "surrogateescape"))
                    calendar["gone"].pop(parts[2], None)
            elif what == "many":
                calendar = state["calendars"][parts[1]]
                template = data.decode()
                first = datetime.date(int(query.get("year", "2027")), 1, 1)
                for i in range(int(query["count"])):
                    calendar["revision"] += 1
                    day = first + datetime.timedelta(days=i % int(query.get("days", "300")))
                    calendar["events"]["many-%d.ics" % i] = (
                        calendar["revision"],
                        template.replace("@I@", str(i)).replace("@D@", day.strftime("%Y%m%d"))
                        .replace("@H@", "%02d" % (8 + i % 10)))
        self.answer(200)

    def fault(self):
        """Returns whether a fault the test asked for answered the request."""
        modes = state["modes"]
        for key, wanted in list(modes.items()):
            if not key.startswith("at "):
                continue
            method, fragment = key[3:].split(" ", 1)
            if self.command != method or fragment not in self.path:
                continue
            kind, _, argument = wanted.partition(" ")
            if kind == "close":
                self.close_connection = True
            elif kind == "error":
                self.answer(403, ('<?xml version="1.0"?><d:error xmlns:d="DAV:"><d:%s/></d:error>'
                                  % argument).encode())
            elif kind == "status":
                self.answer(int(argument), b"go away", [("Retry-After", "120")])
            elif kind == "redirect":
                self.answer(301, b"", [("Location", argument)])
            elif kind == "huge":
                self.send_response(207)
                self.send_header("Content-Length", str(100 * 1024 * 1024))
                self.end_headers()
                piece = b" " * 65536
                try:
                    for _ in range(1600):
                        self.wfile.write(piece)
                except OSError:
                    pass
            elif kind == "endless":
                self.send_response(207)
                self.send_header("Transfer-Encoding", "chunked")
                self.end_headers()
                pause = float(argument or 0)
                try:
                    while True:
                        self.wfile.write(b"1000\r\n" + b" " * 4096 + b"\r\n")
                        time.sleep(pause)
                except OSError:
                    pass
                self.close_connection = True
            elif kind == "body":
                self.answer(207, argument.encode())
            elif kind == "page":
                self.answer(200, argument.encode(), [("ETag", '"page"')])
            return True
        return False

    # What becomes of the request the "cut" mode names, "N:WHERE" or
    # "METHOD:WHERE": "before"
    # and "after" close the connection without and after doing what was
    # asked, "mid" sends half an answer; "down-before" and "down-after" leave
    # the server unreachable from there on.
    def cut(self):
        cut = state["modes"].get("cut")
        if cut:
            at, where = cut.split(":")
            with lock:
                # A method name cuts the first request of it, once.
                if at == self.command:
                    state["modes"].pop("cut")
                elif not at.isdigit() or int(at) != len(log):
                    return None
                state["down"] = where.startswith("down")
                return where.replace("down-", "")
        return None

    def half(self):
        self.send_response(207)
        self.send_header("Content-Length", "4000")
        self.end_headers()
        self.wfile.write(b"<?xml version=\"1.0\"?><d:multi")
        self.wfile.flush()
        self.close_connection = True

    def handle_method(self):
        data = self.body()
        if self.path.startswith("/_ctl/"):
            return self.control(data)
        given = self.headers.get("Authorization")
        kind = "#multiget" if b"calendar-multiget" in data else ""
        with lock:
            log.append("%s %s%s %s %s" % (self.command, self.path, kind, self.headers.get("Host"),
                                          "auth" if given else "none"))
            down = state["down"]
        if down:
            self.close_connection = True
            return
        cut = self.cut()
        if cut == "before":
            self.close_connection = True
            return
        if cut == "late":
            released.clear()
            held.set()
            released.wait(30)
        if cut == "error":
            return self.answer(500, b"something broke")
        if self.fault():
            return
        if given != authorization():
            # A server that has been told a password can say it back.
            text = state["modes"].get("echo", "")
            return self.answer(401, text.encode(),
                               [("WWW-Authenticate", 'Basic realm="test %s"' % text)])
        hold = state["modes"].get("hold")
        if hold and hold.split(" ", 1)[0] == self.command and hold.split(" ", 1)[1] in self.path:
            state["modes"].pop("hold")
            released.clear()
            held.set()
            released.wait(30)
        with lock:
            status, body, headers = self.serve(data)
            # As a client's library sends a request again over a connection
            # that broke before the answer, the request is done twice and the
            # second answer sent.
            if state["modes"].get("twice") == self.command:
                status, body, headers = self.serve(data)
        if cut == "after":
            self.close_connection = True
            return
        if cut == "mid":
            return self.half()
        # Done, and answered with an error all the same, or with a page that is
        # no answer to it.
        if cut == "error-after":
            return self.answer(500, b"something broke")
        if cut == "junk":
            return self.answer(207 if self.command in ("PROPFIND", "REPORT") else 200, b"<html>sign in</html>")
        if self.command in ("PUT", "DELETE") and state["modes"].get("yes"):
            status = 201
        self.answer(status, body, headers)

    def precondition(self, event, etag):
        match = self.headers.get("If-Match")
        if self.headers.get("If-None-Match") == "*" and event is not None:
            return False
        if match is not None and not (self.command == "DELETE" and "loose-delete" in state["modes"]):
            return event is not None and match == etag(event[0])
        return True

    def write(self, calendar, name, data, etag):
        modes = state["modes"]
        event = calendar["events"].get(name)
        if not calendar["writable"]:
            return 403, b'<d:error xmlns:d="DAV:"><d:need-privileges/></d:error>', []
        if not self.precondition(event, etag):
            return 412, b"", []
        if self.command == "DELETE":
            if event is None:
                return 404, b"", []
            if "yes" not in modes:
                calendar["revision"] += 1
                del calendar["events"][name]
                calendar["gone"][name] = calendar["revision"]
            return 204, b"", []
        text = data.decode("utf-8", "surrogateescape")
        if "yes" in modes:
            return 201, b"", []
        uid = [line for line in text.splitlines() if line.startswith("UID:")]
        for other, (_, there) in calendar["events"].items():
            if other != name and uid and uid[0] in there.splitlines():
                return 409, b'<d:error xmlns:d="DAV:"><c:no-uid-conflict xmlns:c="urn:ietf:params:xml:ns:caldav"/></d:error>', []
        if "rewrite" in modes:
            text = text.replace("BEGIN:VEVENT\r\n", "BEGIN:VEVENT\r\nX-SERVER:kept\r\n")
        if "drop" in modes:
            text = "".join(line for line in text.splitlines(True) if not line.startswith(modes["drop"]))
        if event is None and "rename" in modes:
            name = "srv-" + name
        calendar["revision"] += 1
        calendar["events"][name] = (calendar["revision"], text)
        calendar["gone"].pop(name, None)
        return 201 if event is None else 204, b"", []

    def etag(self, revision, echo):
        return '"%d%s"' % (revision, echo)

    def serve(self, data):
        if self.command == "OPTIONS":
            return 200, b"", [("DAV", "1, 3, calendar-access" + (", calendar-auto-schedule"
                                                              if "mails" in state["modes"] else ""))]
        if self.command not in ("PROPFIND", "REPORT", "GET", "PUT", "DELETE"):
            return 200, b"", []
        path = urllib.parse.unquote(self.path)
        modes = state["modes"]
        depth = self.headers.get("Depth", "0")
        echo = modes.get("echo", "")
        if path == "/.well-known/caldav":
            return 301, b"", [("Location", "/dav/")]
        if path == "/dav/" or path == "/":
            return 207, multistatus(response(
                path, "<d:current-user-principal><d:href>%s</d:href></d:current-user-principal>"
                % PRINCIPAL)), []
        if path == PRINCIPAL:
            return 207, multistatus(response(
                path, "<c:calendar-home-set><d:href>%s</d:href></c:calendar-home-set>"
                "<c:calendar-user-address-set><d:href>mailto:robin@home.example</d:href>"
                "</c:calendar-user-address-set>" % HOME)), []
        if path == HOME:
            found = response(HOME, "<d:resourcetype><d:collection/></d:resourcetype>")
            for key, calendar in state["calendars"].items():
                if key == modes.get("hidden"):
                    continue
                kind = "<d:collection/><c:calendar/>"
                if calendar["shared"]:
                    kind += "<s:shared/>"
                props = "<d:resourcetype>%s</d:resourcetype><d:displayname>%s</d:displayname>" % (
                    kind, escape(calendar["name"] + echo))
                if calendar["color"]:
                    props += "<a:calendar-color>%s</a:calendar-color>" % escape(calendar["color"])
                props += ('<c:supported-calendar-component-set><c:comp name="VEVENT"/>'
                          '</c:supported-calendar-component-set>')
                props += "<d:current-user-privilege-set><d:privilege><d:read/></d:privilege>"
                if calendar["writable"]:
                    props += "<d:privilege><d:write/></d:privilege>"
                props += "</d:current-user-privilege-set>"
                if "no-sync" not in modes:
                    props += ("<d:supported-report-set><d:supported-report><d:report><d:sync-collection/>"
                              "</d:report></d:supported-report></d:supported-report-set>")
                found += response(HOME + key + "/", props)
            return 207, multistatus(found), []
        if not path.startswith(HOME):
            return 404, b"", []
        key, _, name = path[len(HOME):].partition("/")
        # A calendar the server has moved: its old folder redirects to the new.
        moved = modes.get("moved", "").split(">")
        if key == moved[0]:
            return 301, b"", [("Location", HOME + moved[1] + "/" + urllib.parse.quote(name))]
        calendar = state["calendars"].get(moved[0] if len(moved) > 1 and key == moved[1] else key)
        if calendar is None:
            # Some servers answer for a missing calendar with 207, and say 404 inside.
            if "missing-207" in modes:
                return 207, multistatus(response(HOME + key + "/", "", "404 Not Found")), []
            return 404, b"", []
        base = HOME + key + "/"

        def etag(revision):
            return self.etag(revision, echo)

        if self.command in ("PUT", "DELETE"):
            return self.write(calendar, name, data, etag)

        def listed(item):
            return response(base + urllib.parse.quote(item) + "",
                            "<d:getetag>%s</d:getetag>" % escape(etag(calendar["events"][item][0])))

        if self.command == "GET":
            event = calendar["events"].get(name)
            if event is None:
                return 404, b"", []
            return 200, event[1].encode("utf-8", "surrogateescape"), [] if "noetag" in modes else [("ETag", etag(event[0]))]
        if self.command == "PROPFIND":
            if depth == "0":
                props = "<d:resourcetype><d:collection/><c:calendar/></d:resourcetype>"
                if "no-sync" not in modes:
                    props += "<d:sync-token>%s</d:sync-token>" % token_of(calendar)
                return 207, multistatus(response(base, props)), []
            return 207, multistatus(response(base, "<d:getetag>x</d:getetag>")
                                    + "".join(listed(i) for i in sorted(calendar["events"]))), []
        text = data.decode()
        if "sync-collection" in text:
            if "no-sync" in modes:
                return 501, b"", []
            token = text.split("<d:sync-token>")[1].split("</d:sync-token>")[0]
            if token == "":
                since = 0
            elif "no-changes" in modes:
                since = calendar["revision"]
            elif "refuse-token" in modes:
                return 403, b"", []
            elif token.startswith("http://sync.example/"):
                since = int(token.rsplit("/", 1)[1])
            elif "accept-any-token" in modes:
                since = calendar["revision"]
            else:
                return 403, b"", []
            changes = sorted([(r, i, False) for i, (r, _) in calendar["events"].items() if r > since]
                             + [(r, i, True) for i, r in calendar["gone"].items() if r > since and since > 0])
            limit = int(modes.get("truncate", "0"))
            truncated = limit and len(changes) > limit
            if truncated:
                changes = changes[:limit]
            body = "".join(response(base + urllib.parse.quote(i), "", "404 Not Found") if gone else listed(i)
                           for _, i, gone in changes)
            next_token = token_of(calendar)
            if truncated:
                next_token = "http://sync.example/%d" % changes[-1][0]
                body += response(base, "", "507 Insufficient Storage")
            return 207, multistatus(body, next_token), []
        if "calendar-query" in text:
            return 207, multistatus("".join(listed(i) for i in sorted(calendar["events"])
                                            if "BEGIN:VEVENT" in calendar["events"][i][1])), []
        if "calendar-multiget" in text:
            hrefs = [h.split("</d:href>")[0] for h in text.split("<d:href>")[1:]]
            body = ""
            for href in hrefs:
                item = urllib.parse.unquote(href).rsplit("/", 1)[1]
                event = calendar["events"].get(item)
                if event is None:
                    body += response(href, "", "404 Not Found")
                elif "multiget-forgets" in modes:
                    continue
                else:
                    body += response(href, "<d:getetag>%s</d:getetag><c:calendar-data>%s</c:calendar-data>"
                                     % (escape(etag(event[0])), escape(event[1])))
            return 207, multistatus(body), []
        return 400, b"", []

    do_GET = do_PROPFIND = do_REPORT = do_OPTIONS = do_PUT = do_DELETE = handle_method
    do_POST = do_PROPPATCH = do_MKCALENDAR = do_MOVE = do_COPY = do_LOCK = handle_method


class Server(http.server.ThreadingHTTPServer):
    daemon_threads = True

    def handle_error(self, request, client_address):
        pass


def main():
    server = Server(("127.0.0.1", 0), Handler)
    if len(sys.argv) > 2:
        context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
        context.load_cert_chain(sys.argv[1], sys.argv[2])
        server.socket = context.wrap_socket(server.socket, server_side=True)
    print(server.server_address[1], flush=True)
    server.serve_forever()


# The random histories import this server to watch what is written to it.
if __name__ == "__main__":
    main()
