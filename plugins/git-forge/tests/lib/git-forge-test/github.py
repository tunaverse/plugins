import json
import sys
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

routes = []
log = []


class Handler(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def respond(self, status, headers, body):
        data = body.encode()
        self.send_response(status)
        for name, value in headers.items():
            self.send_header(name, value)
        self.send_header("Content-Length", str(len(data)))
        self.end_headers()
        self.wfile.write(data)

    def do_POST(self):
        body = self.rfile.read(int(self.headers.get("Content-Length", 0))).decode()
        if self.path == "/_ctl/route":
            routes.insert(0, json.loads(body))
            return self.respond(200, {}, "")
        if self.path == "/_ctl/reset":
            routes.clear()
            log.clear()
            return self.respond(200, {}, "")
        if self.path == "/_ctl/log":
            return self.respond(200, {}, json.dumps(log))
        request = json.loads(body)
        text = request["query"] + " " + json.dumps(request["variables"], sort_keys=True, separators=(",", ":"))
        log.append({"path": self.path, "authorization": self.headers.get("Authorization", ""), "text": text})
        for route in routes:
            # A write is answered only by a route that names a write.
            if text.startswith("mutation") and not any(part.startswith("mutation") for part in route["match"]):
                continue
            if all(part in text for part in route["match"]):
                if route.get("once"):
                    routes.remove(route)
                time.sleep(route.get("delay", 0))
                return self.respond(route.get("status", 200), route.get("headers") or {}, route["body"])
        self.respond(500, {}, json.dumps({"message": "no answer for this request"}))


server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
print(server.server_address[1], flush=True)
server.serve_forever()
