"""A web server of a domain's mail settings. Its arguments are the
certificate and the key. It prints its port, then each request's headers."""

import gzip
import http.server
import ssl
import sys

ANSWERS = {
    "/ok": (200, b"<clientConfig/>", {}),
    "/none": (404, b"no", {}),
    "/moved": (302, b"", {"Location": "/ok"}),
    "/most": (200, b"x" * 100000, {}),
    "/more": (200, b"x" * 100001, {}),
    "/packed": (200, gzip.compress(b"x" * 500000000), {"Content-Encoding": "gzip"}),
}


class Handler(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        print("%s %s" % (self.path, " ".join(sorted("%s=%s" % (k.lower(), v) for k, v in self.headers.items()))), flush=True)
        status, body, headers = ANSWERS[self.path]
        self.send_response(status)
        for name, value in headers.items():
            self.send_header(name, value)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        try:
            self.wfile.write(body)
        except OSError:
            pass

    def log_message(self, *arguments):
        pass


server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Handler)
context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
context.load_cert_chain(sys.argv[1], sys.argv[2])
server.socket = context.wrap_socket(server.socket, server_side=True)
print(server.server_address[1], flush=True)
server.serve_forever()
