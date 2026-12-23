import http.server
import os
import re
import struct
import sys
import zlib

folder = sys.argv[1]
log = os.path.join(folder, "log")
open(log, "w").close()


def png(width, height):
    def chunk(kind, data):
        return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))
    rows = b"".join(b"\x00" + b"\x46\x82\xb4" * width for _ in range(height))
    return (b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", width, height, 8, 2, 0, 0, 0))
            + chunk(b"IDAT", zlib.compress(rows)) + chunk(b"IEND", b""))


class Pictures(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        with open(log, "a") as f:
            f.write(self.path + " " + " ".join("%s=%s" % (k.lower(), v.replace(" ", "")) for k, v in self.headers.items()) + "\n")
        size = re.search(r"(\d+)x(\d+)\.png", self.path)
        if size is None:
            self.send_error(404)
            return
        if self.path.startswith("/held/"):
            with open(os.path.join(folder, "release")):
                pass
        body = png(int(size[1]), int(size[2]))
        self.send_response(200)
        self.send_header("Content-Type", "image/png")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    do_HEAD = do_POST = do_OPTIONS = do_GET

    def log_message(self, *arguments):
        pass


os.mkfifo(os.path.join(folder, "release"))
server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Pictures)
print(server.server_address[1], flush=True)
server.serve_forever()
