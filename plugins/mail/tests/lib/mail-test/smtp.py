import base64
import os
import socket
import socketserver
import ssl
import sys
import threading

arguments = sys.argv[1:]
context = None
late = arguments[0] == "--starttls"
if arguments[0] in ("--tls", "--starttls"):
    context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
    context.load_cert_chain(arguments[1], arguments[2])
    arguments = arguments[3:]
folder = arguments[0]
modes = arguments[1:]
sessions = 0
counting = threading.Lock()


def record(number, name, data):
    path = os.path.join(folder, "session-%d.%s" % (number, name))
    with open(path + ".new", "wb") as f:
        f.write(data)
    os.rename(path + ".new", path)


class Session(socketserver.StreamRequestHandler):
    def reply(self, line):
        self.wfile.write((line + "\r\n").encode())
        self.wfile.flush()

    def handle(self):
        global sessions
        with counting:
            number = sessions
            sessions += 1
        mode = modes[min(number, len(modes) - 1)]
        record(number, "start", b"")
        envelope = []
        try:
            if context and not late:
                self.request = context.wrap_socket(self.request, server_side=True)
                self.setup()
            self.converse(number, mode, envelope)
        except OSError:
            pass
        finally:
            record(number, "envelope", "".join(line + "\n" for line in envelope).encode())
            record(number, "done", mode.encode())

    def wait_for_release(self, number):
        release = os.path.join(folder, "session-%d.release" % number)
        os.mkfifo(release)
        record(number, "held", b"")
        with open(release, "rb") as f:
            f.read()

    def drain(self):
        while self.rfile.readline():
            pass

    def converse(self, number, mode, envelope):
        secured = not late
        if mode == "greet554":
            self.reply("554 no service here")
            return
        if mode == "silentgreeting":
            self.drain()
            return
        self.reply("220 fake ESMTP")
        while True:
            line = self.rfile.readline()
            if not line:
                return
            command = line.decode("utf-8", "replace").rstrip("\r\n")
            upper = command.upper()
            if upper.startswith("EHLO"):
                if mode == "silentehlo":
                    self.drain()
                    return
                self.reply("250-fake")
                if not secured:
                    self.reply("250-STARTTLS")
                self.reply({"authbrowser": "250-AUTH XOAUTH2"}.get(mode) or
                           ("250-AUTH PLAIN" if mode.startswith("auth") and secured else "250-8BITMIME"))
                self.reply("250 PIPELINING")
            elif upper == "STARTTLS":
                self.reply("220 go on")
                self.request = context.wrap_socket(self.request, server_side=True)
                self.setup()
                secured = True
            elif upper.startswith("AUTH PLAIN"):
                words = command.split()
                if len(words) < 3:
                    self.reply("334 ")
                    words.append(self.rfile.readline().decode().strip())
                encoded = words[2]
                given = base64.b64decode(encoded).split(b"\0")
                envelope.append("AUTH " + b" ".join(given[1:]).decode())
                if mode == "authecho":
                    self.reply("535 5.7.8 you sent " + given[2].decode())
                elif mode == "authlong":
                    self.reply("535-5.7.8 Not accepted. Learn more at")
                    self.reply("535 5.7.8 https://help.example")
                else:
                    self.reply("535 5.7.8 authentication credentials invalid" if mode == "auth535" else "235 2.7.0 ok")
            elif upper.startswith("MAIL FROM:"):
                envelope.append(command)
                if mode == "silentmail":
                    self.drain()
                    return
                self.reply("550 5.7.1 sender refused" if mode == "mailfrom550" else "250 ok")
            elif upper.startswith("RCPT TO:"):
                envelope.append(command)
                if mode == "silentrcpt":
                    self.drain()
                    return
                self.reply("550 5.1.1 no such user" if mode == "rcpt550" else "250 ok")
            elif upper == "DATA":
                if mode == "data554":
                    self.reply("554 5.3.0 no data accepted")
                    continue
                if mode == "silentdata":
                    self.drain()
                    return
                self.reply("354 go on")
                if mode == "stopreading":
                    threading.Event().wait()
                self.receive_data(number, mode)
                if mode == "dropafterdata":
                    return
                if mode == "gate":
                    self.wait_for_release(number)
                if mode == "hold":
                    while self.rfile.readline():
                        pass
                    return
                if mode == "451afterdata":
                    self.reply("451 4.3.0 queue failure")
                elif mode == "554afterdata":
                    self.reply("554 5.6.0 rejected content")
                elif mode == "554odd":
                    self.reply("554 5.6.0 no \u202eknaht\u202c you")
                elif mode == "299afterdata":
                    self.reply("299 2.0.0 taken, oddly")
                else:
                    self.reply("250 2.0.0 ok queued")
            elif upper == "QUIT":
                if mode == "silentquit":
                    self.drain()
                    return
                self.reply("221 bye")
                return
            else:
                self.reply("250 ok")

    def receive_data(self, number, mode):
        lines = []
        while True:
            line = self.rfile.readline()
            if not line or line in (b".\r\n", b".\n"):
                break
            lines.append(line[1:] if line.startswith(b".") else line)
            if mode == "gateupload" and len(lines) == 100:
                self.wait_for_release(number)
        record(number, "data", b"".join(lines))
        if line:
            record(number, "whole", b"")
        if mode == "hold":
            record(number, "held", b"")


socketserver.ThreadingTCPServer.allow_reuse_address = True
socketserver.ThreadingTCPServer.daemon_threads = True
server = socketserver.ThreadingTCPServer(("127.0.0.1", 0), Session, bind_and_activate=False)
# A session that stops reading must fill the client's buffers soon, which
# a small window does.
if "stopreading" in modes or "gateupload" in modes:
    server.socket.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
server.server_bind()
server.server_activate()
print(server.server_address[1], flush=True)
server.serve_forever()
