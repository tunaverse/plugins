"""An IMAP server that takes no message, for what dovecot cannot be told to
say. Its argument is the certificate, the key, and one of the modes below."""

import base64
import socketserver
import ssl
import sys

context = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
context.load_cert_chain(sys.argv[1], sys.argv[2])
mode = sys.argv[3]

GREETINGS = {
    "disabled": "IMAP4rev1 LOGINDISABLED",
    "browser": "IMAP4rev1 AUTH=XOAUTH2 LOGINDISABLED",
    "nameless": "IMAP4rev1 AUTH=PLAIN SASL-IR NAMESPACE",
}

# The modes that take the password; a server of one of them goes quiet at
# the first command it does not know.
TAKING = ("quiet", "nameless", "flood")


class Session(socketserver.StreamRequestHandler):
    def reply(self, line):
        self.wfile.write((line + "\r\n").encode())
        self.wfile.flush()

    def handle(self):
        try:
            self.request = context.wrap_socket(self.request, server_side=True)
            self.setup()
            self.converse()
        except OSError:
            pass

    def converse(self):
        abilities = GREETINGS.get(mode, "IMAP4rev1 AUTH=PLAIN SASL-IR")
        self.reply("* OK ready")
        while True:
            line = self.rfile.readline().decode("utf-8", "replace").rstrip("\r\n")
            if not line:
                return
            tag, _, command = line.partition(" ")
            print(command.split()[0], flush=True)
            if command == "CAPABILITY":
                self.reply("* CAPABILITY " + abilities)
                self.reply(tag + " OK done")
            elif command.startswith("AUTHENTICATE PLAIN"):
                sent = command.split()[2]
                password = base64.b64decode(sent).split(b"\0")[2].decode()
                if mode in TAKING:
                    self.reply(tag + " OK in")
                elif mode == "echo":
                    self.reply(tag + " NO you sent " + password)
                elif mode == "echo64":
                    self.reply(tag + " NO [AUTHENTICATIONFAILED] you sent " + sent)
                elif mode == "odd":
                    self.reply(tag + " NO no \u202eknaht\u202c\x07 you " + "x" * 2000)
                else:
                    self.reply(tag + " NO")
            elif command.startswith("LIST") and mode in TAKING:
                while mode == "flood":
                    self.reply('* LIST () "/" ' + "x" * 1000)
                for name in ("INBOX", "Sent", "Drafts", "Trash", "Junk", "Archive"):
                    self.reply('* LIST () "/" ' + name)
                self.reply(tag + " OK done")
            elif command == "LOGOUT":
                self.reply(tag + " OK bye")
                return
            elif mode in TAKING:
                while self.rfile.readline():
                    pass
                return
            else:
                self.reply(tag + " BAD what")


socketserver.ThreadingTCPServer.allow_reuse_address = True
socketserver.ThreadingTCPServer.daemon_threads = True
server = socketserver.ThreadingTCPServer(("127.0.0.1", 0), Session)
print(server.server_address[1], flush=True)
server.serve_forever()
