#!/usr/bin/env python3
"""Archives, deletes, marks spam, stars and reads letters of its own on a
Gmail account, by a Tuna of its own, with a sync after each act and each
undo, and reads the server over IMAP to see that each arrived.

Use an account made for this. mbsync is given the whole account to keep in
step, as a user's is. The letters are left there.

  gmail-account.py --password-command 'secret-tool lookup service mail account try' you@gmail.com
"""
import argparse, glob, imaplib, os, re, shutil, signal, ssl, subprocess, sys, tempfile, time
from collections import Counter
from email.utils import formatdate

INBOX, ALL, DRAFTS, TRASH, SPAM = "INBOX", "[Gmail]/All Mail", "[Gmail]/Drafts", "[Gmail]/Trash", "[Gmail]/Spam"
FOLDERS = [INBOX, ALL, DRAFTS, TRASH, SPAM]
LETTERS = ["archive", "delete", "spam", "marks", "archived"]
PLUGIN = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


class Failed(Exception):
    pass


def options():
    p = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    p.add_argument("address", help="the account's address, which is also its user name")
    p.add_argument("--password-command", required=True, help="a shell command that prints its app password")
    p.add_argument("--runs", type=int, default=2, help="how many times to do it all (2)")
    p.add_argument("--most", type=int, default=200, help="refuse an account with more messages than this (200)")
    p.add_argument("--tuna", default="tuna", help="the program (tuna)")
    p.add_argument("--kernel-source", default='(source kernel (git "https://github.com/tunaverse/kernel"))',
                   help="the init.ss line for the kernel's own plugins (their repository's newest)")
    p.add_argument("--host", default="imap.gmail.com")
    p.add_argument("--port", type=int, default=993)
    p.add_argument("--certificate", help="a file with the server's own certificate, for a server that stands in for Gmail")
    return p.parse_args()


class Server:
    def __init__(self, o):
        password = subprocess.run(o.password_command, shell=True, check=True, stdout=subprocess.PIPE, text=True).stdout.rstrip("\n")
        self.imap = imaplib.IMAP4_SSL(o.host, o.port, ssl_context=ssl.create_default_context(cafile=o.certificate))
        self.imap.login(o.address, password)
        self.gmail = "X-GM-EXT-1" in self.imap.capabilities
        for folder in FOLDERS:
            self.select(folder)

    def select(self, folder):
        status, data = self.imap.select('"%s"' % folder, readonly=True)
        if status != "OK":
            raise Failed("the account has no folder %s over IMAP; its language must be English (US)" % folder)
        return int(data[0])

    def messages(self, folder):
        if self.select(folder) == 0:
            return []
        status, data = self.imap.fetch("1:*", "(FLAGS BODY.PEEK[HEADER.FIELDS (MESSAGE-ID)])")
        found = []
        for item in data:
            if isinstance(item, tuple):
                flags = re.search(rb"FLAGS \(([^)]*)\)", item[0]) or re.search(rb"FLAGS \(([^)]*)\)", data[data.index(item) + 1])
                known = {f for f in flags.group(1).decode().split() if f in ("\\Seen", "\\Flagged", "\\Answered", "\\Draft")}
                name = re.search(rb"<([^>]*)>", item[1])
                found.append((name.group(1).decode(errors="replace") if name else "", tuple(sorted(known))))
        return sorted(found)

    def everything(self):
        return {folder: self.messages(folder) for folder in FOLDERS}

    def deliver(self, address, ident, subject):
        text = ("From: Try <try@tuna.example>\r\nTo: %s\r\nSubject: %s\r\nMessage-ID: <%s>\r\nDate: %s\r\n\r\nWritten by a test.\r\n"
                % (address, subject, ident, formatdate())).encode()
        # A server that stands in for Gmail does not keep every message in All Mail by itself.
        for folder in [INBOX] if self.gmail else [INBOX, ALL]:
            status, data = self.imap.append('"%s"' % folder, "", imaplib.Time2Internaldate(time.time()), text)
            if status != "OK":
                raise Failed("the server took no message: %s" % data)


def mbsyncrc(o):
    rc = open(os.path.join(PLUGIN, "examples", "gmail", "mbsyncrc")).read()
    server = "Host %s\nPort %d" % (o.host, o.port) + ("\nCertificateFile %s" % os.path.abspath(o.certificate) if o.certificate else "")
    for old, new in [("robin.vale@gmail.com", o.address),
                     ('PassCmd "secret-tool lookup service mail account gmail"', "PassCmd %s" % quoted(o.password_command)),
                     ("Host imap.gmail.com", server),
                     ("Sync Pull", "Sync All"), ("Create Near", "Create Both"), ("Expunge Near", "Expunge Both")]:
        rc = replaced(rc, old, new)
    if "isync 1.4" in subprocess.run(["mbsync", "--version"], stdout=subprocess.PIPE, text=True).stdout:
        rc = replaced(rc, "TLSType IMAPS", "SSLType IMAPS")
    return rc


class Tuna:
    def __init__(self, o, compiled):
        self.home = tempfile.mkdtemp(prefix="tuna-gmail-")
        self.program = o.tuna
        self.environment = {k: v for k, v in os.environ.items()
                            if not k.startswith(("XDG_CONFIG", "XDG_DATA", "XDG_CACHE", "XDG_STATE", "NOTMUCH", "TUNA_SOCKET"))}
        store = os.environ.get("TUNA_STORE") or os.path.join(os.environ.get("XDG_DATA_HOME") or os.path.expanduser("~/.local/share"), "tuna")
        self.environment.update(HOME=self.home, XDG_RUNTIME_DIR=self.path("run"), TUNA_STORE=store,
                                TUNA_COMPILED=os.environ.get("TUNA_COMPILED") or compiled)
        os.mkdir(self.path("run"), 0o700)
        os.makedirs(self.path("Mail/gmail"))
        example = os.path.join(PLUGIN, "examples", "gmail")
        self.write(".mbsyncrc", mbsyncrc(o))
        self.write(".notmuch-config", replaced(open(os.path.join(example, "notmuch-config")).read(), "robin.vale@gmail.com", o.address))
        self.write(".config/tuna/init.ss", """(source working-tree (local "%s"))
%s
(import (tuna) (tables) (options) (ask))
(options:set! ask:message-writer (lambda (text) (fprintf (console-output-port) "~a\\n" text)))
(use-plugin server)
(use-plugin mail
  (config
    (tables:set! mail/store:accounts "gmail"
      (mail/store:account [maildir "gmail"] [addresses %s] [preset gmail]))))
""" % (os.path.dirname(os.path.dirname(PLUGIN)), o.kernel_source, quoted(o.address)))
        self.log = open(self.path("tuna.log"), "w")
        self.process = subprocess.Popen([self.program], env=self.environment, cwd=self.home, stdin=subprocess.DEVNULL,
                                        stdout=self.log, stderr=self.log, start_new_session=True)

    def path(self, name):
        return os.path.join(self.home, name)

    def write(self, name, text):
        os.makedirs(os.path.dirname(self.path(name)), exist_ok=True)
        with open(self.path(name), "w") as f:
            f.write(text)

    def socket(self):
        while True:
            found = glob.glob(self.path("run/tuna/server/*"))
            if found:
                return found[0]
            if self.process.poll() is not None:
                raise Failed("Tuna ended:\n" + open(self.path("tuna.log")).read())
            time.sleep(0.1)

    def evaluate(self, code):
        try:
            r = subprocess.run([self.program, "--remote", "--to=" + self.socket(), code], env=self.environment,
                               stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True, timeout=900)
        except subprocess.TimeoutExpired:
            raise Failed("%s did not end in 15 minutes:\n%s" % (code, open(self.path("tuna.log")).read()))
        if r.returncode != 0:
            raise Failed("%s: %s" % (code, r.stdout.strip()))
        return r.stdout.strip()

    def sync(self):
        failure = self.evaluate("""(let ([done #f] [result (mail/sync:last-result)])
  (define (note r) (set! result r) (when done (done void)))
  (hooks:add! mail/sync:finished note)
  (mail/sync:run)
  (suspend (lambda (resume) (set! done resume)))
  (hooks:remove! mail/sync:finished note)
  (unless (eq? 'ok (mail/sync:result-status result)) (display (or (mail/sync:result-message result) "it did not end well"))))""")
        if failure:
            raise Failed("the sync failed: " + failure)

    def places(self, ident):
        r = subprocess.run(["notmuch", "search", "--output=files", "--exclude=false", "id:" + ident], env=self.environment,
                           check=True, stdout=subprocess.PIPE, text=True)
        return sorted(os.path.dirname(os.path.dirname(os.path.relpath(f, self.path("Mail/gmail")))) for f in r.stdout.splitlines())

    def end(self):
        if self.process.poll() is None:
            self.process.send_signal(signal.SIGTERM)
            self.process.wait()
        self.log.close()
        shutil.rmtree(self.home)


def quoted(text):
    return '"%s"' % text.replace("\\", "\\\\").replace('"', '\\"')


def replaced(text, old, new):
    if old not in text:
        raise Failed("the example has no %s" % old)
    return text.replace(old, new)


def seen(everything, ident):
    return {folder: flags for folder, messages in everything.items() for name, flags in messages if name == ident}


class Run:
    def __init__(self, o, server, tuna, number):
        self.server, self.tuna, self.failures = server, tuna, []
        self.ids = {name: "tuna-%d-%d-%s@tuna.example" % (time.time(), number, name) for name in LETTERS}

    def check(self, step, name, holds, everything):
        places = seen(everything, self.ids[name])
        right = holds(places)
        shown = ", ".join(folder + ("".join(" " + f for f in flags)) for folder, flags in sorted(places.items())) or "nowhere"
        print("  %s %-9s %-34s server: %s; here: %s" % ("ok  " if right else "FAIL", name, step, shown, ", ".join(self.tuna.places(self.ids[name])) or "nowhere"))
        if not right:
            self.failures.append(name + ", " + step)

    def act(self, name, procedure, holds, rest=""):
        for step, code, right in [(procedure, '(mail/store:%s (list %s) "1 thread"%s)' % (procedure, quoted(self.ids[name]), rest), holds),
                                  ("undo of " + procedure, "(mail/store:undo)", self.before[name])]:
            result = self.tuna.evaluate(code)
            if result in ("#f", "0", "()"):
                raise Failed("%s of %s did nothing: %s" % (step, name, result))
            for again in ["", ", synced again"]:
                self.tuna.sync()
                self.check(step + again, name, right, self.server.everything())

    def go(self, address):
        for name in LETTERS:
            self.server.deliver(address, self.ids[name], "Tuna test: " + name)
        self.tuna.sync()
        in_inbox = lambda places: INBOX in places and TRASH not in places and SPAM not in places
        self.before = {name: in_inbox for name in LETTERS}
        self.before["marks"] = lambda places: in_inbox(places) and places[INBOX] == ()
        everything = self.server.everything()
        for name in LETTERS:
            self.check("delivered", name, in_inbox, everything)
        archived = lambda places: INBOX not in places and ALL in places and TRASH not in places
        self.act("archive", "archive", archived)
        self.act("delete", "delete", lambda places: INBOX not in places and TRASH in places)
        self.act("spam", "spam", lambda places: INBOX not in places and SPAM in places)
        # Its only file here is the one in All Mail, which the server is asked to give up.
        self.before["archived"] = archived
        self.tuna.evaluate('(mail/store:archive (list %s) "1 thread")' % quoted(self.ids["archived"]))
        self.tuna.sync()
        self.act("archived", "delete", lambda places: INBOX not in places and TRASH in places)
        self.act("marks", "toggle-unread", lambda places: in_inbox(places) and places[INBOX] == ("\\Seen",))
        self.act("marks", "toggle-flag", lambda places: in_inbox(places) and places[INBOX] == ("\\Flagged",))
        for name, act, rest in [("archive", "archive", ""), ("delete", "delete", ""), ("spam", "spam", "")]:
            self.tuna.evaluate('(mail/store:%s (list %s) "1 thread")' % (act, quoted(self.ids[name])))
        self.tuna.sync()
        for name in ["archive", "delete", "spam"]:
            self.tuna.evaluate('(mail/store:to-inbox (list %s) "1 thread" #t)' % quoted(self.ids[name]))
        self.tuna.sync()
        everything = self.server.everything()
        for name in ["archive", "delete", "spam"]:
            self.check("to-inbox", name, in_inbox, everything)


def others(everything):
    return Counter((folder, *m) for folder, messages in everything.items() for m in messages
                   if not re.match(r"tuna-\d+-\d+-\w+@tuna\.example$", m[0]))


def changed_others(before, after):
    """Mail can arrive while this runs, as Google's notices of a sign-in do."""
    for m in sorted((others(after) - others(before)).elements()):
        print("  new  %s" % (m,))
    gone = sorted((others(before) - others(after)).elements())
    for m in gone:
        print("  FAIL %s is not as it was" % (m,))
    return gone


def main():
    o = options()
    for program in [o.tuna, "mbsync", "notmuch"]:
        if not shutil.which(program):
            raise Failed("%s is not on the PATH" % program)
    server = Server(o)
    before = server.everything()
    count = sum(map(len, before.values()))
    if count > o.most:
        raise Failed("%s holds %d messages, so it is an account in use; this needs one made for it" % (o.address, count))
    failures, compiled = [], tempfile.mkdtemp(prefix="tuna-gmail-compiled-")
    try:
        for number in range(o.runs):
            print("Run %d of %d on %s at %s" % (number + 1, o.runs, o.address, o.host), flush=True)
            tuna = Tuna(o, compiled)
            try:
                run = Run(o, server, tuna, number)
                run.go(o.address)
                failures += run.failures
            finally:
                tuna.end()
    finally:
        shutil.rmtree(compiled)
    if changed_others(before, server.everything()):
        failures.append("messages that are not this test's changed")
    else:
        print("  ok   the account's own messages are as they were")
    print("%d failed" % len(failures) if failures else "All passed")
    return 1 if failures else 0


if __name__ == "__main__":
    try:
        sys.exit(main())
    except Failed as e:
        sys.exit("gmail-account: %s" % e)
