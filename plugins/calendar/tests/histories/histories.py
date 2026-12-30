import json
import multiprocessing
import os
import random
import re
import shutil
import signal
import sqlite3
import subprocess
import sys
import threading
import time
import traceback
import urllib.parse

sys.dont_write_bytecode = True
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "lib", "calendar-test"))
import caldav  # noqa: E402

state, lock, log, released, held = caldav.state, caldav.lock, caldav.log, caldav.released, caldav.held

LIFE_SECONDS = 60


def now():
    return time.time_ns()


def lf(text):
    return text.replace("\r\n", "\n")


NAMES = ["SUMMARY", "LOCATION", "DESCRIPTION", "WHEN"]


def tokens(text):
    """Returns the UID of the event of TEXT and the values of its NAMES."""
    found = dict.fromkeys(["UID", "SUMMARY", "LOCATION", "DESCRIPTION", "DTSTART", "DTEND"])
    depth = 0
    for line in re.sub(r"\r?\n[ \t]", "", text).split("\n"):
        line = line.rstrip("\r")
        if line == "BEGIN:VEVENT":
            depth = 1
        elif line == "END:VEVENT":
            break
        elif depth and line.startswith("BEGIN:"):
            depth += 1
        elif depth > 1 and line.startswith("END:"):
            depth -= 1
        elif depth == 1:
            match = re.match(r"([A-Z-]+)([:;].*)$", line)
            if match and match.group(1) in found and found[match.group(1)] is None:
                found[match.group(1)] = match.group(2)
    found["WHEN"] = None if found["DTSTART"] is None else found["DTSTART"] + " " + (found["DTEND"] or "")
    uid = found["UID"][1:] if found["UID"] else None
    return uid, {name: found[name] for name in NAMES}


CHANGEABLE = ("SUMMARY", "LOCATION", "DESCRIPTION", "DTSTART", "DTEND", "DTSTAMP", "LAST-MODIFIED", "SEQUENCE",
              "X-SERVER", "ATTENDEE", "ORGANIZER", "UID", "RRULE", "EXDATE", "RDATE", "RECURRENCE-ID", "DURATION")


def fixed_lines(text):
    """Returns the unfolded lines of TEXT that no change writes, but those of the time zones' definitions."""
    out, zone, events = [], False, 0
    for line in re.sub(r"\n[ \t]", "", lf(text)).split("\n"):
        if line == "BEGIN:VTIMEZONE":
            zone = True
        if line == "BEGIN:VEVENT":
            events += 1
        # The changed instances of a series come and go with the acts on them.
        if not zone and events <= 1 and re.split("[:;]", line)[0] not in CHANGEABLE:
            out.append(line)
        if line == "END:VTIMEZONE":
            zone = False
        if line == "END:VEVENT" and events == 1:
            events = 2
    return out


class World:
    """One history's server, the other program that writes to it, and what has happened."""

    def __init__(self, seed):
        self.lies = []  # (time the request came, the text of a PUT answered with success and not kept, whether it was a create)
        self.unheard = set()  # UIDs of creates done here whose answer Tuna did not get
        self.raced = []  # names written between Tuna's last look and its DELETE
        self.seed = seed
        self.rng = random.Random(seed)
        self.history = []  # (time, who, name, old, new)
        self.child = None
        self.kill_at = None
        self.tuna_requests = 0
        self.counter = 0
        self.faults = []
        self.racer = 0

    def record(self, who, name, old, new):
        self.history.append((now(), who, name, old, new))

    def work(self, key="work"):
        return state["calendars"].get(key)

    def put(self, name, text, key="work"):
        calendar = self.work(key)
        old = calendar["events"].get(name)
        calendar["revision"] += 1
        calendar["events"][name] = (calendar["revision"], text)
        calendar["gone"].pop(name, None)
        self.record("other", name, old and old[1], text)

    def remove(self, name, key="work"):
        calendar = self.work(key)
        old = calendar["events"].pop(name)
        calendar["revision"] += 1
        calendar["gone"][name] = calendar["revision"]
        self.record("other", name, old[1], None)

    def when(self):
        rng = self.rng
        month, day, hour, minute = rng.randint(1, 11), rng.randint(1, 27), rng.randint(0, 20), rng.randint(0, 59)
        return ("2027%02d%02dT%02d%02d00" % (month, day, hour, minute),
                "2027%02d%02dT%02d%02d00" % (month, day, hour + 1, minute))

    def other_new(self):
        self.counter += 1
        n = self.counter
        start, end = self.when()
        lines = ["BEGIN:VCALENDAR", "VERSION:2.0", "PRODID:-//Other//EN", "X-WR-CALNAME:Odd é", "BEGIN:VEVENT",
                 "UID:o%d@x.example" % n, "DTSTAMP:20270101T000000Z", "DTSTART:%sZ" % start, "DTEND:%sZ" % end,
                 "SUMMARY:oth-%d" % n, 'X-ODD;P="a;b";Q=c:x\\,y é☃', "X-LONG:" + "abcdefghij" * 6, "  folded\\ntail",
                 "ATTACH;VALUE=URI:http://files.example/%d" % n, "BEGIN:VALARM", "ACTION:DISPLAY", "TRIGGER:-PT5M",
                 "END:VALARM", "END:VEVENT", "END:VCALENDAR"]
        if self.rng.random() < 0.3:
            at = lines.index("DTSTART:%sZ" % start)
            lines[at] = "DTSTART;TZID=Europe/London:" + start
            lines[at + 1] = "DTEND;TZID=Europe/London:" + end
            lines[-1:-1] = ["BEGIN:VTIMEZONE", "TZID:Europe/London", "BEGIN:STANDARD", "DTSTART:19701025T020000",
                            "TZOFFSETFROM:+0100", "TZOFFSETTO:+0000", "END:STANDARD", "END:VTIMEZONE"]
        return "o%d.ics" % n, "\r\n".join(lines) + "\r\n"

    def other(self, uid=None):
        """Does something another program might, to the event of UID if given."""
        rng = self.rng
        keys = [k for k in ("work", "work", "home") if self.work(k)]
        if not keys:
            return
        if uid:
            holding = [k for k in ("work", "home") if self.work(k) and
                       any(tokens(t)[0] == uid for _, t in self.work(k)["events"].values())]
            keys = holding or keys
        key = rng.choice(keys)
        calendar = self.work(key)
        names = sorted(calendar["events"])
        k = rng.random()
        same = [n for n in names if uid and tokens(calendar["events"][n][1])[0] == uid]
        if same:
            names, k = same, 0.2 + k * 0.8
        if k < 0.2 or not names:
            self.put(*self.other_new(), key=key)
            return
        name = rng.choice(names)
        text = calendar["events"][name][1]
        nl = "\r\n" if "\r\n" in text else "\n"
        lines = text.split(nl)

        def before_alarm():
            return lines.index("BEGIN:VALARM") if "BEGIN:VALARM" in lines else lines.index("END:VEVENT")

        rule = next((l for l in lines if l.startswith("RRULE")), None)
        if rule and k < 0.35:
            self.other_on_series(name, lines, nl, key)
        elif k < 0.75:
            prop = rng.choice(NAMES)
            if prop == "WHEN":
                start, end = self.when()
                inside = False
                for i, line in enumerate(lines):
                    if line == "BEGIN:VEVENT":
                        inside = True
                    elif line == "END:VEVENT":
                        inside = False
                    elif inside and re.match("DTSTART[:;]", line):
                        lines[i] = "DTSTART:%sZ" % start
                    elif inside and re.match("DTEND[:;]", line):
                        lines[i] = "DTEND:%sZ" % end
            else:
                self.counter += 1
                new = "%s:o%s-o%d" % (prop, prop[:3], self.counter)
                for i, line in enumerate(lines):
                    if re.match(prop + "[:;]", line):
                        lines[i] = new
                        break
                else:
                    lines.insert(before_alarm(), new)
            self.put(name, nl.join(lines), key)
        elif k < 0.85:
            self.remove(name, key)
        elif k < 0.92:
            self.put(name, re.sub(r"DTSTAMP:\w+", "DTSTAMP:2027020%dT000000Z" % rng.randint(1, 9), text), key)
        else:
            lines.insert(before_alarm(), "ATTENDEE;CN=A:mailto:a%d@x.example" % rng.randint(1, 3))
            self.put(name, nl.join(lines), key)

    def other_on_series(self, name, lines, nl, key):
        """Leaves out the first instance of a series, or changes it alone."""
        rng = self.rng
        start = next((l for l in lines[lines.index("BEGIN:VEVENT"):] if l.startswith("DTSTART")), None)
        if start is None:
            return
        value = start[len("DTSTART"):]
        end = lines.index("END:VEVENT")
        if rng.random() < 0.5:
            lines.insert(end, "EXDATE" + value)
        elif not any(l.startswith("RECURRENCE-ID") for l in lines):
            self.counter += 1
            master = lines[lines.index("BEGIN:VEVENT"):end]
            override = [l for l in master if not re.match("(RRULE|EXDATE|RDATE)[:;]", l)]
            override = [("SUMMARY:o-ov%d" % self.counter) if l.startswith("SUMMARY:") else l for l in override]
            override += ["RECURRENCE-ID" + value, "END:VEVENT"]
            lines[end + 1:end + 1] = override
        self.put(name, nl.join(lines), key)

    def fault(self):
        rng = self.rng
        kind = rng.choice(["cut", "cut", "cut", "cut", "status", "status", "error", "yes", "truncate", "accept-token",
                           "refuse-token", "multiget-forgets", "twice", "readonly", "no-sync", "junkpage"])
        with lock:
            if kind == "cut":
                where = rng.choice(["before", "after", "mid", "down-before", "down-after", "error", "error-after", "junk"])
                at = rng.choice([str(len(log) + rng.randint(1, 8)), "PUT", "DELETE", "GET", "REPORT"])
                key, value = "cut", "%s:%s" % (at, where)
            elif kind == "status":
                method = rng.choice(["PUT", "DELETE", "GET", "REPORT", "PROPFIND"])
                key, value = ("at %s /%s/" % (method, rng.choice(["work", "work", "home"])),
                              "status %s" % rng.choice([403, 412, 429, 503, 500, 507, 409, 401]))
            elif kind == "error":
                key, value = "at %s /%s/" % (rng.choice(["PUT", "DELETE"]), rng.choice(["work", "home"])), "error need-privileges"
            elif kind == "junkpage":
                key, value = "at GET /work/", "page <html>sign in to the network</html>"
            elif kind == "twice":
                key, value = "twice", rng.choice(["PUT", "DELETE"])
            elif kind == "readonly":
                if self.work():
                    self.work()["writable"] = False
                key, value = "readonly", "1"
            elif kind == "accept-token":
                key, value = "accept-any-token", "1"
            else:
                key, value = kind, "1"
            state["modes"][key] = value
        self.faults.append((now(), key, value))

    def heal(self):
        """Ends every fault, leaving the server's own manner."""
        with lock:
            state["modes"].clear()
            state["down"] = False
            if self.work():
                self.work()["writable"] = True
            if self.work("home"):
                self.work("home")["writable"] = True
            quirk = state.get("quirk")
            if quirk in ("rewrite", "rename", "loose-delete", "mails", "noetag"):
                state["modes"][quirk] = "1"
            if quirk == "drop":
                state["modes"]["drop"] = "DESCRIPTION"
        released.set()
        released.clear()


WORLD = None


class Handler(caldav.Handler):
    def control(self, data):
        url = urllib.parse.urlsplit(self.path)
        what = url.path.split("/")[2:]
        query = dict(urllib.parse.parse_qsl(url.query, keep_blank_values=True))
        if what[0] == "mode" and query["key"] in ("other", "fault", "heal", "arm-hold"):
            if query["key"] == "other":
                with lock:
                    WORLD.other(query.get("value"))
            elif query["key"] == "fault":
                WORLD.fault()
            elif query["key"] == "heal":
                WORLD.heal()
            else:
                held.clear()
                released.clear()
                with lock:
                    state["modes"]["cut"] = "%d:late" % (len(log) + WORLD.rng.randint(1, 9))
                WORLD.faults.append((now(), "cut", state["modes"]["cut"]))
            return self.answer(200)
        return super().control(data)

    def etag(self, revision, echo):
        if state.get("quirk") in ("weak", "weak-strict"):
            return 'W/"%d"' % revision
        return super().etag(revision, echo)

    def write(self, calendar, name, data, etag):
        if self.command == "PUT" and "yes" in state["modes"]:
            WORLD.lies.append((self.arrived, data.decode(errors="replace"), name not in calendar["events"]))
        if state.get("quirk") == "weak-strict" and (self.headers.get("If-Match") or "").startswith("W/"):
            return 412, b"", []
        before = dict(calendar["events"])
        answer = super().write(calendar, name, data, etag)
        for created in set(calendar["events"]) - set(before):
            if self.command == "PUT":
                self.created = tokens(calendar["events"][created][1])[0]
        for n in set(before) | set(calendar["events"]):
            old, new = before.get(n), calendar["events"].get(n)
            if old != new:
                WORLD.record("tuna", n, old and old[1], new and new[1])
        return answer

    def handle_method(self):
        world = WORLD
        self.arrived = now()
        if not self.path.startswith("/_ctl/") and world.work() and world.rng.random() < world.racer:
            with lock:
                parts = urllib.parse.unquote(self.path).rsplit("/", 2)
                name = parts[-1]
                events = (world.work(parts[-2]) or world.work())["events"] if len(parts) > 2 else world.work()["events"]
                before = len(world.history)
                world.other(tokens(events[name][1])[0] if name in events else None)
                if self.command == "DELETE" and "loose-delete" in state["modes"]:
                    world.raced += world.history[before:]
        if not self.path.startswith("/_ctl/") and world.kill_at:
            world.tuna_requests += 1
            n, where = world.kill_at
            if world.tuna_requests == n and world.child:
                world.kill_at = None
                world.faults.append((now(), "kill", "%s %s %s" % (where, self.command, self.path)))
                if where == "after":
                    data = self.body()
                    if self.headers.get("Authorization") == caldav.authorization():
                        with lock:
                            self.created = None
                            self.serve(data)
                            if self.created:
                                world.unheard.add(self.created)
                world.child.kill()
                self.close_connection = True
                return
        self.created, self.heard = None, False
        super().handle_method()
        if self.created and not (self.heard and world.child and world.child.poll() is None):
            world.unheard.add(self.created)

    def answer(self, status, *args, **kwargs):
        self.heard = status < 300
        return super().answer(status, *args, **kwargs)

    do_GET = do_PROPFIND = do_REPORT = do_OPTIONS = do_PUT = do_DELETE = handle_method
    do_POST = do_PROPPATCH = do_MKCALENDAR = do_MOVE = do_COPY = do_LOCK = handle_method


def serve_in_background():
    server = caldav.Server(("127.0.0.1", 0), Handler)
    threading.Thread(target=server.serve_forever, daemon=True).start()
    return server.server_address[1]


def start_child(run, home, life, seed, steps, kind, tag=""):
    plan = "plan%s" % tag
    with open(os.path.join(home, plan), "w") as f:
        f.write("(%d %d %d %s)" % (life, seed % 4000000, steps, kind))
    env = {k: v for k, v in os.environ.items() if not k.startswith("XDG_")}
    env.update(HOME=home, TMPDIR=home + "/tmp", PLAN=plan)
    with open(os.path.join(home, "out%d%s" % (life, tag)), "w") as out:
        return subprocess.Popen([run.tuna, "--test-file=" + run.life], cwd=home, env=env, stdin=subprocess.DEVNULL,
                                stdout=out, stderr=subprocess.STDOUT)


def output(home, life, tag=""):
    with open(os.path.join(home, "out%d%s" % (life, tag)), errors="replace") as f:
        return f.read()


def journal(home):
    out = []
    path = os.path.join(home, "journal")
    if os.path.exists(path):
        with open(path, errors="replace") as f:
            for line in f:
                try:
                    out.append(json.loads(line))
                except ValueError:
                    pass
    return out


def database(home):
    path = None
    for root, _, files in os.walk(home):
        if "calendar.sqlite" in files:
            path = os.path.join(root, "calendar.sqlite")
    if path is None:
        return "no database was made", []
    db = sqlite3.connect(path)
    whole = db.execute("pragma integrity_check").fetchone()[0]
    rows = db.execute("select r.id,r.name,r.uid,r.etag,r.base,r.data,r.sent,r.problem,r.server,c.name,r.answer,r.waits_for "
                      "from resource r join calendar c on c.id=r.calendar order by r.id").fetchall()
    db.close()
    return whole, rows


def lied(world, history, local, at, text, create, uid, field, value):
    """Returns whether the write of TEXT, answered at AT and not kept, explains VALUE of FIELD of UID being nowhere."""
    said, fields = tokens(lf(text))
    if said != uid or fields.get(field) != value:
        return False
    # A create not kept is, to a Tuna killed before it reads it back, one
    # deleted elsewhere since; a change not kept, then changed by another
    # program, is one kept and then overwritten.
    if create:
        return not any(r[1] == uid for r in local.values())
    return any(who == "other" and t > at and (new is None or tokens(new)[0] == uid and tokens(new)[1][field] != value)
               for t, who, name, old, new in history if old is not None and tokens(old)[0] == uid)


def check(world, home, phase):
    """Returns what is wrong once everything has been synced."""
    bad = []

    def wrong(kind, message):
        bad.append((phase, kind, message))

    quirk = state.get("quirk")
    whole, rows = database(home)
    if whole != "ok":
        wrong("integrity", whole)
    records = journal(home)
    final = [r for r in records if r["k"] == "final"]
    if not final:
        wrong("nofinal", "no final record")
        return bad
    shown = {i: st for i, st in final[-1]["shown"]}
    server = {(cal, n): lf(t) for cal, key in (("Work", "work"), ("Home", "home")) if world.work(key)
              for n, (_, t) in world.work(key)["events"].items()}
    local = {}
    asked = {row[0] for row in rows if row[7]}
    waits_for = {row[0]: row[-1] for row in rows}
    # A row can wait for one that itself waits for a question.
    for _ in rows:
        asked |= {i for i, other in waits_for.items() if other in asked}
    for (i, name, uid, etag, base, data, sent, problem, _, calendar, _, waits) in rows:
        here = data.decode() if data is not None else None
        there = base.decode() if base is not None else None
        if calendar not in ("Work", "Home"):
            wrong("calendar", "row %d in %s" % (i, calendar))
            continue
        if (calendar, name) in local:
            wrong("dup-name", name)
        local[(calendar, name)] = (i, uid, here, there, sent, problem)
        if problem is None:
            # Behind a question, a row kept to be restored or sent later waits.
            if waits in asked:
                pass
            elif sent is not None or here != there or here is None:
                wrong("stuck", "row %d %s uid=%s sent=%s data=%s base-same=%s etag=%s"
                      % (i, name, uid, sent is not None, here is not None, here == there, etag))
            elif server.get((calendar, name)) != here:
                wrong("differ", "row %d %s uid=%s here=%r there=%r"
                      % (i, name, uid, here and tokens(here)[1],
                         server.get((calendar, name)) and tokens(server[(calendar, name)])[1]))
        elif i not in shown or shown[i] not in ("refused", "conflict"):
            wrong("unshown", "row %d %s uid=%s problem=%s data=%s shown=%s" % (i, name, uid, problem, here is not None, shown.get(i)))
    for n, text in server.items():
        if n not in local:
            wrong("server-only", "%s %r" % (n, tokens(text)))
    chose = {r.get("uid") for r in records
             if r["k"] == "begin" and r["op"] in ("keep-servers", "put-back", "keep-version", "send-again")}
    uids = {}
    for n, text in server.items():
        uids.setdefault(tokens(text)[0], []).append(n)
    for uid, names in uids.items():
        # A move whose delete met a question leaves it in both until answered.
        if len(names) > 1 and uid not in chose and not any(row[1] == uid and row[5] for row in local.values()):
            wrong("doubled-server", "%s %s" % (uid, names))
    uids = {}
    for n, row in local.items():
        if row[2] is not None:
            uids.setdefault(row[1], []).append(n)
    for uid, names in uids.items():
        if len(names) > 1 and uid not in chose and not any(local[n][5] for n in names):
            wrong("doubled-here", "%s %s" % (uid, names))
    moved = {r.get("uid") for r in records if r["k"] == "done" and r["op"] == "calendar-move"}

    deltas, ops = [], []
    for r in records:
        if r["k"] == "begin":
            ops.append((r["t"], r["op"], r.get("uid"), r.get("id"), r.get("plan") or {}))
        elif r["k"] == "done":
            for uid, field, before, after, row in r["delta"]:
                deltas.append((r["t"], r["op"], uid, field, before, after))
        elif r["k"] == "fail" and not r.get("expected"):
            if not re.search("question waiting|already there", r["msg"]):
                wrong("op-error", "%s %s: %s" % (r["op"], r.get("uid"), r["msg"]))
    # An act a kill interrupted may or may not have happened.
    open_acts = {}
    for r in records:
        if r["k"] == "begin":
            open_acts.setdefault(r["life"], []).append(r)
        elif r["k"] in ("done", "fail") and open_acts.get(r["life"]):
            open_acts[r["life"]].pop()
    unsure = {r.get("uid") for acts in open_acts.values() for r in acts}
    unsure_undo = any(r["op"] == "undo" for acts in open_acts.values() for r in acts)
    # A split or a copy a kill interrupted made an event whose UID was never said.
    unsure_new = any(r["op"].startswith("later-") or r["op"] == "copy-to" for acts in open_acts.values() for r in acts)

    history = [(t, who, name, None if old is None else lf(old), None if new is None else lf(new))
               for (t, who, name, old, new) in world.history]
    ever = {}  # (uid, field) -> values the server has held
    for t, who, name, old, new in history:
        if new is not None:
            uid, f = tokens(new)
            for k in NAMES:
                ever.setdefault((uid, k), set()).add(f[k])
    held_here = {}
    for n, (i, uid, here, there, sent, problem) in local.items():
        if here is not None:
            f = tokens(here)[1]
            for k in NAMES:
                held_here.setdefault((uid, k), set()).add(f[k])

    latest = {}
    for t, op, uid, field, before, after in deltas:
        latest[(uid, field)] = (t, op, after, before)
    for (uid, field), (t, op, after, before) in latest.items():
        if uid in unsure or unsure_undo or after is None or (quirk == "drop" and field == "DESCRIPTION"):
            continue
        if any(lied(world, history, local, t_, text, create, uid, field, after) for t_, text, create in world.lies):
            continue
        if any(o[1] == "delete" and o[2] == uid and o[0] > t - 100000000 for o in ops):
            continue
        if after not in ever.get((uid, field), ()) and after not in held_here.get((uid, field), ()):
            wrong("lost-change", "uid=%s %s=%r (op %s, before %r) is neither on the server ever nor here"
                  % (uid, field, after, op, before))
    # A moved event is in one calendar or the other, never neither.
    removed_by_other = {tokens(old)[0] for t, who, name, old, new in history if who == "other" and new is None}
    # A copy of a refused one is another event.
    deleted = {o[2] for o in ops if o[1] in ("delete", "later-delete", "one-delete", "undo", "copy-to")}
    for uid in moved:
        if uid in unsure or unsure_undo or uid in deleted or uid in removed_by_other:
            continue
        if not any(tokens(x)[0] == uid for x in server.values()) and not any(r[1] == uid and r[2] for r in local.values()):
            wrong("moved-into-nothing", "uid=%s is in no calendar" % uid)
    last_delete = {}
    for t, op, uid, field, before, after in deltas:
        if field == "SUMMARY":
            if after is None:
                last_delete[uid] = (t, op)
            else:
                last_delete.pop(uid, None)
    for uid, (t, op) in last_delete.items():
        there = [n for n, x in server.items() if tokens(x)[0] == uid]
        # One put back in the place of a copy that goes is here still.
        if uid in unsure or unsure_undo or not there or any(r[1] == uid and (r[2] or r[5]) for r in local.values()):
            continue
        wrong("lost-delete", "uid=%s deleted here by %s, still on the server (%s), clean here" % (uid, op, there))

    planned = {}
    for t, op, uid, row, plan in ops:
        for field, value in plan.items():
            planned.setdefault((uid, field), []).append((t, value))
    answers = ("keep-mine", "keep-version", "delete-anyway", "copy-to", "keep-both", "send-again", "undo")
    answered = [(t, op, uid) for t, op, uid, row, plan in ops if op in answers]
    others = {}
    for t, who, name, old, new in history:
        if who == "other" and new is not None:
            uid, f = tokens(new)
            o = tokens(old)[1] if old is not None else {}
            for k in NAMES:
                if f[k] != o.get(k):
                    others[(uid, k, f[k])] = t

    def unseen(uid, field, value, sent_at, said_by):
        """Returns whether the other program's VALUE was replaced at SENT_AT with the user never having seen it."""
        wrote = others.get((uid, field, value))
        if wrote is None or wrote >= sent_at or uid in unsure:
            return False
        # One moved to another calendar was moved as it was seen.
        saw = any(value in (d[4], d[5] if d[2] in moved else None) for d in deltas if d[2] == uid and d[3] == field)
        return not saw and not any(a[0] > wrote and a[2] in (uid, None) for a in said_by)

    for index, (t, who, name, old, new) in enumerate(history):
        if who != "tuna":
            continue
        uid, f = tokens(new if new is not None else old)
        if new is not None and old is not None:
            o = tokens(old)[1]
            was, has = fixed_lines(old), fixed_lines(new)
            if was != has and quirk != "rewrite":
                wrong("bytes", "PUT of %s changed other lines: -%r +%r"
                      % (name, [x for x in was if x not in has], [x for x in has if x not in was]))
            for k in NAMES:
                if f[k] == o[k] or (quirk == "drop" and k == "DESCRIPTION" and f[k] is None):
                    continue
                asked = any(d[2] == uid and d[3] == k and d[5] == f[k] for d in deltas)
                if not asked and not any(p[1] == f[k] for p in planned.get((uid, k), [])) and uid not in unsure and not unsure_undo:
                    wrong("unasked", "PUT %s uid=%s set %s %r -> %r, which no one asked for" % (name, uid, k, o[k], f[k]))
                elif unseen(uid, k, o[k], t, answered):
                    wrong("overwrote", "PUT %s uid=%s replaced the other program's %s %r by %r, which the user had not seen"
                          % (name, uid, k, o[k], f[k]))
        elif new is None:
            if (not any(d[2] == uid and d[5] is None and d[0] < t for d in deltas) and uid not in unsure and not unsure_undo
                    and uid not in moved):
                wrong("unasked-delete", "DELETE %s uid=%s with no delete by the user" % (name, uid))
            kept_theirs = [(t_, op, u) for t_, op, u, row, plan in ops if op == "keep-theirs"]
            # A server that ignores If-Match deletes what another program
            # wrote after Tuna's last look.
            raced = {tokens(new_)[0] for t_, who_, n, old_, new_ in world.raced if n == name and new_ is not None and t_ < t}
            for k in NAMES:
                if uid not in raced and unseen(uid, k, f[k], t, answered + kept_theirs):
                    wrong("deleted-unseen", "DELETE %s uid=%s took the other program's %s %r, unseen" % (name, uid, k, f[k]))
        else:
            removed = [h for h in history[:index] if h[2] is not None and h[4] is None and tokens(h[3])[0] == uid]
            # A create whose answer was lost cannot be told from one that
            # never arrived, and is sent again.
            if removed and removed[-1][1] == "other" and uid not in unsure and uid not in world.unheard and uid not in moved:
                if not any(a[1] in ("keep-version", "send-again", "undo") and a[0] > removed[-1][0] and a[2] in (uid, None) for a in answered):
                    wrong("resurrected", "PUT created %s uid=%s again after the other program deleted it" % (name, uid))
            if (not planned.get((uid, "SUMMARY")) and not any(d[2] == uid for d in deltas) and uid not in unsure
                    and not unsure_new):
                wrong("unasked-create", "PUT created %s uid=%s that the user never made" % (name, uid))
    return bad


def run_life(run, world, home, life, kind, steps, kill, second):
    """Runs one Tuna, and a second beside it if SECOND, and returns what went wrong in running them."""
    with lock:
        if state["modes"].get("cut", "").endswith(":late"):
            state["modes"].pop("cut")
    released.set()
    released.clear()
    world.child = None
    world.kill_at = None
    world.tuna_requests = 0
    first = start_child(run, home, life, world.rng.randrange(1 << 30), steps, kind)
    world.child = first
    other = start_child(run, home, life + 100, world.rng.randrange(1 << 30), steps, "second", "b") if second else None
    timer = None
    if kill == "request":
        world.kill_at = (world.rng.randint(1, 30), world.rng.choice(["before", "after"]))
    elif kill == "time":
        delay = world.rng.uniform(0.15, 0.4 + 0.06 * steps)

        def fire():
            if first.poll() is None:
                world.faults.append((now(), "kill", "time %.3f" % delay))
                first.kill()
        timer = threading.Timer(delay, fire)
        timer.start()
    problems = []
    for process, number, tag in ((first, life, ""), (other, life + 100, "b")):
        if process is None:
            continue
        end = time.time() + LIFE_SECONDS
        beside = other if process is first else first
        while beside is not None and process.poll() is None and time.time() < end:
            # A request held for a Tuna that has ended is let go.
            if beside.poll() is not None and held.is_set():
                held.clear()
                released.set()
                released.clear()
            try:
                process.wait(timeout=0.2)
            except subprocess.TimeoutExpired:
                pass
        try:
            status = process.wait(timeout=max(1, end - time.time()))
        except subprocess.TimeoutExpired:
            problems.append(("life%d" % number, "hang", output(home, number, tag)[-1500:]))
            process.kill()
            process.wait()
            continue
        text = output(home, number, tag)
        if status != -signal.SIGKILL and (status != 0 or re.search(r"(?m)^(! |FAIL|Exception|Warning)", text)):
            problems.append(("life%d" % number, "child", "status %s: %s" % (status, text[-2500:])))
    if timer:
        timer.cancel()
    world.child = None
    world.kill_at = None
    return problems


QUIRKS = [None] * 8 + ["rewrite", "rename", "weak", "weak-strict", "noetag", "drop", "loose-delete", "mails"]


def history(run, seed, port):
    global WORLD
    world = WORLD = World(seed)
    released.set()
    with lock:
        caldav.reset()
        state["quirk"] = None
        for key, name, writable in (("work", "Work", True), ("home", "Home", True), ("team", "Team", False)):
            state["calendars"][key] = dict(events={}, gone={}, revision=1, name=name, color=None, writable=writable, shared=False)
    rng = world.rng
    state["quirk"] = rng.choice(QUIRKS)
    world.racer = rng.choice([0, 0, 0.03, 0.15])
    world.heal()
    for _ in range(rng.randint(0, 3)):
        world.other()
    home = os.path.join(run.keep, "home-%d" % seed)
    shutil.rmtree(home, ignore_errors=True)
    shutil.copytree(run.home, home)
    os.makedirs(home + "/tmp", exist_ok=True)
    with open(home + "/port", "w") as f:
        f.write(str(port))
    bad = []
    lives = rng.randint(1, 5)
    for life in range(1, lives + 1):
        kill = rng.choice([None, "request", "time", "time", "request"])
        second = rng.random() < 0.15
        if second and kill == "request":
            kill = "time"
        bad += run_life(run, world, home, life, "random", rng.randint(4, 22), kill, second)
        if rng.random() < 0.5:
            world.heal()
        if rng.random() < 0.5:
            world.other()
    world.heal()
    world.racer = 0
    bad += run_life(run, world, home, 200, "final", 0, None, False)
    bad += check(world, home, "quiet")
    if not bad:
        bad += run_life(run, world, home, 300, "answers", 0, None, False)
        bad += check(world, home, "answered")
        # A server that drops a property refuses it however often it is sent,
        # and one that gives no ETag with an event leaves no version to replace.
        left = [(row[0], row[7], row[10]) for row in database(home)[1]
                if row[7] and not (row[7] == "refused"
                                   and (state["quirk"] == "drop"
                                        or state["quirk"] == "noetag" and "no version of it" in row[10]))]
        if left and state["quirk"] != "weak-strict":
            bad.append(("answered", "unanswerable", "after answering: %r" % left))
    kills = sum(1 for f in world.faults if f[1] == "kill")
    if bad:
        kept = os.path.join(run.keep, "failed-%d" % seed)
        shutil.rmtree(kept, ignore_errors=True)
        os.makedirs(kept)
        if os.path.exists(home + "/journal"):
            shutil.copy(home + "/journal", kept)
        with open(kept + "/history.json", "w") as f:
            json.dump(dict(quirk=state["quirk"], faults=world.faults, bad=bad, history=world.history, lies=world.lies,
                           rows=[[x.decode(errors="replace") if isinstance(x, bytes) else x for x in row]
                                 for row in database(home)[1]]), f, indent=0)
    shutil.rmtree(home, ignore_errors=True)
    return dict(seed=seed, quirk=state["quirk"], lives=lives, kills=kills, bad=bad)


def worker(run, seeds, deadline, results):
    port = serve_in_background()
    for seed in seeds:
        if time.time() > deadline:
            break
        try:
            results.put(history(run, seed, port))
        except Exception:
            results.put(dict(seed=seed, quirk=None, lives=0, kills=0, bad=[("driver", "driver", traceback.format_exc())]))
    results.put(None)


class Run:
    def __init__(self, tuna, home, life, keep):
        self.tuna, self.home, self.life, self.keep = tuna, home, life, keep


# A seed repeats the choices; the times of the kills still vary.
def main():
    tuna, home, life, keep = sys.argv[1:5]
    first, count, workers, seconds = map(int, sys.argv[5:9])
    run = Run(tuna, home, life, keep)
    os.makedirs(keep, exist_ok=True)
    context = multiprocessing.get_context("fork")
    results = context.Queue()
    deadline = time.time() + seconds
    processes = [context.Process(target=worker, args=(run, range(first + k, first + count, workers), deadline, results))
                 for k in range(workers)]
    for process in processes:
        process.start()
    alive, histories, lives, kills, failed = workers, 0, 0, 0, []
    while alive:
        result = results.get()
        if result is None:
            alive -= 1
            continue
        histories += 1
        lives += result["lives"]
        kills += result["kills"]
        if result["bad"]:
            failed.append(result)
            for phase, kind, message in result["bad"]:
                print("seed %d (%s) %s %s: %s" % (result["seed"], result["quirk"], phase, kind, message), flush=True)
    for process in processes:
        process.join()
    print("%d histories, %d Tunas, %d kills, %d failed" % (histories, lives, kills, len(failed)))
    sys.exit(1 if failed or not histories else 0)


if __name__ == "__main__":
    main()
