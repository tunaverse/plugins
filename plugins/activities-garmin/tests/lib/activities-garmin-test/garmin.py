"""A made-up Garmin Connect for tests, serving made-up workouts.

    python3 garmin.py [--port N] [--workouts N] [--key KEY] [--delay SECONDS]

Prints its port, then serves until stopped. Set the option
activities-garmin/sync:host to http://127.0.0.1:PORT and paste KEY.
POST /_ctl/... changes what it serves and GET /_ctl/log lists the requests made.
"""
import argparse
import datetime
import http.server
import json
import math
import struct
import sys
import threading
import time
import urllib.parse
import zlib

FIT_EPOCH = 631065600
TOKEN_PATH = "/personalapitoken-service/personal-api/personal-api-key/token"
LIST_PATH = "/activitylist-service/activities/search/activities"
DOWNLOAD_PATH = "/download-service/files/activity/"

lock = threading.RLock()
state = {}


# ---- FIT

CRC_TABLE = (0x0000, 0xCC01, 0xD801, 0x1400, 0xF001, 0x3C00, 0x2800, 0xE401,
             0xA001, 0x6C00, 0x7800, 0xB401, 0x5000, 0x9C01, 0x8801, 0x4400)


def fit_crc(data):
    crc = 0
    for byte in data:
        for nibble in (byte & 0xF, byte >> 4):
            tmp = CRC_TABLE[crc & 0xF]
            crc = ((crc >> 4) & 0x0FFF) ^ tmp ^ CRC_TABLE[nibble]
    return crc


ENUM, UINT8, UINT16, UINT32, SINT32 = 0x00, 0x02, 0x84, 0x86, 0x85
FORMATS = {ENUM: "B", UINT8: "B", UINT16: "H", UINT32: "I", SINT32: "i"}


class Fit:
    def __init__(self):
        self.data = bytearray()
        self.locals = {}

    def add(self, number, fields):
        """Writes one message of the global NUMBER, FIELDS being (number, type, value)."""
        shape = (number, tuple((f, t) for f, t, _ in fields))
        local = self.locals.get(shape)
        if local is None:
            local = self.locals[shape] = len(self.locals)
            self.data += struct.pack("<BBBHB", 0x40 | local, 0, 0, number, len(fields))
            for field, kind, _ in fields:
                self.data += struct.pack("<BBB", field, struct.calcsize(FORMATS[kind]), kind)
        self.data.append(local)
        for _, kind, value in fields:
            self.data += struct.pack("<" + FORMATS[kind], value)

    def bytes(self):
        header = struct.pack("<BBHI4s", 14, 0x10, 2132, len(self.data), b".FIT")
        header += struct.pack("<H", fit_crc(header))
        body = header + bytes(self.data)
        return body + struct.pack("<H", fit_crc(body))


SPORTS = {"running": (1, 0), "cycling": (2, 0), "hiking": (17, 0), "walking": (11, 0),
          "lap_swimming": (5, 17), "strength_training": (10, 20), "multi_sport": (1, 0)}


def fit_file(workout):
    fit = Fit()
    start = workout["start"] - FIT_EPOCH
    fit.add(0, [(0, ENUM, 4), (1, UINT16, 1), (2, UINT16, 3000), (4, UINT32, start)])
    legs = workout.get("legs") or [(workout["sport"], workout["duration"], workout["distance"])]
    offset, covered, sessions = 0, 0.0, []
    for sport, duration, distance in legs:
        step = 10
        count = int(duration // step) + 1
        for i in range(count):
            share = i / max(count - 1, 1)
            values = [(253, UINT32, start + offset + i * step), (3, UINT8, int(120 + 30 * math.sin(share * 6)))]
            if sport != "strength_training":
                values.append((5, UINT32, int((covered + distance * share) * 100)))
            if sport in ("running", "cycling", "hiking", "walking", "multi_sport"):
                angle = workout["id"] % 50
                lat = 46.5 + angle * 0.001 + share * 0.03 * math.cos(angle) + 0.004 * math.sin(share * 12)
                lon = 8.3 + angle * 0.001 + share * 0.03 * math.sin(angle) + 0.004 * math.cos(share * 12)
                values += [(0, SINT32, int(lat * 2 ** 31 / 180)), (1, SINT32, int(lon * 2 ** 31 / 180)),
                           (2, UINT16, int((500 + 80 * math.sin(share * 4) + 500) * 5))]
            fit.add(20, values)
        sessions.append((sport, start + offset, duration, distance))
        offset += int(duration) + 30
        covered += distance
    for sport, at, duration, distance in sessions:
        number, sub = SPORTS[sport]
        fit.add(18, [(253, UINT32, int(at + duration)), (2, UINT32, at), (5, ENUM, number), (6, ENUM, sub),
                     (7, UINT32, int(duration * 1000)), (8, UINT32, int(duration * 1000)),
                     (9, UINT32, int(distance * 100)), (11, UINT16, int(duration / 6))])
    fit.add(34, [(253, UINT32, start + offset), (5, UINT32, start + offset + workout["zone"]),
                 (1, UINT16, len(sessions))])
    return fit.bytes()


def gpx_file(workout):
    points = []
    for i in range(int(workout["duration"] // 30) + 1):
        when = datetime.datetime.fromtimestamp(workout["start"] + 30 * i, datetime.timezone.utc)
        points.append('<trkpt lat="%.6f" lon="%.6f"><ele>400</ele><time>%s</time></trkpt>'
                      % (47.0 + i * 0.0004, 8.0 + i * 0.0003, when.strftime("%Y-%m-%dT%H:%M:%SZ")))
    return ('<?xml version="1.0" encoding="UTF-8"?><gpx version="1.1" creator="made up">'
            '<trk><type>walking</type><trkseg>%s</trkseg></trk></gpx>' % "".join(points)).encode()


# ---- zip

def zip_file(entries, mode):
    """Returns a zip of ENTRIES, (name, bytes) pairs; MODE is deflated, stored or zeros."""
    out, central = bytearray(), bytearray()
    for name, data in entries:
        raw_name = name.encode()
        crc = zlib.crc32(data)
        if mode == "stored":
            method, packed = 0, data
        else:
            compressor = zlib.compressobj(6, zlib.DEFLATED, -15)
            method, packed = 8, compressor.compress(data) + compressor.flush()
        streamed = mode == "zeros"
        flags = 8 if streamed else 0
        offset = len(out)
        out += struct.pack("<IHHHHHIIIHH", 0x04034B50, 20, flags, method, 0, 0,
                           0 if streamed else crc, 0 if streamed else len(packed),
                           0 if streamed else len(data), len(raw_name), 0)
        out += raw_name + packed
        if streamed:
            out += struct.pack("<IIII", 0x08074B50, crc, len(packed), len(data))
        central += struct.pack("<IHHHHHHIIIHHHHHII", 0x02014B50, 20, 20, flags, method, 0, 0, crc, len(packed),
                               len(data), len(raw_name), 0, 0, 0, 0, 0, offset) + raw_name
    start = len(out)
    out += central
    out += struct.pack("<IHHHHIIH", 0x06054B50, 0, 0, len(entries), len(entries), len(central), start, 0)
    return bytes(out)


# ---- the workouts

KINDS = [("running", 2700, 8000.0, "Morning run"), ("cycling", 5400, 40000.0, "Evening ride"),
         ("hiking", 9000, 12000.0, "Hill walk"), ("lap_swimming", 1800, 1500.0, "Pool swim"),
         ("strength_training", 2400, 0.0, "Gym")]


def workout(identifier, start, **given):
    sport, duration, distance, name = KINDS[identifier % len(KINDS)]
    made = dict(id=identifier, start=int(start), zone=3600, sport=sport, duration=duration + identifier % 7 * 60,
                distance=distance + identifier % 11 * 10, title="%s %d" % (name, identifier), description="",
                kind="fit", zip="deflated", figures={})
    made.update(given)
    return made


def reset(count=25, key="made-up-key-0123456789", delay=0.0):
    with lock:
        now = int(time.time())
        state.clear()
        state.update(key=key, tokens=set(), issued=0, workouts={}, log=[], faults=[], delay=delay,
                     next=1000, redirect=None)
        for i in range(count):
            add(start=now - 3600 - i * 86400 * 3 // 2)


def add(**given):
    with lock:
        identifier = state["next"]
        state["next"] += 1
        start = given.pop("start", time.time() - 3600)
        state["workouts"][identifier] = workout(identifier, start, **given)
        return identifier


def stamp(seconds):
    return datetime.datetime.fromtimestamp(seconds, datetime.timezone.utc).strftime("%Y-%m-%d %H:%M:%S")


def entry(w):
    figures = dict(aerobicTrainingEffect=3.2, anaerobicTrainingEffect=0.4, vO2MaxValue=51.0,
                   activityTrainingLoad=132.4, calories=w["duration"] / 6, averageHR=138,
                   trainingEffectLabel="TEMPO", elevationGain=80.0, elevationLoss=75.0)
    if w["sport"] == "cycling":
        figures.update(trainingStressScore=74.3, intensityFactor=0.82, avgPower=190)
    if w["sport"] == "running":
        figures.update(steps=int(w["duration"] * 2.8), averageRunningCadenceInStepsPerMinute=168)
    figures.update(w["figures"])
    type_key = w.get("type", w["sport"])
    made = dict(activityId=w["id"], activityName=w["title"], description=w["description"] or None,
                startTimeGMT=stamp(w["start"]), startTimeLocal=stamp(w["start"] + w["zone"]),
                beginTimestamp=w["start"] * 1000, activityType=dict(typeKey=type_key, typeId=1),
                distance=w["distance"], duration=float(w["duration"]), elapsedDuration=float(w["duration"]),
                movingDuration=float(w["duration"]), ownerFullName="Made Up Person", ownerDisplayName="madeup",
                numberOfActivityLikes=4, manualActivity=w["kind"] == "manual", locationName="Made-up Valley")
    made.update(figures)
    return {k: v for k, v in made.items() if v is not None}


def download(w):
    """Returns the status and the bytes of the file of W."""
    kind = w["kind"]
    if kind == "manual":
        return w.get("manual", 404), b""
    if kind == "nothing":
        return 200, zip_file([], "deflated")
    if kind == "empty":
        return 200, b""
    if kind == "damaged":
        good = zip_file([("%d_ACTIVITY.fit" % w["id"], fit_file(w))], "deflated")
        return 200, good[: len(good) // 2]
    if kind == "gpx":
        return 200, zip_file([("%d.gpx" % w["id"], gpx_file(w))], w["zip"])
    return 200, zip_file([("%d_ACTIVITY.fit" % w["id"], fit_file(w))], w["zip"])


# ---- serving

def take_fault(on, identifier):
    for fault in state["faults"]:
        if fault["on"] == on and fault.get("id") in (None, identifier) and fault["times"] != 0:
            if fault.get("after", 0) > 0:
                fault["after"] -= 1
                return None
            fault["times"] -= 1
            return fault
    return None


class Handler(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *arguments):
        pass

    def answer(self, status, body=b"", kind="application/json", headers=()):
        self.send_response(status)
        self.send_header("Content-Type", kind)
        self.send_header("Content-Length", str(len(body)))
        for name, value in headers:
            self.send_header(name, value)
        self.end_headers()
        self.wfile.write(body)

    def note(self):
        authorization = self.headers.get("Authorization", "")
        with lock:
            state["log"].append("%s %s %s" % (self.command, self.path, authorization.split(" ")[0] or "-"))

    def fault(self, on, identifier=None):
        with lock:
            fault = take_fault(on, identifier)
        if fault is None:
            return False
        headers = []
        if fault.get("retry") is not None:
            headers.append(("Retry-After", str(fault["retry"])))
        if fault.get("location"):
            headers.append(("Location", fault["location"]))
        self.answer(fault["status"], b"{}", headers=headers)
        return True

    def bearer(self):
        authorization = self.headers.get("Authorization", "")
        with lock:
            return authorization.startswith("Bearer ") and authorization[7:] in state["tokens"]

    def do_POST(self):
        length = int(self.headers.get("Content-Length") or 0)
        body = self.rfile.read(length) if length else b""
        if self.path.startswith("/_ctl/"):
            return self.control(self.path[6:], json.loads(body or b"{}"))
        self.note()
        if self.path != TOKEN_PATH:
            return self.answer(404)
        if self.fault("token"):
            return
        with lock:
            if self.headers.get("Authorization") != "ApiKey " + state["key"]:
                return self.answer(401, b"{}")
            state["issued"] += 1
            token = "made-up-token-%d-%d" % (state["issued"], int(time.time()))
            state["tokens"].add(token)
        self.answer(200, json.dumps({"access_token": token, "expires_in": 86400}).encode())

    def do_GET(self):
        if self.path == "/_ctl/log":
            with lock:
                return self.answer(200, "\n".join(state["log"]).encode(), "text/plain")
        self.note()
        time.sleep(state["delay"])
        url = urllib.parse.urlparse(self.path)
        if url.path == LIST_PATH:
            if self.fault("list"):
                return
            if not self.bearer():
                return self.answer(401, b"{}")
            query = urllib.parse.parse_qs(url.query)
            start = int(query.get("start", ["0"])[0])
            limit = int(query.get("limit", ["99"])[0])
            since = query.get("startDate", [None])[0]
            with lock:
                found = sorted(state["workouts"].values(), key=lambda w: (w["start"], w["id"]), reverse=True)
                if since:
                    found = [w for w in found if stamp(w["start"] + w["zone"])[:10] >= since]
                page = [entry(w) for w in found[start:start + min(limit, state.get("cap", limit))]]
            return self.answer(200, json.dumps(page).encode())
        if url.path.startswith(DOWNLOAD_PATH):
            identifier = int(url.path[len(DOWNLOAD_PATH):])
            if self.fault("download", identifier):
                return
            if not self.bearer():
                return self.answer(401, b"{}")
            with lock:
                w = state["workouts"].get(identifier)
                status, data = (404, b"") if w is None else download(w)
            return self.answer(status, data, "application/x-zip-compressed")
        self.answer(404)

    def control(self, action, asked):
        with lock:
            if action == "reset":
                reset(**asked)
            elif action == "add":
                if "legs" in asked:
                    asked["legs"] = [tuple(leg) for leg in asked["legs"]]
                return self.answer(200, str(add(**asked)).encode(), "text/plain")
            elif action == "change":
                state["workouts"][asked.pop("id")].update(asked)
            elif action == "remove":
                del state["workouts"][asked["id"]]
            elif action == "fault":
                asked.setdefault("times", 1)
                state["faults"].append(asked)
            elif action == "clear-faults":
                del state["faults"][:]
            elif action == "expire":
                state["tokens"].clear()
            elif action == "key":
                state["key"] = asked["value"]
                state["tokens"].clear()
            elif action == "cap":
                state["cap"] = asked["value"]
            elif action == "delay":
                state["delay"] = asked["value"]
            elif action == "clear-log":
                del state["log"][:]
        self.answer(200)


def main():
    arguments = argparse.ArgumentParser()
    arguments.add_argument("--port", type=int, default=0)
    arguments.add_argument("--workouts", type=int, default=25)
    arguments.add_argument("--key", default="made-up-key-0123456789")
    arguments.add_argument("--delay", type=float, default=0.0)
    given = arguments.parse_args()
    reset(given.workouts, given.key, given.delay)
    server = http.server.ThreadingHTTPServer(("127.0.0.1", given.port), Handler)
    print(server.server_address[1], flush=True)
    server.serve_forever()


if __name__ == "__main__":
    sys.exit(main())
