#!/usr/bin/env python3
"""A made-up Dawarich on 127.0.0.1: python3 dawarich.py [PORT]. It prints its port; its API key is made-up-key.

Its places and days are invented. The latest day with a trip is 18 June 2026, and 5 June has nothing."""

import json
import sys
import threading
from datetime import datetime, timedelta, timezone
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from urllib.parse import parse_qs, urlsplit

ZONE = timezone(timedelta(hours=1))
ZONE_NAME = "Europe/Lisbon"
KEY = "made-up-key"

MARKET = (38.7071, -9.1455)
CAFE = (38.7139, -9.1394)
LIBRARY = (38.7190, -9.1470)
WORKS = (38.7253, -9.1500)
GARDEN = (38.7160, -9.1600)


def at(day, clock):
    return datetime.fromisoformat(f"2026-06-{day:02d}T{clock}:00").replace(tzinfo=ZONE)


def visit(number, start, end, where=None, name=None, place=None, area=None, status="suggested", band="high"):
    """where is the position of the points recorded during the visit, which Dawarich gives no visit."""
    return dict(id=number, start=start, end=end, where=where, name=name, place=place, area=area, status=status, band=band)


def track(number, start, end, mode, metres, moving, stops):
    return dict(id=number, start=start, end=end, mode=mode, metres=metres, moving=moving, stops=stops)


def path(*places):
    """A line through the places, bent a little between each two so that it reads as a road."""
    line = []
    for (a, b), (c, d) in zip(places, places[1:]):
        line += [(a, b), (a + (c - a) * 0.3 + 0.0012, b + (d - b) * 0.45), (a + (c - a) * 0.7, b + (d - b) * 0.65 - 0.0009)]
    return line + [places[-1]]


VISITS = [
    visit(1, at(10, "09:00"), at(10, "09:30"), where=None),
    visit(2, at(16, "20:00"), at(16, "23:40"), place=("Rivoli Café", CAFE)),
    visit(3, at(17, "00:20"), at(17, "17:00"), where=MARKET),
    visit(4, at(17, "22:10"), at(18, "07:40"), where=MARKET),
    visit(5, at(18, "08:02"), at(18, "11:12"), place=("Rivoli Café", CAFE)),
    visit(6, at(18, "11:30"), at(18, "12:45"), where=LIBRARY, name="Unknown Location", band="low"),
    visit(7, at(18, "14:00"), at(18, "18:00"), area=("Print works", WORKS), status="confirmed", band="low"),
    visit(8, at(18, "18:25"), at(19, "08:00"), where=GARDEN, band=None),
]

TRACKS = [
    track(101, at(16, "23:40"), at(17, "00:20"), "driving", 12000, 2000, [CAFE, MARKET]),
    track(102, at(17, "17:00"), at(17, "17:25"), "walking", 1800, 1400, [MARKET, GARDEN]),
    track(103, at(18, "07:40"), at(18, "08:02"), "driving", 9816, 1200, [MARKET, LIBRARY, CAFE]),
    track(104, at(18, "11:12"), at(18, "11:30"), "walking", 1500, 1000, [CAFE, LIBRARY]),
    track(105, at(18, "12:45"), at(18, "14:00"), "driving", 8047, 900, [LIBRARY, GARDEN, WORKS]),
    track(106, at(18, "18:00"), at(18, "18:25"), "cycling", 3219, 1450, [WORKS, GARDEN]),
    # Too short and still to be shown in a day, as Dawarich leaves it out.
    track(107, at(19, "09:00"), at(19, "09:05"), "stationary", 40, 0, [GARDEN, GARDEN]),
]


def phantom(t):
    return t["mode"] == "stationary" and t["metres"] < 100


def points():
    """A point every five minutes of a visit that has somewhere to be, spread evenly about it."""
    made = []
    for v in VISITS:
        position = v["where"]
        if not position:
            continue
        moment, step = v["start"], 0
        while moment <= v["end"]:
            made.append((int(moment.timestamp()), position[0] + (0.00002 if step % 2 else -0.00002), position[1]))
            moment += timedelta(minutes=5)
            step += 1
        if step % 2:
            made.append((int(v["end"].timestamp()), position[0] + 0.00002, position[1]))
    return sorted(made)


def moment(text):
    if text.isdigit():
        return datetime.fromtimestamp(int(text), ZONE)
    parsed = datetime.fromisoformat(text)
    return parsed if parsed.tzinfo else parsed.replace(tzinfo=ZONE)


def midnight(day):
    return datetime.combine(day, datetime.min.time(), ZONE)


def shares(t):
    total = (t["end"] - t["start"]).total_seconds()
    out, cursor = {}, t["start"]
    while cursor < t["end"]:
        boundary = min(midnight(cursor.date()) + timedelta(days=1), t["end"])
        out[cursor.date()] = (boundary - cursor).total_seconds() / total
        cursor = boundary
    return out


def miles(metres):
    return round(metres / 1609.344, 1)


def visit_entry(v):
    place = v["place"] and dict(name=v["place"][0], lat=v["place"][1][0], lng=v["place"][1][1], city=None, country=None)
    area = v["area"] and dict(id=1, name=v["area"][0], lat=v["area"][1][0], lng=v["area"][1][1], radius=100)
    return dict(type="visit", visit_id=v["id"], name=v["name"] or (v["place"] or ["Unknown Location"])[0],
                started_at=v["start"].isoformat(), ended_at=v["end"].isoformat(),
                duration=int((v["end"] - v["start"]).total_seconds() // 60), place=place, area=area,
                status=v["status"], confidence_band=v["band"])


def journey_entry(t, day, share):
    first = t["start"].date()
    carried = day != first
    seconds = int((t["end"] - t["start"]).total_seconds())
    return dict(type="journey", track_id=t["id"], started_at=t["start"].isoformat(), ended_at=t["end"].isoformat(),
                duration=seconds, distance=miles(t["metres"]), distance_unit="mi", dominant_mode=t["mode"],
                continuation_of_date=first.isoformat() if carried else None,
                day_distance=miles(t["metres"] * share) if carried else None,
                day_duration=round(seconds * share) if carried else None,
                moving_duration=round(t["moving"] * share) if carried else t["moving"])


def timeline(start, end):
    days = {}
    window = (start.date(), end.date())

    def bucket(day):
        return days.setdefault(day, dict(visits=[], tracks=[]))

    for v in VISITS:
        if start <= v["start"] <= end:
            bucket(v["start"].date())["visits"].append(v)
    for t in TRACKS:
        if t["start"] <= end and t["end"] >= start and not phantom(t):
            for day, share in shares(t).items():
                if window[0] <= day <= window[1]:
                    bucket(day)["tracks"].append((t, share))
    return dict(days=[
        dict(date=day.isoformat(),
             summary=dict(total_distance=miles(sum(t["metres"] * share for t, share in data["tracks"])), distance_unit="mi"),
             entries=[visit_entry(v) for v in data["visits"]] + [journey_entry(t, day, share) for t, share in data["tracks"]])
        for day, data in sorted(days.items())])


def features(start, end):
    chosen = [t for t in TRACKS if start is None or (t["end"] >= start and t["start"] <= end)]
    return [dict(type="Feature",
                 geometry=dict(type="LineString", coordinates=[[lng, lat] for lat, lng in path(*t["stops"])]),
                 properties=dict(id=t["id"], start_at=t["start"].isoformat(), end_at=t["end"].isoformat(),
                                 distance=t["metres"], dominant_mode=t["mode"]))
            for t in sorted(chosen, key=lambda t: t["start"], reverse=True)]


class State:
    def __init__(self):
        self.reset()

    def reset(self):
        self.log = []
        self.mode = {}
        self.key = KEY
        self.released = threading.Event()
        self.held = threading.Event()


STATE = State()


class Handler(BaseHTTPRequestHandler):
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

    def json(self, value, headers=()):
        self.answer(200, json.dumps(value).encode(), [("Content-Type", "application/json"), *headers])

    def control(self, what, body=""):
        if what == "reset":
            STATE.released.set()
            STATE.reset()
        elif what.startswith("mode/"):
            STATE.mode[what[5:]] = body
        elif what == "log":
            return self.answer(200, "".join(line + "\n" for line in STATE.log).encode())
        elif what == "held":
            STATE.held.wait(30)
        elif what == "release":
            STATE.released.set()
            STATE.held.clear()
        self.answer(200)

    def do_POST(self):
        split = urlsplit(self.path)
        if split.path.startswith("/_ctl/"):
            return self.control(split.path[6:], self.rfile.read(int(self.headers.get("Content-Length") or 0)).decode())
        STATE.log.append(f"POST {self.path}")
        self.answer(405)

    def do_GET(self):
        split = urlsplit(self.path)
        query = {k: v[0] for k, v in parse_qs(split.query).items()}
        if split.path.startswith("/_ctl/"):
            return self.control(split.path[6:])
        sent = self.headers.get("Authorization")
        keyed = sent == f"Bearer {STATE.key}"
        STATE.log.append(f"GET {self.path} {'keyed' if keyed else 'bare' if sent is None else 'wrong'}")
        mode = STATE.mode
        if mode.get("hold") and mode["hold"] in self.path:
            mode.pop("hold")
            STATE.released.clear()
            STATE.held.set()
            STATE.released.wait(60)
        if mode.get("redirect"):
            return self.answer(302, headers=[("Location", mode["redirect"] + self.path)])
        if not keyed:
            return self.answer(401)
        if mode.get("status"):
            return self.answer(int(mode["status"]))
        if mode.get("damaged"):
            return self.answer(200, mode["damaged"].encode(), [("Content-Type", "application/json")])
        if split.path == "/api/v1/users/me":
            return self.json(dict(user=dict(id=1, settings=dict(timezone=ZONE_NAME))))
        if split.path == "/api/v1/timeline":
            return self.json(timeline(moment(query["start_at"]), moment(query["end_at"])))
        page = int(query.get("page", "1"))
        per_page = min(int(query.get("per_page", "100")), int(mode.get("page_size") or 10000))
        if split.path == "/api/v1/tracks":
            ranged = "start_at" in query
            found = features(moment(query["start_at"]) if ranged else None, moment(query["end_at"]) if ranged else None)
            return self.paged(found, page, per_page, lambda some: dict(type="FeatureCollection", features=some))
        if split.path == "/api/v1/points":
            first, last = int(query["start_at"]), int(query["end_at"])
            found = [dict(id=i, latitude=str(lat), longitude=str(lng), timestamp=t)
                     for i, (t, lat, lng) in enumerate(points()) if first <= t <= last]
            return self.paged(found, page, per_page, lambda some: some)
        self.answer(404)

    def paged(self, found, page, per_page, wrap):
        pages = -(-len(found) // per_page)
        self.json(wrap(found[(page - 1) * per_page:page * per_page]),
                  [("X-Current-Page", str(page)), ("X-Total-Pages", str(pages))])


if __name__ == "__main__":
    server = ThreadingHTTPServer(("127.0.0.1", int(sys.argv[1]) if len(sys.argv) > 1 else 0), Handler)
    server.daemon_threads = True
    print(server.server_address[1], flush=True)
    server.serve_forever()
