import { action } from "datastar";
import { event, report } from "tuna";

const fingers = new Map();

function board() {
  return document.getElementById("keyboard");
}

function keyAt(x, y) {
  const b = board();
  if (b === null) return null;
  const hit = document.elementFromPoint(x, y)?.closest(".keyboard-key, .keyboard-handle");
  if (hit && b.contains(hit)) return hit;
  let best = null;
  let bestDistance = Infinity;
  for (const key of b.querySelectorAll(".keyboard-key, .keyboard-handle")) {
    const r = key.getBoundingClientRect();
    if (r.width === 0 || r.height === 0) continue;
    const dx = Math.max(r.left - x, 0, x - r.right);
    const dy = Math.max(r.top - y, 0, y - r.bottom);
    const distance = dx * dx + dy * dy;
    if (distance < bestDistance) {
      best = key;
      bestDistance = distance;
    }
  }
  return best;
}

function place(key, x, y) {
  const r = key.getBoundingClientRect();
  return { key: key.id, x: (x - r.left) / r.width, y: (y - r.top) / r.height };
}

function light(key) {
  key.setAttribute("data-pressed", "");
}

// Two fingers may rest on one key.
function unlight(key) {
  for (const f of fingers.values()) if (f.key.id === key.id) return;
  key.removeAttribute("data-pressed");
  document.getElementById(key.id)?.removeAttribute("data-pressed");
}

function tick() {
  if (typeof navigator.playHaptics === "function") navigator.playHaptics("tick");
  else if (typeof navigator.vibrate === "function") navigator.vibrate(10);
}

// One move item per finger is in flight, carrying every point since the
// last, so a moving finger costs Tuna one batch a round trip.
function sendMoves(ctx, finger) {
  if (finger.moving || finger.points.length === 0) return;
  const points = finger.points;
  finger.points = [];
  finger.moving = true;
  const sent = () => {
    finger.moving = false;
    if (fingers.get(finger.id) === finger) sendMoves(ctx, finger);
  };
  event(ctx, { type: "keyboard", action: "move", finger: finger.id, points }).then(sent, sent);
}

// Tuna counts a held key's repeats from these reports' times, so a slow
// network makes repeats late, never extra.
function reportHold(ctx, finger) {
  if (fingers.get(finger.id) !== finger) return;
  if (!finger.holding && finger.key.isConnected && finger.key.hasAttribute("data-keyboard-repeats")) {
    finger.holding = true;
    const sent = () => {
      finger.holding = false;
    };
    event(ctx, { type: "keyboard", action: "hold", finger: finger.id, t: performance.now() }).then(sent, sent);
  }
  requestAnimationFrame(() => reportHold(ctx, finger));
}

function pressed(ctx, e) {
  // A touch on the keys never scrolls, selects, focuses or makes the
  // mouse events the views plugin would take for a click.
  e.preventDefault();
  const key = keyAt(e.clientX, e.clientY);
  if (key === null) return;
  const old = fingers.get(e.pointerId);
  if (old) unlight(old.key);
  const finger = { id: e.pointerId, key, downKey: key.id, points: [], moving: false, holding: false };
  fingers.set(e.pointerId, finger);
  light(key);
  if (board().hasAttribute("data-haptics")) tick();
  requestAnimationFrame(() => reportHold(ctx, finger));
  return event(ctx, { type: "keyboard", action: "down", finger: e.pointerId, ...place(key, e.clientX, e.clientY),
                      t: e.timeStamp });
}

function moved(ctx, e) {
  const finger = fingers.get(e.pointerId);
  if (finger === undefined) return;
  const coalesced = typeof e.getCoalescedEvents === "function" ? e.getCoalescedEvents() : [];
  for (const c of coalesced.length > 0 ? coalesced : [e]) {
    const key = keyAt(c.clientX, c.clientY);
    if (key === null) continue;
    const p = place(key, c.clientX, c.clientY);
    finger.points.push([p.key, p.x, p.y, c.timeStamp]);
    if (key.id !== finger.key.id) {
      const left = finger.key;
      finger.key = key;
      unlight(left);
      light(key);
    } else if (key !== finger.key) {
      finger.key = key;
    }
  }
  sendMoves(ctx, finger);
}

// A tap's click comes after its pointer events; only a click with none
// before it, as assistive technology makes, is a press of its own.
let lastUp = null;

// Tuna quits on an up as it arrives when the finger lifts on the key it
// pressed and that key's tap gives a quit key, so the up says which.
function released(ctx, e) {
  const finger = fingers.get(e.pointerId);
  if (finger === undefined) return;
  fingers.delete(e.pointerId);
  unlight(finger.key);
  if (finger.points.length > 0) {
    event(ctx, { type: "keyboard", action: "move", finger: finger.id, points: finger.points });
    finger.points = [];
  }
  if (e.type === "pointercancel") {
    return event(ctx, { type: "keyboard", action: "cancel", finger: finger.id, t: e.timeStamp });
  }
  const key = keyAt(e.clientX, e.clientY) ?? finger.key;
  lastUp = { key: key.id, t: e.timeStamp };
  return event(ctx, { type: "keyboard", action: "up", finger: finger.id, ...place(key, e.clientX, e.clientY),
                      t: e.timeStamp, tap: key.id === finger.downKey });
}

function clicked(ctx, e) {
  const key = e.target instanceof Element ? e.target.closest(".keyboard-key, .keyboard-handle") : null;
  if (key === null) return;
  e.preventDefault();
  if (lastUp !== null && lastUp.key === key.id && e.timeStamp - lastUp.t < 1000) {
    lastUp = null;
    return;
  }
  return event(ctx, { type: "keyboard", action: "press", key: key.id });
}

action({
  name: "tunaFinger",
  apply(ctx, e) {
    switch (e.type) {
      case "pointerdown":
        return pressed(ctx, e);
      case "pointermove":
        return moved(ctx, e);
      case "pointerup":
      case "pointercancel":
        return released(ctx, e);
      case "click":
        return clicked(ctx, e);
    }
  },
});

// Tuna keeps no identity for a device, so the device keeps its own
// choice, as a browser keeps its settings.
const choiceKey = "tuna-keyboard";

function chosen() {
  try {
    const v = localStorage.getItem(choiceKey);
    return v === null ? null : v === "on";
  } catch {
    return null;
  }
}

action({
  name: "tunaKeyboardChoose",
  apply(ctx, on) {
    try {
      localStorage.setItem(choiceKey, on ? "on" : "off");
    } catch {
      // A page that may not store keeps the choice until it reloads.
    }
  },
});

// An event's field set to null is not sent, so a device with no choice
// sends none.
action({
  name: "tunaKeyboardDevice",
  apply(ctx) {
    const choice = chosen();
    return report(ctx, { type: "keyboard", action: "device", coarse: matchMedia("(pointer: coarse)").matches,
                         fine: matchMedia("(any-pointer: fine)").matches, ...(choice === null ? {} : { chosen: choice }) });
  },
});

// tuna-media tells its first answer as it is defined, so it is loaded
// once the action its listener calls is registered.
import("media");
