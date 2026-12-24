import { action } from "datastar";
import { event } from "tuna";

const mac = /Mac|iPhone|iPad/.test(navigator.platform);

// The browser reports Alt without its side, so the page follows each
// Option key's own presses.
let leftOption = false;
let rightOption = false;

const modifierKeys = new Set([
  "", "Shift", "Control", "Alt", "AltGraph", "Meta", "OS", "Super", "Hyper", "CapsLock", "NumLock",
  "ScrollLock", "Fn", "FnLock", "Symbol", "SymbolLock", "Process", "Compose", "Unidentified",
]);

// The browser fires its paste event, the one way a page reads the
// clipboard, only for its own paste keys: Cmd-V on a Mac; elsewhere
// Ctrl-Shift-V and Shift-Insert, since Ctrl-V is C-v.
function pasteKey(e) {
  const v = e.key === "v" || e.key === "V";
  if (mac) return v && e.metaKey && !e.ctrlKey && !e.altKey && !e.shiftKey;
  if (e.altKey || e.metaKey) return false;
  return (v && e.ctrlKey && e.shiftKey) || (e.key === "Insert" && e.shiftKey && !e.ctrlKey);
}

// The modifiers held for the next key by keys drawn on the screen, under
// the names those keys have: "once" for one key, "locked" until let go.
const modifierOf = new Map([["C-", "control"], ["M-", "alt"], ["s-", "super"]]);
const held = new Map();
const fingers = new Map();

export const holding = () => held.size > 0;

export function release() {
  const names = [...held.keys()].map((key) => modifierOf.get(key));
  for (const f of fingers.values()) if (held.has(f.key)) f.used = true;
  for (const [key, state] of held) if (state === "once") held.delete(key);
  if (names.length > 0) showHeld();
  return names;
}

// A modifier whose key is no longer in sight could not be let go.
function showHeld() {
  const drawn = [...document.querySelectorAll("[data-key][aria-pressed]")];
  const nameOn = (el) => el.getAttribute("data-key");
  for (const key of held.keys()) {
    if (!drawn.some((el) => nameOn(el) === key && el.checkVisibility())) held.delete(key);
  }
  for (const el of drawn) {
    const down = [...fingers.values()].some((f) => f.key === nameOn(el));
    el.setAttribute("aria-pressed", String(held.has(nameOn(el))));
    el.toggleAttribute("data-key-locked", held.get(nameOn(el)) === "locked" && !down);
  }
}

// Each screen draws the modifiers let go.
new MutationObserver(() => { if (holding()) showHeld(); })
  .observe(document.body, { subtree: true, attributes: true, attributeFilter: ["data-count"] });

// An emoji a modifier took would be a key nothing is bound to, and lost.
export const takesHeld = (key) => !/\p{Extended_Pictographic}/u.test(key);

export function press(key, code = "", names = []) {
  const taken = release();
  const all = takesHeld(key) ? [...new Set([...names, ...taken])] : names;
  event({ type: "key", key, code, modifiers: all });
}

// A character's text comes after its keydown, in Safari on an iPhone
// milliseconds after, so what keys drawn on the screen do in between
// waits for it, or it would come before the character.
let coming = null;
let waiting = [];

function inTurn(act) {
  if (coming === null) act();
  else waiting.push(act);
}

function came() {
  coming = null;
  for (const act of waiting.splice(0)) act();
}

function modifiers(e) {
  const names = [];
  if (e.getModifierState("AltGraph")) {
    names.push("alt-graph");
  } else {
    if (e.ctrlKey) names.push("control");
    if (e.altKey && !mac) names.push("alt");
    // A press of either Option the page missed, as when it came before
    // the page had focus, leaves no side; the left one is the usual.
    if (e.altKey && mac && (leftOption || !rightOption)) names.push("left-option");
    if (e.altKey && mac && rightOption) names.push("right-option");
  }
  if (e.shiftKey) names.push("shift");
  if (e.metaKey) names.push("super");
  return names;
}

// A character typed into text the page edits natively comes back as the
// browser's beforeinput, which an input method, autocorrection or
// dictation sends too, and is told from there: taken here as well, it
// would reach Tuna twice. Text the selection is not in takes nothing.
function typedNatively(e) {
  if (e.ctrlKey || e.altKey || e.metaKey || [...e.key].length !== 1) return false;
  if (!(e.target instanceof HTMLElement) || !e.target.isContentEditable) return false;
  const s = document.getSelection();
  return s !== null && s.rangeCount > 0 && e.target.contains(s.anchorNode) && e.target.contains(s.focusNode);
}

function typed(e) {
  // Key code 229 marks a key an input method takes, in browsers that do
  // not set isComposing on the first one.
  if (e.isComposing || e.keyCode === 229 || modifierKeys.has(e.key)) return;
  // A dead key starts a composed character, except under an Option key,
  // which Tuna may take as Meta.
  if (e.key === "Dead" && !(mac && e.altKey)) return;
  if ([...e.key].length !== 1 && !/^[A-Za-z0-9]+$/.test(e.key)) return;
  if (pasteKey(e)) return;
  if (!(holding() && takesHeld(e.key)) && typedNatively(e)) {
    coming = { key: e.key, code: e.code };
    return;
  }
  e.preventDefault();
  return press(e.key, e.code, modifiers(e));
}

const onScreenKey = (target) => (target instanceof Element ? target.closest("[data-key]") : null);

const doubleTap = 350;
const repeatDelay = 400;
const repeatInterval = 60;

let tapped = { key: "", at: 0 };

function send(keys, names) {
  keys.split(" ").forEach((name, i) => event({ type: "key", name, modifiers: i === 0 ? names : [] }));
}

// A screen may draw another key in the element while a finger is on it.
const isOn = (f, target) => onScreenKey(target) === f.el && f.el.getAttribute("data-key") === f.key;

function repeat(f) {
  if (!f.el.isConnected || !isOn(f, f.el)) return;
  if (coming === null) {
    f.taken ??= release();
    send(f.key, f.taken);
  }
  f.timer = setTimeout(repeat, repeatInterval, f);
}

function fingerDown(e) {
  const el = onScreenKey(e.target);
  if (el === null || e.button !== 0) return;
  const f = { el, key: el.getAttribute("data-key"), before: undefined, used: false, taken: null, timer: 0 };
  fingers.set(e.pointerId, f);
  if (el.hasAttribute("data-key-repeats")) f.timer = setTimeout(repeat, repeatDelay, f);
  if (!modifierOf.has(f.key)) return;
  inTurn(() => {
    f.before = held.get(f.key);
    held.set(f.key, "locked");
    showHeld();
  });
}

function afterTap(f, at) {
  if (f.before === undefined) return "once";
  return f.before === "once" && tapped.key === f.key && at - tapped.at < doubleTap ? "locked" : undefined;
}

function fingerUp(e) {
  const f = fingers.get(e.pointerId);
  if (f === undefined) return;
  clearTimeout(f.timer);
  const on = e.type === "pointerup" && isOn(f, document.elementFromPoint(e.clientX, e.clientY));
  inTurn(() => {
    fingers.delete(e.pointerId);
    if (modifierOf.has(f.key)) {
      const state = f.used ? undefined : on ? afterTap(f, e.timeStamp) : f.before;
      if (state === undefined) held.delete(f.key);
      else held.set(f.key, state);
      tapped = { key: f.key, at: e.timeStamp };
      showHeld();
    } else if (on && f.taken === null) {
      send(f.key, release());
    }
  });
}

// A finger's click comes after its key is typed, and two fingers have one
// between them; a screen reader's may be all there is.
function clicked(e) {
  const el = onScreenKey(e.target);
  if (el === null || e.button !== 0) return;
  e.preventDefault();
  if (e.detail !== 0) return;
  const key = el.getAttribute("data-key");
  inTurn(() => {
    if (!modifierOf.has(key)) return send(key, release());
    if (!held.delete(key)) held.set(key, "once");
    showHeld();
  });
}

// What the browser does after a press on an on-screen key, a right
// press's menu or a middle click's action, is cancelled until the next
// press.
let onScreenKeyPressed = false;

action({
  name: "tunaKey",
  apply(ctx, e) {
    switch (e.type) {
      case "blur":
        leftOption = false;
        rightOption = false;
        return came();
      case "beforeinput":
        if (e.data === coming?.key) came();
        return;
      case "keyup":
      case "keydown":
        if (e.code === "AltLeft") leftOption = e.type === "keydown";
        if (e.code === "AltRight") rightOption = e.type === "keydown";
        if (e.type === "keydown" || e.code === coming?.code) came();
        return e.type === "keydown" ? typed(e) : undefined;
      // Stopped at the window, so the press reaches no listener that
      // would take it as a press in a view, one a finger's key uncovered
      // among them.
      case "mousedown":
        if (onScreenKeyPressed) {
          e.preventDefault();
          e.stopPropagation();
        }
        return;
      case "auxclick":
      case "contextmenu":
        if (onScreenKeyPressed) e.preventDefault();
        return;
      case "pointerdown":
        onScreenKeyPressed = onScreenKey(e.target) !== null;
        return fingerDown(e);
      case "pointerup":
      case "pointercancel":
        return fingerUp(e);
      case "click":
        return clicked(e);
    }
  },
});
