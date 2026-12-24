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

// The modifiers held for the next key by an app's own keys. Each has the
// number of the press that held it, and is LOCKED when it stays held.
let held = [];
let used = 0;
let onUse = null;

// The app learns of a use after it, so what it tells may still hold a
// press that is used.
export function hold(modifiers, tellUse) {
  held = modifiers.filter((m) => m.locked || m.press > used);
  onUse = tellUse;
}

export const holding = () => held.length > 0;

export function release() {
  const names = held.map((m) => m.name);
  if (held.length > 0) {
    used = Math.max(...held.map((m) => m.press));
    held = held.filter((m) => m.locked);
    onUse(used);
  }
  return names;
}

// An emoji a modifier took would be a key nothing is bound to, and lost.
export const takesHeld = (key) => !/\p{Extended_Pictographic}/u.test(key);

export function press(key, code = "", names = []) {
  const taken = release();
  const all = takesHeld(key) ? [...new Set([...names, ...taken])] : names;
  event({ type: "key", key, code, modifiers: all });
  return all;
}

// A character's text comes after its keydown, in Safari on an iPhone
// milliseconds after, so what an app's own keys do in between waits for
// it, or it would come before the character.
let coming = null;
let waiting = [];

export function inTurn(act) {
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

function onScreenKey(e) {
  return e.target instanceof Element ? e.target.closest("[data-key]") : null;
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
      // would take it as a press in a view.
      case "mousedown":
        onScreenKeyPressed = onScreenKey(e) !== null;
        if (onScreenKeyPressed) {
          e.preventDefault();
          e.stopPropagation();
        }
        return;
      case "auxclick":
      case "contextmenu":
        if (onScreenKeyPressed) e.preventDefault();
        return;
      case "click": {
        const key = onScreenKey(e);
        if (key === null || e.button !== 0) return;
        e.preventDefault();
        return event({ type: "key", name: key.getAttribute("data-key") });
      }
    }
  },
});
