import { action } from "datastar";
import { editable, focusText, leaveText } from "views-layer";

// The page ends where the keyboard on a phone's screen begins. Some
// browsers shrink the page for it and some only what is seen of the page,
// and none says that it is open: it is what takes this much of the height
// at once, more than an iPad's bar of shortcuts takes.
const keyboardHeight = 120;

const root = document.documentElement;
const seen = window.visualViewport;
const byTouch = matchMedia("(hover: none) and (pointer: coarse)");

let open = false;
let width = 0;
let extreme = 0;
let drag = null;

const scaleKey = "layout-page-scale";
const scaleStep = 1.1;
const leastSteps = -7;
const mostSteps = 11;
let steps = 0;

function follow(height) {
  const touch = byTouch.matches;
  // The tallest since the keyboard closed, or the shortest since it
  // opened, at this width: a phone turned keeps its keyboard.
  extreme = !touch || root.clientWidth !== width ? height : open ? Math.min(extreme, height) : Math.max(extreme, height);
  width = root.clientWidth;
  const now = touch && (open ? height - extreme <= keyboardHeight : extreme - height > keyboardHeight);
  if (now === open) return;
  open = now;
  extreme = height;
  root.toggleAttribute("data-on-screen-keyboard", open);
  // A listener that may refuse a scroll delays every one.
  const change = open ? window.addEventListener : window.removeEventListener;
  change.call(window, "touchstart", dragStart, { capture: true, passive: true });
  change.call(window, "touchmove", dragMove, { capture: true, passive: false });
}

function fit() {
  if (Math.abs(seen.scale - 1) > 0.01) return;
  follow(seen.height);
  const covered = byTouch.matches && root.clientHeight - seen.height > 1;
  root.style.setProperty("--layout-page-height", covered ? `${seen.height}px` : "");
  root.style.setProperty("--layout-page-top", covered ? `${seen.offsetTop}px` : "");
}

function scrolls(el, size, room, overflow) {
  return el instanceof Element && el[size] > el[room] && /auto|scroll/.test(getComputedStyle(el)[overflow]);
}

function selecting(target) {
  const selection = document.getSelection();
  return selection !== null && !selection.isCollapsed && target instanceof HTMLElement && target.isContentEditable;
}

// Safari lets a finger move the whole page over an open keyboard, unless
// something under the finger scrolls that way.
function dragStart(e) {
  const under = e.composedPath();
  const down = under.some((el) => scrolls(el, "scrollHeight", "clientHeight", "overflowY"));
  const across = under.some((el) => scrolls(el, "scrollWidth", "clientWidth", "overflowX"));
  drag = down || e.touches.length > 1 ? null : { from: e.touches[0], across };
}

// The first move alone can refuse the scroll, however small it is, and a
// long press selects a word before it.
function dragMove(e) {
  if (drag === null || !e.cancelable || selecting(e.target)) return;
  const x = Math.abs(e.touches[0].clientX - drag.from.clientX);
  const y = Math.abs(e.touches[0].clientY - drag.from.clientY);
  if (!drag.across || y > x) e.preventDefault();
}

// A phone closes its keyboard when nothing edited has the focus, and iOS
// opens it only for a focus made while a touch is handled, so no command
// of Tuna's could. Android closes it and leaves the text its focus, which
// has to go before a focus opens it again.
action({
  name: "tunaToggleKeyboard",
  apply() {
    leaveText();
    if (!open && editable() !== null) focusText();
  },
});

// Every length of the page is a multiple of the root's font size, so all
// of it scales, where the CSS zoom property would leave elements' boxes
// and their client sizes in different units. A percentage keeps the size
// the reader set in the browser as the base.
function scale(to) {
  steps = Math.min(Math.max(Math.trunc(to) || 0, leastSteps), mostSteps);
  root.style.fontSize = steps === 0 ? "" : `${100 * scaleStep ** steps}%`;
}

action({
  name: "tunaScalePage",
  apply(ctx, by) {
    scale(by === 0 ? 0 : steps + by);
    // A browser told to store nothing raises.
    try {
      localStorage.setItem(scaleKey, steps);
    } catch {}
  },
});

// Raised in the browser's other pages of this Tuna, never in the one that
// stored it. Its key is null when everything stored was cleared.
window.addEventListener("storage", (e) => {
  if (e.key === scaleKey || e.key === null) scale(e.newValue);
});

try {
  scale(localStorage.getItem(scaleKey));
} catch {}

seen.addEventListener("resize", fit);
seen.addEventListener("scroll", fit);
// As when a keyboard with a trackpad is put on a tablet.
byTouch.addEventListener("change", fit);
fit();
