import { event as send } from "tuna";

// A left press or a tap outside a menu that stands at a place only closes it,
// so the whole gesture is kept from what is under it. A right press goes
// through, to open a menu there.
let keeping = false;

function outside(target) {
  const menu = document.querySelector(".transient-menu[data-at-place]");
  if (menu === null || !(target instanceof Element)) return false;
  // The sheet's scrim is drawn inside the popup it darkens the page around.
  return target.closest(".transient-scrim") !== null || !menu.closest(".float-child").contains(target);
}

function keep(event) {
  event.preventDefault();
  event.stopImmediatePropagation();
}

window.addEventListener("pointerdown", (event) => {
  keeping = event.isPrimary && event.button === 0 && outside(event.target);
  if (!keeping) return;
  keep(event);
  send({ type: "transient-dismiss" });
}, { capture: true });

// The rest of the gesture, which comes whether or not the menu is still drawn.
// A finger's press is not kept from scrolling and clicking by its pointerdown.
for (const type of ["pointerup", "mousedown", "mouseup", "click", "touchstart", "touchend"]) {
  window.addEventListener(type, (event) => {
    if (keeping && event.isTrusted) keep(event);
  }, { capture: true, passive: false });
}
