import { tell } from "native";

function onSegmentThatActs(target) {
  return target.closest("[data-tuna-at], [data-key]").closest(".title-bar-segment") !== null;
}

let secondPress = null;

// The page tells the app itself, since a trip to a distant Tuna could
// outlast the press. The press is kept from the page's other scripts, or
// Tuna would run what the button is bound to on the view the row is of.
window.addEventListener("mousedown", (e) => {
  secondPress = null;
  if (!(e.target instanceof Element) || e.target.closest(".title-bar") === null || onSegmentThatActs(e.target)) return;
  e.stopPropagation();
  e.preventDefault();
  if (e.button !== 0) return;
  if (e.detail === 1) tell({ type: "drag-window" });
  if (e.detail === 2) secondPress = { x: e.clientX, y: e.clientY };
}, { capture: true });

window.addEventListener("mouseup", (e) => {
  if (e.button !== 0 || secondPress === null) return;
  const { x, y } = secondPress;
  secondPress = null;
  if (e.clientX === x && e.clientY === y) tell({ type: "title-bar-double-click" });
}, { capture: true });
