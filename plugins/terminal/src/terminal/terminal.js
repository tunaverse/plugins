import { action } from "datastar";
import { event } from "tuna";

const canvas = document.createElement("canvas").getContext("2d", { willReadFrequently: true });

// A canvas turns any CSS colour into sRGB bytes.
function hex(color) {
  canvas.clearRect(0, 0, 1, 1);
  canvas.fillStyle = "#000";
  canvas.fillStyle = color;
  canvas.fillRect(0, 0, 1, 1);
  const [r, g, b] = canvas.getImageData(0, 0, 1, 1).data;
  return "#" + [r, g, b].map((n) => n.toString(16).padStart(2, "0")).join("");
}

let last = null;

action({
  name: "tunaColors",
  apply(ctx) {
    const probe = ctx.el.querySelector(".terminal");
    const style = getComputedStyle(probe);
    const item = {
      type: "terminal-colors",
      foreground: hex(style.color),
      background: hex(style.backgroundColor),
      cursor: hex(style.caretColor),
      palette: [...probe.querySelectorAll("[data-face]")].map((span) => hex(getComputedStyle(span).color)),
    };
    const text = JSON.stringify(item);
    if (text === last) return;
    last = text;
    return event(ctx, item);
  },
});

// tuna-media tells its first answer as it is defined, so it is loaded
// once the action its listener calls is registered.
import("media");
