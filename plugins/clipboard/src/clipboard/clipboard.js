import { action } from "datastar";
import { event, report, upload } from "tuna";
import { spotUnder } from "views-spot";

action({
  name: "tunaCopy",
  apply(ctx, text) {
    const clipboard = navigator.clipboard;
    if (clipboard === undefined) return report({ type: "clipboard", outcome: "unavailable" });
    return clipboard.writeText(text).catch((error) => {
      const name = error?.name;
      return report({
        type: "clipboard",
        outcome: "refused",
        reason: typeof name === "string" && /^[A-Za-z]{1,64}$/.test(name) ? name : "Error",
      });
    });
  },
});

// Tuna never hears of a paste whose input it discarded after a failed
// wait, so of the files waiting to be sent or forgotten only the newest
// few are kept.
const held = new Map();
const heldLimit = 16;
let lastHeld = 0;

function hold(files) {
  lastHeld += 1;
  held.set(lastHeld, files);
  if (held.size > heldLimit) held.delete(held.keys().next().value);
  return { type: "clipboard-media", id: lastHeld, files: files.map((f) => ({ type: f.type, name: f.name, size: f.size })) };
}

action({
  name: "tunaPaste",
  apply(ctx, e) {
    const text = e.clipboardData?.getData("text/plain") ?? "";
    if (text !== "") return event({ type: "paste", text });
    const files = Array.from(e.clipboardData?.files ?? []);
    if (files.length > 0) return event(hold(files));
  },
});

const carriesFiles = (e) => Array.from(e.dataTransfer?.types ?? []).includes("Files");

action({
  name: "tunaDragOver",
  apply(ctx, e) {
    if (!carriesFiles(e)) return;
    e.preventDefault();
    e.dataTransfer.dropEffect = "copy";
  },
});

action({
  name: "tunaDrop",
  apply(ctx, e) {
    if (!carriesFiles(e)) return;
    // The browser would otherwise leave the page for the file.
    e.preventDefault();
    const files = Array.from(e.dataTransfer.files);
    if (files.length === 0) return;
    const spot = e.target instanceof Element ? spotUnder(e.target, e.clientX, e.clientY)?.spot : null;
    return event({ ...hold(files), ...spot });
  },
});

// Each file goes as its own upload behind its question and index, so
// Tuna keeps only what it asked for.
action({
  name: "tunaSendMedia",
  async apply(ctx, { q, id }) {
    const files = held.get(id);
    held.delete(id);
    let sent = files !== undefined;
    try {
      for (const [i, file] of (files ?? []).entries()) {
        const header = new DataView(new ArrayBuffer(8));
        header.setUint32(0, q, true);
        header.setUint32(4, i, true);
        if (!(await upload("clipboard-media", new Blob([header, file]))).ok) {
          sent = false;
          break;
        }
      }
    } catch {
      sent = false;
    }
    return report({ type: "clipboard-media", q, sent });
  },
});

action({
  name: "tunaForgetMedia",
  apply(ctx, id) {
    held.delete(id);
  },
});
