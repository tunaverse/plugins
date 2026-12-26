import { action } from "datastar";
import { event, report, upload } from "tuna";
import { spotUnder } from "views-spot";

const refused = (error) => {
  const name = error?.name;
  return report({
    type: "clipboard",
    outcome: "refused",
    reason: typeof name === "string" && /^[A-Za-z]{1,64}$/.test(name) ? name : "Error",
  });
};

// WebKit lets a page write only in the task of a tap, and Tuna sends the
// text after it, so a tap on an element marked data-copies begins the
// write there, with the text still to come. Taps may come faster than
// their texts, which come in the taps' order.
const begun = [];
const mostSeconds = 10;

action({
  name: "tunaBeginCopy",
  apply(ctx, e) {
    if (!(e.target instanceof Element) || e.target.closest("[data-copies]") === null) return;
    if (navigator.clipboard?.write === undefined || typeof ClipboardItem !== "function") return;
    const { promise, resolve, reject } = Promise.withResolvers();
    const copy = {
      refused: false,
      give(text) {
        resolve(new Blob([text], { type: "text/plain" }));
        return written.catch(refused);
      },
      drop() {
        const i = begun.indexOf(copy);
        if (i >= 0) begun.splice(i, 1);
        reject(new Error("nothing was copied"));
      },
    };
    const written = navigator.clipboard.write([new ClipboardItem({ "text/plain": promise })]);
    begun.push(copy);
    // WebKit refuses a write under way as the next tap begins its own. The
    // tap stays in the list, or its text would go to the next one.
    written.catch(() => { copy.refused = true });
    promise.catch(() => {});
    setTimeout(copy.drop, 1000 * mostSeconds);
  },
});

action({
  name: "tunaCopy",
  apply(ctx, text) {
    const clipboard = navigator.clipboard;
    if (clipboard === undefined) return report({ type: "clipboard", outcome: "unavailable" });
    const copy = begun.shift();
    if (copy !== undefined && !copy.refused) return copy.give(text);
    // A later tap waits for its own text, which is what is to be copied.
    if (copy !== undefined && begun.length > 0) return;
    return clipboard.writeText(text).catch(refused);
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
