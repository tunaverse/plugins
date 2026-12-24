import { action } from "datastar";
import { report } from "tuna";
import { hold, inTurn, press } from "keys";

const app = globalThis.tunaApp;

export const tell = (message) => app?.postMessage(JSON.stringify(message));

// What the app's last key took, which it keeps while it repeats.
let taken = [];

// WebKit opens a phone's keyboard for a focus made while the app's
// message is handled, and for none that a later screen makes.
function openKeyboard() {
  const text = document.querySelector('[contenteditable="true"]');
  text?.blur();
  text?.focus({ preventScroll: true });
}

app?.addEventListener("message", (e) => {
  const message = JSON.parse(e.data);
  if (message.type === "key") inTurn(() => { taken = press(message.key, "", message.repeat ? taken : message.modifiers); });
  else if (message.type === "modifiers") inTurn(() => hold(message.held, (used) => tell({ type: "modifiers-used", press: used })));
  else if (message.type === "open-keyboard") openKeyboard();
  else report({ type: "native", message });
});

action({ name: "tunaTellApp", apply: (ctx, message) => tell(message) });

// The app may answer at once, and Datastar posts what the page reports
// only from a timer it has set by now, which runs before this one.
setTimeout(() => tell({ type: "hello" }));
