import { action } from "datastar";
import { report } from "tuna";
import { hold, press } from "keys";

const app = globalThis.tunaApp;

export const tell = (message) => app?.postMessage(JSON.stringify(message));

app?.addEventListener("message", (e) => {
  const message = JSON.parse(e.data);
  if (message.type === "key") press(message.key, "", message.modifiers);
  else if (message.type === "modifiers") hold(message.held, (used) => tell({ type: "modifiers-used", press: used }));
  else report({ type: "native", message });
});

action({ name: "tunaTellApp", apply: (ctx, message) => tell(message) });

// The app may answer at once, and Datastar posts what the page reports
// only from a timer it has set by now, which runs before this one.
setTimeout(() => tell({ type: "hello" }));
