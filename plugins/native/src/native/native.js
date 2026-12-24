import { action } from "datastar";
import { report } from "tuna";

const app = globalThis.tunaApp;

export const tell = (message) => app?.postMessage(JSON.stringify(message));

app?.addEventListener("message", (e) => report({ type: "native", message: JSON.parse(e.data) }));

action({ name: "tunaTellApp", apply: (ctx, message) => tell(message) });

// The app may answer at once, and Datastar posts what the page reports
// only from a timer it has set by now, which runs before this one.
setTimeout(() => tell({ type: "hello" }));
