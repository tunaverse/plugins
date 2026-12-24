import { action } from "datastar";

// The page gives out two runs of numbers, one for what the user did and
// one for what the page tells, and each item says how many of the other
// kind came before it, so Tuna can put both back in the order made
// though it waits for a missing input and not for a missing report.
let inputs = 0;
let reports = 0;

// An item is raised on the body, not on the element of the action that
// made it: an action may learn its outcome after its element has left
// the page, and an event on such an element reaches no listener. The
// body's listener cancels the event it posts, so an item nothing posted
// is known here. Its number stays given out, so Tuna reports the gap.
function raise(detail) {
  if (document.body.dispatchEvent(new CustomEvent("tuna-post", { cancelable: true, detail }))) {
    throw new Error("no element posts the page's items");
  }
}

export function event(item) {
  inputs += 1;
  raise({ event: { ...item, n: inputs }, after: reports });
}

export function report(item) {
  reports += 1;
  raise({ report: { ...item, r: reports }, after: inputs });
}

action({ name: "tunaEvent", apply: (ctx, item) => event(item) });
action({ name: "tunaReport", apply: (ctx, item) => report(item) });

// An upload's body is bytes, which a Datastar post cannot carry, so it
// names its page by what the server drew on the body. It is not sent
// again: a stream's data, such as audio, is better lost than late. From a
// page at an app's own scheme, WebKit sends no body at all when a Blob or
// a File is any part of it, so what is given is read into memory first.
export async function upload(name, bytes, { signal } = {}) {
  return fetch(`/upload/${name}`, {
    signal,
    method: "POST",
    headers: { "Content-Type": "application/octet-stream", "Tuna-Client": document.body.getAttribute("data-tuna-client") },
    body: await new Response(bytes).arrayBuffer(),
  });
}
