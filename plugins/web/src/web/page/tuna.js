import { action, getPath } from "datastar";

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

// Only a failed connection is retried, with the same body.
function post(url, body, delay = 250) {
  return fetch(url, { method: "POST", headers: { "Content-Type": "application/json" }, body })
    .then(() => undefined, () => new Promise((resolve) => {
      setTimeout(() => resolve(post(url, body, Math.min(delay * 2, 5000))), delay);
    }));
}

// An upload's body is bytes, which a Datastar post cannot carry. It is
// not sent again: a stream's data, such as audio, is better lost than
// late.
export function upload(name, bytes) {
  return fetch(`/upload/${name}`, {
    method: "POST",
    headers: { "Content-Type": "application/octet-stream", "Tuna-Client": getPath("client") },
    body: bytes,
  });
}

const procedures = new Map();

export function define(name, procedure) {
  procedures.set(name, procedure);
}

// An answer is not an event: the asking command holds the client's
// later events until it comes, so it must not queue behind them, and
// it is sent again until Tuna has it.
function answer(id, value) {
  post("/answer", JSON.stringify({ client: getPath("client"), id, value: value ?? null }));
}

// Tuna asks a page's procedures through a script it sends, which runs
// outside every module.
window.tuna = {
  // The asking command holds its client's keys until an answer comes,
  // so a procedure that throws, or whose promise rejects, still answers.
  ask(id, name, value) {
    const procedure = procedures.get(name);
    let result = null;
    try {
      if (procedure) result = procedure(value);
    } finally {
      if (result instanceof Promise) result.then((settled) => answer(id, settled), () => answer(id, null));
      else answer(id, result);
    }
  },
};
