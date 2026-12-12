import { action, actions, getPath, mergePatch } from "datastar";

// An event is posted once, as it happens: a lost post loses its event,
// and Tuna, which runs a page's events in the order of their numbers,
// waits only briefly for a missing one. No post cancels another, since
// each carries an event of its own.
const options = { retryMaxCount: 0, requestCancellation: "disabled" };

// A merge patch merges into the object already there, so the last
// event's fields are removed first, or they would ride on this one.
// It reads null as "remove", so a field whose value is null or
// undefined, in the event or in any object within it, never reaches
// Tuna: an event says "none" by leaving the field out.
export function event(ctx, item) {
  const n = getPath("_seq") + 1;
  mergePatch({ event: null });
  mergePatch({ _seq: n, event: { ...item, n } });
  return actions.post(ctx, "/input", options);
}

action({ name: "tunaEvent", apply: event });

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
