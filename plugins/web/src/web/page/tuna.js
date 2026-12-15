import { action, actions, getPath, mergePatch } from "datastar";

// A post goes once, as its item happens: a lost post loses its item,
// and no post cancels another, since each carries an item of its own.
const options = { retryMaxCount: 0, requestCancellation: "disabled" };

// The page gives out two runs of numbers, one for what the user did and
// one for what the page tells, and each post says how many of the other
// kind came before it, so Tuna can put both back in the order made
// though it waits for a missing input and not for a missing report.
// A merge patch merges into the object already there, so the last
// post's item is removed first, or its fields would ride on this one.
// It reads null as "remove", so a field whose value is null or
// undefined, in the item or in any object within it, never reaches
// Tuna: an item says "none" by leaving the field out.
function send(ctx, kind, number, own, other, item) {
  const n = getPath(own) + 1;
  mergePatch({ event: null, report: null });
  mergePatch({ [own]: n, [kind]: { ...item, [number]: n }, after: getPath(other) });
  return actions.post(ctx, "/input", options);
}

export function event(ctx, item) {
  return send(ctx, "event", "n", "_inputs", "_reports", item);
}

export function report(ctx, item) {
  return send(ctx, "report", "r", "_reports", "_inputs", item);
}

action({ name: "tunaEvent", apply: event });
action({ name: "tunaReport", apply: report });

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
