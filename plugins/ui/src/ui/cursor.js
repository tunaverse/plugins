// A host for graphs the server draws, which adds the one thing the browser
// does by itself: a cursor that follows the pointer. It says where the
// cursor is, and what is there, as custom properties of a box around the
// page, which what is inside inherits, so a screen that arrives meanwhile
// has nothing to put back. Rocket takes a host's children for the
// component's own and rewrites their data attributes, which here are views'
// marks, so this is a plain element.

const sheet = new CSSStyleSheet();
sheet.replaceSync(":host { display: block; } div { display: contents; }");

export function nearest(values, sought) {
  let low = 0;
  let high = values.length - 1;
  while (low < high) {
    const middle = (low + high) >> 1;
    if (values[middle] < sought) low = middle + 1;
    else high = middle;
  }
  return low > 0 && sought - values[low - 1] < values[low] - sought ? low - 1 : low;
}

// A subclass gives `prefix`, the start of its properties' names, `follow`,
// which says where the pointer is by calling `point`, and `properties`,
// what to say there: it is asked with null, and before any data has come,
// too. It may add attributes, and override `loaded`, `left`,
// `shown`, `listen` and `disconnectedCallback`.
export class Cursor extends HTMLElement {
  static observedAttributes = ["src", "at"];
  data = null;
  #box = null;
  #source = null;
  #pointed = null;
  #pointer = null;
  #queued = false;
  #written = new Set();
  #events = null;

  connectedCallback() {
    if (this.shadowRoot === null) {
      const root = this.attachShadow({ mode: "open" });
      root.adoptedStyleSheets = [sheet];
      this.#box = document.createElement("div");
      this.#box.append(document.createElement("slot"));
      root.append(this.#box);
    }
    this.#events = new AbortController();
    const signal = this.#events.signal;
    const follow = (event) => {
      this.#pointer = { x: event.clientX, y: event.clientY };
      this.follow(event.target, event.clientX, event.clientY);
    };
    this.addEventListener("pointermove", follow, { signal });
    this.addEventListener("pointerdown", follow, { signal });
    this.addEventListener("pointerleave", () => {
      this.#pointer = null;
      this.left();
    }, { signal });
    this.listen(signal);
    this.#later();
  }

  // Without this the browser disconnects and connects an element that a
  // morph moves.
  connectedMoveCallback() {}

  disconnectedCallback() {
    this.#events.abort();
  }

  attributeChangedCallback() {
    this.#later();
  }

  listen() {}

  follow() {}

  left() {
    this.point(null);
  }

  loaded(data) {
    return data;
  }

  properties() {
    return {};
  }

  shown() {}

  // Where the cursor is: an index into the data, or null for where the `at`
  // attribute says, or nowhere. CHANGED says that something else that shows
  // has changed, so the same place is shown again.
  point(at, changed = false) {
    if (at === this.#pointed && !changed) return;
    this.#pointed = at;
    this.show();
  }

  number(name) {
    const value = this.getAttribute(name);
    return value === null ? null : Number(value);
  }

  // A screen changes the attributes one by one.
  #later() {
    if (this.#queued) return;
    this.#queued = true;
    queueMicrotask(() => {
      this.#queued = false;
      if (!this.isConnected) return;
      this.#load();
      this.show();
    });
  }

  #load() {
    const source = this.getAttribute("src");
    if (source === this.#source) return;
    this.#source = source;
    this.data = null;
    this.#pointed = null;
    if (source === null) return;
    fetch(source)
      .then((answer) => {
        if (!answer.ok) throw new Error(`${answer.status}`);
        return answer.json();
      })
      .then((data) => {
        if (source !== this.#source) return;
        this.data = this.loaded(data);
        this.show();
        // The graphs may be others than the ones the pointer was over.
        const pointer = this.#pointer;
        const under = pointer && document.elementFromPoint(pointer.x, pointer.y);
        if (under && this.contains(under)) this.follow(under, pointer.x, pointer.y);
      })
      .catch((error) => {
        if (source === this.#source) this.#source = null;
        console.warn(error);
      });
  }

  show() {
    const at = this.data ? (this.#pointed ?? this.number("at")) : null;
    const properties = this.properties(at);
    const names = new Set(Object.keys(properties));
    for (const name of this.#written) if (!names.has(name)) this.#box.style.removeProperty(`--${this.prefix}-${name}`);
    for (const name of names) this.#box.style.setProperty(`--${this.prefix}-${name}`, properties[name]);
    this.#written = names;
    this.shown(at);
  }
}
