import { highlight, mark, shade } from "map";

const sheet = new CSSStyleSheet();
sheet.replaceSync(":host { display: block; } div { display: contents; }");

function nearest(values, sought) {
  let low = 0;
  let high = values.length - 1;
  while (low < high) {
    const middle = (low + high) >> 1;
    if (values[middle] < sought) low = middle + 1;
    else high = middle;
  }
  return low > 0 && sought - values[low - 1] < values[low] - sought ? low - 1 : low;
}

// The server draws the whole page, and this adds what follows the pointer
// and the keys: where the cursor is, and the values there. It says them as
// custom properties of a box around the page, which what is inside
// inherits, so a screen that arrives meanwhile has nothing to put back.
// Rocket takes a host's children for the component's own and rewrites their
// data attributes, which here are views' marks, so this is a plain element.
customElements.define("tuna-activity", class extends HTMLElement {
  static observedAttributes = ["src", "axis", "lap", "at", "tint", "map"];
  #box = null;
  #source = null;
  #data = null;
  #pointed = null;
  #lap = null;
  #queued = false;
  #written = new Set();
  #told = {};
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
    const follow = (event) => this.#follow(event);
    this.addEventListener("pointermove", follow, { signal });
    this.addEventListener("pointerdown", follow, { signal });
    this.addEventListener("pointerleave", () => this.#point(null, null), { signal });
    this.addEventListener("map-pointer", (event) => this.#point(event.detail === null ? null : (this.#data?.placed[event.detail] ?? null), null), { signal });
    this.#later();
  }

  // Without this the browser disconnects and connects an element that a
  // morph moves.
  connectedMoveCallback() {}

  disconnectedCallback() {
    this.#events.abort();
    this.#tellMap(null, null, null);
    this.#told = {};
  }

  attributeChangedCallback() {
    this.#later();
  }

  // A screen changes the attributes one by one.
  #later() {
    if (this.#queued) return;
    this.#queued = true;
    queueMicrotask(() => {
      this.#queued = false;
      if (!this.isConnected) return;
      this.#load();
      this.#show();
    });
  }

  #load() {
    const source = this.getAttribute("src");
    if (source === this.#source) return;
    this.#source = source;
    this.#data = null;
    this.#pointed = null;
    if (source === null) return;
    fetch(source)
      .then((answer) => {
        if (!answer.ok) throw new Error(`${answer.status}`);
        return answer.json();
      })
      .then((data) => {
        if (source !== this.#source) return;
        // What the map counts is the samples that have a place.
        const placed = [];
        data.before = data.points?.map((point, i) => (point ? placed.push(i) - 1 : placed.length)) ?? null;
        data.placed = placed;
        this.#data = data;
        this.#show();
      })
      .catch((error) => {
        if (source === this.#source) this.#source = null;
        console.warn(error);
      });
  }

  #follow(event) {
    if (event.target.closest("tuna-map")) return;
    const lap = event.target.closest("[data-lap]");
    const plot = event.target.closest(".activities-graphs")?.querySelector(".activities-stack .activities-plot");
    let at = null;
    if (plot && this.#data) {
      const box = plot.getBoundingClientRect();
      const share = (event.clientX - box.left) / box.width;
      if (share >= 0 && share <= 1) at = nearest(this.#along(), share * 10000);
    }
    this.#point(at, lap ? Number(lap.dataset.lap) : null);
  }

  #along() {
    return (this.getAttribute("axis") === "distance" && this.#data.distance) || this.#data.time;
  }

  #point(at, lap) {
    if (at === this.#pointed && lap === this.#lap) return;
    this.#pointed = at;
    this.#lap = lap;
    this.#show();
  }

  #number(name) {
    const value = this.getAttribute(name);
    return value === null ? null : Number(value);
  }

  #show() {
    const data = this.#data;
    const at = data ? (this.#pointed ?? this.#number("at")) : null;
    const lap = this.#lap ?? this.#number("lap");
    const properties = {};
    if (lap !== null) properties.lap = lap;
    if (at !== null) {
      properties.resting = "none";
      properties.pointing = "inline";
      properties.cursor = this.#along()[at] / 10000;
      properties["place-text"] = JSON.stringify(data.place[at]);
      const here = data.laps.findIndex(([from, to]) => at >= from && at <= to);
      if (here >= 0) properties.here = here;
      for (const [name, { text, down }] of Object.entries(data.series)) {
        properties[`${name}-text`] = JSON.stringify(text[at]);
        // A value that is missing has its dot out of the graph, which cuts it.
        properties[`${name}-down`] = down[at] === null ? "-1000%" : `${down[at] / 10}%`;
      }
    }
    const names = new Set(Object.keys(properties));
    for (const name of this.#written) if (!names.has(name)) this.#box.style.removeProperty(`--activities-${name}`);
    for (const name of names) this.#box.style.setProperty(`--activities-${name}`, properties[name]);
    this.#written = names;
    this.#tellMap(at, lap, this.getAttribute("tint"));
  }

  #tellMap(at, lap, tint) {
    const id = this.getAttribute("map");
    const data = this.#data;
    if (!id || !data?.points) return;
    if (id !== this.#told.id) this.#told = { id };
    const told = this.#told;
    if (told.at !== at) {
      told.at = at;
      const last = at === null || data.placed.length === 0 ? null : data.points[at] ? at : (data.placed[data.before[at] - 1] ?? data.placed[0]);
      mark(id, last === null ? null : data.points[last], last === at);
    }
    if (told.lap !== lap) {
      told.lap = lap;
      const [from, to] = data.laps[lap] ?? [];
      if (from === undefined) highlight(id, null);
      else highlight(id, data.before[from], data.before[to]);
    }
    if (told.tint !== tint) {
      told.tint = tint;
      const down = data.series[tint]?.down;
      shade(id, down ? data.placed.map((i) => (down[i] === null ? null : 1 - down[i] / 1000)) : null);
    }
  }
});
