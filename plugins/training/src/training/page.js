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

// The server draws the whole page, and this adds what follows the pointer:
// where the cursor of the chart is, and the values there. It says them as
// custom properties of a box around the page, which what is inside inherits,
// so a screen that arrives meanwhile has nothing to put back.
customElements.define("tuna-training", class extends HTMLElement {
  static observedAttributes = ["src", "at"];
  #box = null;
  #source = null;
  #data = null;
  #pointed = null;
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
    const follow = (event) => this.#follow(event);
    this.addEventListener("pointermove", follow, { signal });
    this.addEventListener("pointerdown", follow, { signal });
    this.addEventListener("pointerleave", () => this.#point(null), { signal });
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
        this.#data = data;
        this.#show();
      })
      .catch((error) => {
        if (source === this.#source) this.#source = null;
        console.warn(error);
      });
  }

  #follow(event) {
    const plot = event.target.closest(".training-graphs")?.querySelector(".training-plot");
    if (!plot || !this.#data) return this.#point(null);
    const box = plot.getBoundingClientRect();
    const share = (event.clientX - box.left) / box.width;
    this.#point(share >= 0 && share <= 1 ? nearest(this.#data.at, share * 1000) : null);
  }

  #point(index) {
    if (index === this.#pointed) return;
    this.#pointed = index;
    this.#show();
  }

  #show() {
    const data = this.#data;
    const given = this.getAttribute("at");
    const index = data ? (this.#pointed ?? (given === null ? null : Number(given))) : null;
    const properties = {};
    if (index !== null && index < data.at.length) {
      properties.resting = "none";
      properties.pointing = "inline";
      properties.cursor = data.at[index] / 1000;
      for (const name of ["date", "fit", "fat", "frm", "load"]) properties[`text-${name}`] = JSON.stringify(data[name][index]);
    }
    const names = new Set(Object.keys(properties));
    for (const name of this.#written) if (!names.has(name)) this.#box.style.removeProperty(`--training-${name}`);
    for (const name of names) this.#box.style.setProperty(`--training-${name}`, properties[name]);
    this.#written = names;
  }
});
