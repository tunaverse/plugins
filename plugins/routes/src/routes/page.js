import { mark } from "map";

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
// where the cursor of the profile is, what the tip says there and the dot on
// the map. It says them as custom properties of a box around the page, which
// what is inside inherits, so a screen that arrives meanwhile has nothing to
// put back.
customElements.define("tuna-routes", class extends HTMLElement {
  static observedAttributes = ["src", "map"];
  #box = null;
  #source = null;
  #data = null;
  #pointed = null;
  #queued = false;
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
    this.addEventListener("map-pointer", (event) => {
      const place = event.detail === null ? null : (this.#data?.places[event.detail] ?? null);
      this.#point(place);
    }, { signal });
    this.#later();
  }

  // Without this the browser disconnects and connects an element that a
  // morph moves.
  connectedMoveCallback() {}

  disconnectedCallback() {
    this.#events.abort();
    this.#tellMap(null);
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
    const plot = event.target.closest(".routes-plot");
    let at = null;
    if (plot && this.#data) {
      const box = plot.getBoundingClientRect();
      const share = (event.clientX - box.left) / box.width;
      // Past a stretch with no way there is no sample to show.
      if (share >= 0 && share <= 1) {
        const found = nearest(this.#data.x, share);
        if (Math.abs(this.#data.x[found] - share) < 0.02) at = found;
      }
    }
    this.#point(at);
  }

  #point(at) {
    if (at === this.#pointed) return;
    this.#pointed = at;
    this.#show();
  }

  #show() {
    const data = this.#data;
    const at = data && this.#pointed !== null && this.#pointed < data.x.length ? this.#pointed : null;
    const style = this.#box.style;
    if (at === null) {
      for (const name of ["pointing", "cursor", "where", "rest"]) style.removeProperty(`--routes-${name}`);
    } else {
      style.setProperty("--routes-pointing", "block");
      style.setProperty("--routes-cursor", data.x[at]);
      style.setProperty("--routes-where", JSON.stringify(data.where[at]));
      style.setProperty("--routes-rest", JSON.stringify(data.rest[at]));
    }
    this.#tellMap(at);
  }

  #tellMap(at) {
    const id = this.getAttribute("map");
    if (!id) return;
    mark(id, at === null ? null : this.#data.at[at], true);
  }
});
