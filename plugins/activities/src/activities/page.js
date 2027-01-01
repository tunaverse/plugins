import { highlight, mark, shade } from "map";
import { Cursor, nearest } from "ui-cursor";

// The server draws the whole page, and this adds what follows the pointer
// and the keys: where the cursor is, and the values there.
customElements.define("tuna-activity", class extends Cursor {
  static observedAttributes = [...Cursor.observedAttributes, "axis", "lap", "tint", "map"];
  prefix = "activities";
  #lap = null;
  #told = {};

  listen(signal) {
    this.addEventListener("map-pointer", (event) => {
      this.#pointOn(event.detail === null ? null : (this.data?.placed[event.detail] ?? null), null);
    }, { signal });
  }

  disconnectedCallback() {
    super.disconnectedCallback();
    this.#tellMap(null, null, null);
    this.#told = {};
  }

  loaded(data) {
    // What the map counts is the samples that have a place.
    const placed = [];
    data.before = data.points?.map((point, i) => (point ? placed.push(i) - 1 : placed.length)) ?? null;
    data.placed = placed;
    return data;
  }

  follow(target, x) {
    if (target.closest("tuna-map")) return;
    const lap = target.closest("[data-lap]");
    const plot = target.closest(".activities-graphs")?.querySelector(".activities-stack .activities-plot");
    let at = null;
    if (plot && this.data) {
      const box = plot.getBoundingClientRect();
      const share = (x - box.left) / box.width;
      if (share >= 0 && share <= 1) at = nearest(this.#along(), share * 10000);
    }
    this.#pointOn(at, lap ? Number(lap.dataset.lap) : null);
  }

  left() {
    this.#pointOn(null, null);
  }

  #pointOn(at, lap) {
    const changed = lap !== this.#lap;
    this.#lap = lap;
    this.point(at, changed);
  }

  #along() {
    return (this.getAttribute("axis") === "distance" && this.data.distance) || this.data.time;
  }

  #chosenLap() {
    return this.#lap ?? this.number("lap");
  }

  properties(at) {
    const data = this.data;
    const lap = this.#chosenLap();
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
    return properties;
  }

  shown(at) {
    this.#tellMap(at, this.#chosenLap(), this.getAttribute("tint"));
  }

  #tellMap(at, lap, tint) {
    const id = this.getAttribute("map");
    const data = this.data;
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
