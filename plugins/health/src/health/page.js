import { Cursor, nearest } from "ui-cursor";

customElements.define("tuna-health", class extends Cursor {
  prefix = "health";
  #plot = null;

  follow(target, x) {
    this.#plot = target.closest(".health-strips, .health-main .health-plot");
    const plot = this.#plot?.matches(".health-plot") ? this.#plot : this.#plot?.querySelector(".health-plot");
    let at = null;
    if (plot && this.data) {
      const box = plot.getBoundingClientRect();
      const share = (x - box.left) / box.width;
      if (share >= 0 && share <= 1) at = nearest(this.data.at, share * 10000);
    }
    this.point(at);
  }

  properties(at) {
    if (at === null) return {};
    const data = this.data;
    const place = data.at[at] / 10000;
    const properties = { pointing: "inline", resting: "none", cursor: place };
    if (data.rows) {
      properties.when = JSON.stringify(data.when[at]);
      data.rows.forEach((row, k) => {
        properties[`v${k}`] = JSON.stringify(row.v[at]);
        properties[`u${k}`] = JSON.stringify(row.u[at]);
      });
    } else {
      properties.value = JSON.stringify(data.v[at]);
      properties.detail = JSON.stringify(data.d[at]);
      // The words stay inside the graph, on the side with more room.
      properties.left = place > 0.6 ? "auto" : `${place * 100}%`;
      properties.right = place > 0.6 ? `${(1 - place) * 100}%` : "auto";
    }
    return properties;
  }
});
