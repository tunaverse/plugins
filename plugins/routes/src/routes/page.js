import { mark, reorder } from "map";
import { event as send } from "tuna";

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

// How far a press on a row moves before it is a drag; a finger wobbles.
const dragAfter = { mouse: 3, finger: 6 };
// How near the edge of what scrolls a dragged row scrolls it, and by how much
// a frame.
const edge = 32;
const edgeStep = 8;

const scrollerOf = (element) => {
  for (let e = element.parentElement; e; e = e.parentElement) {
    if (e.scrollHeight > e.clientHeight && /auto|scroll/.test(getComputedStyle(e).overflowY)) return e;
  }
  return element.parentElement;
};

const click = (target, { clientX, clientY, screenX, screenY }) => {
  const pressed = { bubbles: true, cancelable: true, composed: true, view: window, detail: 1, button: 0, clientX, clientY, screenX, screenY };
  target.dispatchEvent(new MouseEvent("mousedown", { ...pressed, buttons: 1 }));
  target.dispatchEvent(new MouseEvent("mouseup", { ...pressed, buttons: 0 }));
};

// The server draws the whole page, and this adds what follows the pointer:
// where the cursor of the profile is, what the tip says there and the dot on
// the map. It says them as custom properties of a box around the page, which
// what is inside inherits, so a screen that arrives meanwhile has nothing to
// put back.
customElements.define("tuna-routes", class extends HTMLElement {
  static observedAttributes = ["src", "map", "found"];
  #box = null;
  #source = null;
  #data = null;
  #pointed = null;
  #queued = false;
  #events = null;
  #press = null;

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
    this.addEventListener("pointerdown", (event) => this.#hold(event), { capture: true, signal });
    // A row in hand is named by its place in a list that is no longer that.
    this.addEventListener("map-points", () => this.#drop(false), { signal });
    // views would take a mouse's press on a row for its own, and the drag with it.
    this.addEventListener("mousedown", (event) => {
      const press = this.#press;
      if (!press || press.finger || !event.isTrusted) return;
      event.stopPropagation();
      event.preventDefault();
    }, { capture: true, signal });
    // A finger on the grip holds the view's scroller no more than one on the
    // map does, which a screen arriving after the drop would show shifted.
    this.addEventListener("touchstart", (event) => {
      if (this.#press?.finger) event.stopPropagation();
    }, { capture: true, passive: true, signal });
    this.#later();
  }

  // Without this the browser disconnects and connects an element that a
  // morph moves.
  connectedMoveCallback() {}

  disconnectedCallback() {
    this.#drop(false);
    this.#events.abort();
    this.#tellMap(null);
  }

  attributeChangedCallback(name, _old, value) {
    // Once the screen that holds what was found has been morphed in.
    if (name === "found") {
      if (value !== null) queueMicrotask(() => this.#raiseSearch());
      return;
    }
    this.#later();
  }

  // On a narrow view, where the map stays over the top of what scrolls, what
  // is found would open below the screen.
  #raiseSearch() {
    const plan = this.querySelector(".routes-plan");
    const map = this.querySelector(".routes-map");
    const search = this.querySelector(".routes-find");
    if (!plan || !map || !search || getComputedStyle(map).position !== "sticky") return;
    plan.scrollTop += search.getBoundingClientRect().top - map.getBoundingClientRect().bottom;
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

  // The page draws a row's drag itself, by moving rows it never reorders, and
  // tells Tuna of its end alone.
  #hold(event) {
    if (this.#press) return this.#drop(false);
    if (event.button !== 0 || !event.isPrimary || !(event.target instanceof Element)) return;
    const row = event.target.closest(".routes-points ol[data-draggable] > li");
    if (!row || row.dataset.fixed || event.target.closest("button")) return;
    const finger = event.pointerType === "touch";
    // A finger on the rest of a row scrolls the page.
    if (finger && !event.target.closest(".routes-grip")) return;
    if (finger) event.stopPropagation();
    const done = new AbortController();
    this.#press = { id: event.pointerId, x: event.clientX, y: event.clientY, target: event.target, row, finger, done, drag: null };
    const options = { capture: true, signal: done.signal };
    window.addEventListener("pointermove", (e) => this.#drag(e), options);
    window.addEventListener("pointerup", (e) => this.#release(e), options);
    window.addEventListener("pointercancel", () => this.#drop(false), options);
    window.addEventListener("keydown", (e) => this.#abandon(e), options);
  }

  // A drag's Escape or C-g is not Tuna's.
  #abandon(event) {
    const quits = event.key === "Escape" || (event.key === "g" && event.ctrlKey && !event.altKey && !event.metaKey);
    if (!quits || !this.#press?.drag) return;
    event.preventDefault();
    event.stopImmediatePropagation();
    this.#drop(false);
  }

  #lift() {
    const { row } = this.#press;
    const list = row.parentElement;
    const rows = [...list.children];
    const scroller = scrollerOf(list);
    const drag = {
      list, rows, scroller,
      from: rows.indexOf(row),
      to: rows.indexOf(row),
      // A loop's return stays last.
      last: rows.findLastIndex((r) => !r.dataset.fixed),
      tops: rows.map((r) => r.getBoundingClientRect().top),
      height: row.getBoundingClientRect().height,
      scrolled: scroller.scrollTop,
      y: this.#press.y,
      frame: 0,
    };
    this.#press.drag = drag;
    if (document.querySelector(".transient-menu")) send({ type: "routes-lift" });
  }

  #move() {
    const { row, drag } = this.#press;
    const { rows, tops, from, last, height, scroller } = drag;
    const moved = drag.y - this.#press.y + scroller.scrollTop - drag.scrolled;
    const dy = Math.max(tops[0] - tops[from] - height / 4, Math.min(tops[last] - tops[from] + height / 4, moved));
    const to = Math.max(0, Math.min(last, from + Math.round(dy / height)));
    // A screen that arrives meanwhile takes off what the page set.
    row.setAttribute("data-lifted", "");
    drag.list.setAttribute("data-reordering", "");
    row.style.translate = `0 ${dy}px`;
    rows.forEach((other, i) => {
      const shift = i > from && i <= to ? -height : i < from && i >= to ? height : 0;
      if (other !== row) other.style.translate = shift ? `0 ${shift}px` : "";
      other.toggleAttribute("data-moved", other === row ? to !== from : shift !== 0);
    });
    if (to === drag.to) return;
    drag.to = to;
    const order = rows.map((_, i) => i);
    order.splice(to, 0, ...order.splice(from, 1));
    reorder(this.getAttribute("map"), to === from ? null : order, from);
  }

  #edgeScroll() {
    const drag = this.#press?.drag;
    if (!drag) return;
    drag.frame = 0;
    const box = drag.scroller.getBoundingClientRect();
    // On a narrow view the map stays over the top of what scrolls.
    const map = this.querySelector(".routes-map").getBoundingClientRect();
    const top = map.left < box.right && map.right > box.left && map.top <= box.top + 1 ? map.bottom : box.top;
    const by = drag.y < top + edge ? -edgeStep : drag.y > box.bottom - edge ? edgeStep : 0;
    // No further than the list goes, or the row in hand would leave the view.
    const list = drag.list.getBoundingClientRect();
    const step = by < 0 ? Math.max(by, Math.min(0, list.top - top)) : Math.min(by, Math.max(0, list.bottom - box.bottom));
    const before = drag.scroller.scrollTop;
    drag.scroller.scrollTop += step;
    if (drag.scroller.scrollTop === before) return;
    this.#move();
    drag.frame = requestAnimationFrame(() => this.#edgeScroll());
  }

  #drag(event) {
    const press = this.#press;
    if (!press || event.pointerId !== press.id) return;
    // A release outside the window sends no pointerup.
    if (!press.finger && event.buttons === 0) return this.#drop(false);
    if (!press.drag) {
      if (Math.hypot(event.clientX - press.x, event.clientY - press.y) <= dragAfter[press.finger ? "finger" : "mouse"]) return;
      this.#lift();
    }
    press.drag.y = event.clientY;
    this.#move();
    if (!press.drag.frame) this.#edgeScroll();
  }

  #release(event) {
    const press = this.#press;
    if (!press || event.pointerId !== press.id) return;
    // A row let go off the panel, as over the map, goes back.
    if (press.drag) {
      const at = document.elementFromPoint(event.clientX, event.clientY);
      return this.#drop(this.querySelector(".routes-side").contains(at));
    }
    this.#drop(false);
    // A finger's tap comes as a mouse's press by itself.
    if (!press.finger) click(press.target, event);
  }

  // The rows stay where they were dropped until Tuna draws them in that order.
  #drop(there) {
    const press = this.#press;
    if (!press) return;
    this.#press = null;
    press.done.abort();
    const drag = press.drag;
    if (!drag) return;
    cancelAnimationFrame(drag.frame);
    if (there && drag.to !== drag.from) {
      press.row.style.translate = `0 ${drag.tops[drag.to] - drag.tops[drag.from]}px`;
      send({ type: "routes-reorder", from: drag.from, to: drag.to });
      return;
    }
    if (!there) drag.scroller.scrollTop = drag.scrolled;
    drag.list.removeAttribute("data-reordering");
    for (const row of drag.rows) {
      row.style.translate = "";
      row.removeAttribute("data-moved");
      row.removeAttribute("data-lifted");
    }
    reorder(this.getAttribute("map"), null);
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
