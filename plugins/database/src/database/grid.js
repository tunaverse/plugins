import { report } from "tuna";

// A screen that arrives during a drag would take back a width set on its
// elements, so the width shown until Tuna's screen carries it is a rule of
// the page's own sheet.
const sheet = new CSSStyleSheet();
document.adoptedStyleSheets = [...document.adoptedStyleSheets, sheet];
const narrowest = 4, widest = 120;
let drag = null;

const widthsOf = (el) => [...el.style.getPropertyValue("--database-columns").matchAll(/calc\((\d+)/g)].map((m) => Number(m[1]));
const headOf = (id) => document.querySelector(`.header-line-content .database-head[data-database-grid="${id}"]`);

window.addEventListener("pointerdown", (e) => {
  const handle = e.target instanceof Element ? e.target.closest(".database-head-handle") : null;
  if (handle === null || e.button !== 0) return;
  const id = handle.closest(".database-head").dataset.databaseGrid;
  const column = Number(handle.dataset.column);
  const widths = widthsOf(headOf(id));
  const unit = handle.parentElement.getBoundingClientRect().width / widths[column];
  drag = { id, column, widths, unit, x: e.clientX, from: widths[column], width: widths[column] };
  handle.setPointerCapture(e.pointerId);
}, { capture: true });

window.addEventListener("pointermove", (e) => {
  if (drag === null) return;
  drag.width = Math.max(narrowest, Math.min(widest, Math.round(drag.from + (e.clientX - drag.x) / drag.unit)));
  const widths = drag.widths.with(drag.column, drag.width);
  const columns = widths.map((w) => `calc(${w}*var(--database-ch))`).join(" ");
  const size = widths.reduce((a, b) => a + b, 0);
  sheet.replaceSync(`[data-database-grid="${drag.id}"] { --database-columns: ${columns} !important; --database-size: ${size} !important; }`);
});

const forget = () => sheet.replaceSync("");

window.addEventListener("pointerup", () => {
  if (drag === null) return;
  const { id, column, width, from } = drag;
  drag = null;
  if (width === from) return forget();
  report({ type: "database-width", view: Number(id), column, width });
  const done = new MutationObserver(() => {
    const head = headOf(id);
    if (head !== null && widthsOf(head)[column] !== width) return;
    done.disconnect();
    forget();
  });
  done.observe(document.body, { subtree: true, attributes: true, attributeFilter: ["style"] });
});

window.addEventListener("pointercancel", () => {
  drag = null;
  forget();
});
