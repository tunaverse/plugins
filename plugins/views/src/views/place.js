(() => {
  function number(element, name) {
    const text = element?.getAttribute(name);
    const value = Number(text);
    return text != null && text !== "" && Number.isFinite(value) ? value : null;
  }

  // A whole item's wrapper has display: contents and no box of its own,
  // so its box is the union of its children's. An empty child's box has
  // no size but a place, which a range over the content would drop. An
  // element not rendered has no box, and null stands for it.
  function box(element) {
    if (getComputedStyle(element).display !== "contents") {
      return element.getClientRects().length === 0 ? null : element.getBoundingClientRect();
    }
    const boxes = Array.from(element.children, box).filter((b) => b !== null);
    if (boxes.length === 0) {
      const range = document.createRange();
      range.selectNodeContents(element);
      return range.getClientRects().length === 0 ? null : range.getBoundingClientRect();
    }
    const top = Math.min(...boxes.map((b) => b.top));
    const bottom = Math.max(...boxes.map((b) => b.bottom));
    const left = Math.min(...boxes.map((b) => b.left));
    const right = Math.max(...boxes.map((b) => b.right));
    return { top, bottom, left, right, height: bottom - top, width: right - left };
  }

  function viewItems(view) {
    return Array.from(view.querySelectorAll(".line, .node.whole"))
      .filter((item) => item.parentElement.closest(".node.whole, [data-view]") === view);
  }

  function contentTop(view) {
    return view.getBoundingClientRect().top + view.clientTop;
  }

  function contentLeft(view) {
    return view.getBoundingClientRect().left + view.clientLeft;
  }

  function extent(view, element) {
    const b = box(element);
    return b && { top: b.top - contentTop(view) + view.scrollTop, height: b.height,
                  left: b.left - contentLeft(view) + view.scrollLeft, width: b.width };
  }

  function findItem(view, at, line) {
    const all = viewItems(view);
    return (at === null ? undefined : all.find((item) => number(item, "data-at") === at))
      ?? (line === null ? undefined
        : all.find((item) => item.classList.contains("line") && !item.hasAttribute("data-at")
                             && number(item, "data-line") === line));
  }

  function own(view, element) {
    return element !== null && element.closest("[data-view]") === view;
  }

  function marked(view, at) {
    let found = null;
    for (const element of view.querySelectorAll("[data-at][data-to]")) {
      if (!own(view, element)) continue;
      const from = number(element, "data-at");
      const to = number(element, "data-to");
      if (from !== null && to !== null && from <= at && at < to) found = element;
    }
    return found;
  }

  function ownElement(view, selector) {
    return Array.from(view.querySelectorAll(selector)).find((element) => own(view, element)) ?? null;
  }

  // The computed style names a line height of normal only as a keyword;
  // the font's extent it stands for is 1lh in a registered length.
  function lineHeight(view) {
    const style = getComputedStyle(view);
    const height = parseFloat(style.lineHeight);
    return Number.isFinite(height) ? height : parseFloat(style.getPropertyValue("--views-line-height"));
  }

  // The page writes a view's scroll offsets only to carry out what Tuna
  // asked or to hold what is in view still; a scroll event at other
  // offsets is the hand's.
  const written = new WeakMap();

  function setScroll(view, top, left) {
    view.scrollTop = top;
    if (left !== undefined) view.scrollLeft = left;
    written.set(view, { top: view.scrollTop, left: view.scrollLeft });
  }

  function byHand(view) {
    const w = written.get(view);
    return !(w && Math.abs(view.scrollTop - w.top) < 0.5 && Math.abs(view.scrollLeft - w.left) < 0.5);
  }

  function forgetWrite(view) {
    written.delete(view);
  }

  function extentOf(view, selector, at) {
    for (const element of [ownElement(view, selector), at === null ? null : marked(view, at)]) {
      const e = element && extent(view, element);
      if (e) return e;
    }
    return null;
  }

  function sideways(view) {
    return view.classList.contains("nowrap");
  }

  function textLeft(view) {
    return contentLeft(view) + parseFloat(getComputedStyle(view).paddingInlineStart);
  }

  function textRight(view) {
    return contentLeft(view) + view.clientWidth - parseFloat(getComputedStyle(view).paddingInlineEnd);
  }

  function pieces(line) {
    return Array.from(line.children).filter((child) => child.classList.contains("segment") || child.hasAttribute("data-gap"));
  }

  function longLines(view) {
    return Array.from(view.querySelectorAll(".line[data-line]"))
      .filter((line) => own(view, line) && pieces(line).length > 0);
  }

  // A run of raw bytes or control characters draws each position as
  // data-glyphs characters.
  function xAt(element, n) {
    const range = document.createRange();
    let left = n;
    const visit = (node) => {
      if (node.nodeType === Node.TEXT_NODE) {
        const glyphs = number(node.parentElement?.closest("[data-glyphs]"), "data-glyphs") ?? 1;
        let i = 0;
        let k = 0;
        for (const c of node.data) {
          if (left <= 0 && k % glyphs === 0) {
            range.setStart(node, i);
            range.collapse(true);
            const r = range.getClientRects()[0] ?? range.getBoundingClientRect();
            return r.left;
          }
          i += c.length;
          k++;
          if (k % glyphs === 0) left--;
        }
        return null;
      }
      if (isGutter(node)) return null;
      for (const child of node.childNodes) {
        const x = visit(child);
        if (x !== null) return x;
      }
      return null;
    };
    const x = visit(element);
    if (x !== null) return { x, past: 0 };
    return { x: textBox(element).right, past: Math.max(0, left) };
  }

  // A line's gutter stands in the view's padding and, where lines do not
  // wrap, reaches to the widest text's end, so none of its text is the
  // line's.
  function isGutter(node) {
    return node.nodeType === Node.ELEMENT_NODE && node.classList.contains("view-gutter");
  }

  function gutterOf(line) {
    return line.querySelector(":scope > .view-gutter, :scope > .segment > .view-gutter");
  }

  function rangeBox(boxes, setUp) {
    const range = document.createRange();
    setUp(range);
    for (const r of range.getClientRects()) if (r.width > 0 || r.height > 0) boxes.push(r);
  }

  // A line's own box is as wide as the view; its text may end before or
  // run past it.
  function textBox(line) {
    const gutter = gutterOf(line);
    if (gutter === null) {
      const range = document.createRange();
      range.selectNodeContents(line);
      const b = range.getBoundingClientRect();
      return b.width > 0 || b.height > 0 ? b : line.getBoundingClientRect();
    }
    const boxes = [];
    rangeBox(boxes, (range) => { range.setStart(line, 0); range.setEndBefore(gutter); });
    rangeBox(boxes, (range) => { range.setStartAfter(gutter); range.setEnd(line, line.childNodes.length); });
    if (boxes.length === 0) return line.getBoundingClientRect();
    const left = Math.min(...boxes.map((b) => b.left));
    const top = Math.min(...boxes.map((b) => b.top));
    const right = Math.max(...boxes.map((b) => b.right));
    const bottom = Math.max(...boxes.map((b) => b.bottom));
    return new DOMRect(left, top, right - left, bottom - top);
  }

  function columnLine(view) {
    const item = number(view, "data-place-column-item");
    return item === null ? null : findItem(view, item, number(view, "data-place-column-line"));
  }

  function leftOf(view, column) {
    const line = columnLine(view);
    if (line === null) return column * charWidth(view);
    const all = pieces(line);
    let x;
    if (all.length === 0) {
      const found = xAt(line, column);
      x = found.x + found.past * charWidth(view);
    } else {
      const offsets = all.map((piece) => number(piece, "data-offset"));
      let i = offsets.findLastIndex((offset) => offset <= column);
      if (i < 0) i = 0;
      const piece = all[i];
      const into = column - offsets[i];
      if (piece.hasAttribute("data-gap")) {
        const b = piece.getBoundingClientRect();
        x = b.left + (into / Math.max(1, number(piece, "data-to") - number(piece, "data-at"))) * b.width;
      } else {
        const length = number(piece, "data-to") - number(piece, "data-at");
        const found = xAt(piece, Math.min(into, length));
        x = found.x + (into > length ? (into - length) * charWidth(view) : 0);
      }
    }
    return view.scrollLeft + x - textLeft(view);
  }

  // A position is an item and the fraction of its height above the top
  // edge, so each device shows the same part of the item, and the column
  // at the left edge, so each shows the same text sideways, or, where no
  // line named the column, the length scrolled.
  function toPosition(view) {
    const item = findItem(view, number(view, "data-place-item"), number(view, "data-place-line"));
    const e = item && extent(view, item);
    if (!e) return false;
    writeTop(view, e.top + (number(view, "data-place-fraction") ?? 0) * e.height);
    if (sideways(view)) {
      setScroll(view, view.scrollTop, number(view, "data-place-length") ?? leftOf(view, number(view, "data-place-column") ?? 0));
    }
    return true;
  }

  // Where no caret marks point, as on a node standing alone or where
  // cursors are not drawn, point is the box of the block holding it, as
  // much of it as is drawn.
  function pointExtent(view) {
    const caret = extentOf(view, ".cursor.primary, .cursor-on.primary", null);
    if (caret !== null) return caret;
    const n = number(view, "data-point-block");
    if (n === null) return null;
    const boxes = viewItems(view).filter((item) => number(item, "data-block") === n)
      .map((item) => extent(view, item)).filter((e) => e !== null);
    if (boxes.length === 0) return null;
    const top = Math.min(...boxes.map((e) => e.top));
    const left = Math.min(...boxes.map((e) => e.left));
    const bottom = Math.max(...boxes.map((e) => e.top + e.height));
    const right = Math.max(...boxes.map((e) => e.left + e.width));
    return { top, height: bottom - top, left, width: right - left };
  }

  // Emacs keeps the scroll margin under a quarter of the view, so a short
  // view still moves its cursor.
  function margin(view) {
    return Math.min((number(view, "data-scroll-margin") ?? 0) * lineHeight(view), view.clientHeight / 4);
  }

  // As Emacs's hscroll-margin, the margin counts columns, inside the
  // padding, which holds no text; at most a quarter of the width, as the
  // scroll margin is of the height, so a narrow view keeps room for point
  // between the two.
  function followSideways(view, b) {
    if (!sideways(view)) return;
    const style = getComputedStyle(view);
    const m = Math.min((number(view, "data-sideways-margin") ?? 0) * charWidth(view), contentSize(view).width / 4);
    const left = view.scrollLeft + parseFloat(style.paddingInlineStart) + m;
    const right = view.scrollLeft + view.clientWidth - parseFloat(style.paddingInlineEnd) - m;
    if (b.left < left) setScroll(view, view.scrollTop, view.scrollLeft - (left - b.left));
    else if (b.left + b.width > right) setScroll(view, view.scrollTop, view.scrollLeft + b.left + b.width - right);
  }

  // The edge point was brought to is the one the other devices keep it
  // at.
  function follow(view) {
    const b = pointExtent(view);
    if (b === null) return null;
    followSideways(view, b);
    const height = view.clientHeight;
    const m = margin(view);
    const top = view.scrollTop;
    const bottom = b.top + b.height;
    if (b.height > height - 2 * m) {
      if (bottom > top && b.top < top + height) return null;
    } else if (b.top >= top + m - 0.5 && bottom <= top + height - m + 0.5) {
      return null;
    }
    if (b.top < top + m) {
      if (top + m - b.top <= height) { setScroll(view, b.top - m); return "top"; }
    } else if (bottom - (top + height - m) <= height) {
      setScroll(view, bottom - height + m);
      return "bottom";
    }
    setScroll(view, b.top + b.height / 2 - height / 2);
    return "center";
  }

  // A device that does not lead the view moves only when point passes
  // the edge the leading device keeps it at, so it shows the part of the
  // leading device's view nearest that edge.
  function keepAt(view, edge) {
    const b = pointExtent(view);
    if (b === null) return;
    followSideways(view, b);
    const height = view.clientHeight;
    const m = margin(view);
    const top = view.scrollTop;
    const bottom = b.top + b.height;
    if (edge === "top" && b.top < top + m - 0.5) setScroll(view, b.top - m);
    else if (edge === "bottom" && bottom > top + height - m + 0.5) setScroll(view, bottom - height + m);
    else if (edge === "center" && (bottom <= top || b.top >= top + height)) setScroll(view, b.top + b.height / 2 - height / 2);
  }

  const canvas = document.createElement("canvas").getContext("2d");

  function charWidth(element) {
    canvas.font = getComputedStyle(element).font;
    return canvas.measureText("0".repeat(10)).width / 10 || 8;
  }

  // The view's padding holds no text, so its size for text is its
  // content box, where rows wrap.
  function contentSize(view) {
    const style = getComputedStyle(view);
    return {
      width: Math.max(0, view.clientWidth - parseFloat(style.paddingInlineStart) - parseFloat(style.paddingInlineEnd)),
      height: Math.max(0, view.clientHeight - parseFloat(style.paddingBlockStart) - parseFloat(style.paddingBlockEnd)),
    };
  }

  function writeFacts(view) {
    for (const [name, attribute] of [["--views-text-scale", "data-text-scale"], ["--views-gutter-size", "data-gutter-size"]]) {
      const value = view.getAttribute(attribute);
      if (value === null) view.style.removeProperty(name);
      else if (view.style.getPropertyValue(name) !== value) view.style.setProperty(name, value);
    }
  }

  function content(view) {
    return view.querySelector(":scope > .view-content");
  }

  function standIns(view) {
    return Array.from(view.querySelectorAll(":scope > .view-content > [data-spacer]"));
  }

  function standIn(view, side) {
    return view.querySelector(`:scope > .view-content > [data-spacer="${side}"]`);
  }

  // A stand-in's whole CSS pixels are its block size and the rest its
  // margin: a large CSS length loses its fraction, which shifted the
  // block held below it by up to 1.27 device px, and a margin under a
  // pixel keeps it.
  // The style serializes a length past a million pixels to six digits,
  // so the size written is kept here rather than read back.
  const standInSizes = new WeakMap();

  function setStandIn(element, size) {
    if (standInSizes.get(element) === size) return;
    standInSizes.set(element, size);
    const whole = Math.max(0, Math.floor(size));
    element.style.blockSize = `${whole}px`;
    element.style.marginBlockEnd = `${size - whole}px`;
  }

  function standInSize(element) {
    return standInSizes.get(element) ?? 0;
  }

  // Both engines keep a written offset only in whole CSS pixels, Chromium
  // rounding and WebKit truncating, so the page writes whole pixels and
  // the stand-in above takes the fraction left, which holds what is
  // drawn exactly where it was meant to be.
  function writeTop(view, top, left) {
    const whole = Math.max(0, Math.round(top));
    const above = standIn(view, "above");
    if (above !== null && whole > 0) setStandIn(above, standInSize(above) - (top - whole));
    setScroll(view, whole, left);
  }

  // The frames' tops above block 0 are no block's; they are measured once
  // as LEAD.
  const tables = new WeakMap();

  function basisOf(view) {
    const style = getComputedStyle(view);
    return `${style.font} ${style.lineHeight} ${contentSize(view).width} ${view.className} ${view.getAttribute("data-showing")}`;
  }

  function emptyTable(basis) {
    return { basis, advances: new Map(), sum: 0, pieces: new Map(), lead: null, total: null, version: null };
  }

  function record(table, n, advance) {
    const old = table.advances.get(n);
    if (old !== undefined) table.sum -= old;
    table.advances.set(n, advance);
    table.sum += advance;
  }

  function recordPiece(table, n, i, advance) {
    let line = table.pieces.get(n);
    if (line === undefined) table.pieces.set(n, line = new Map());
    line.set(i, advance);
  }

  function keepUnchanged(view, table) {
    const total = number(view, "data-blocks");
    const version = number(view, "data-version");
    const kept = view.getAttribute("data-unchanged");
    if (table.version !== null && version !== table.version) {
      const counts = kept === null ? null : kept.split(" ").map(Number);
      if (kept === "none" || table.total === null || (counts === null && total !== table.total)
          || (counts !== null && number(view, "data-unchanged-since") !== table.version)) {
        Object.assign(table, emptyTable(table.basis));
      } else if (counts !== null) {
        const [before, after] = counts;
        const from = table.total - after;
        const shift = total - table.total;
        const advances = Array.from(table.advances);
        const pieces = Array.from(table.pieces);
        const lead = before > 0 ? table.lead : null;
        Object.assign(table, emptyTable(table.basis));
        table.lead = lead;
        for (const [n, advance] of advances) {
          if (n < before) record(table, n, advance);
          else if (n >= from) record(table, n + shift, advance);
        }
        for (const [n, line] of pieces) {
          if (n < before) table.pieces.set(n, line);
          else if (n >= from) table.pieces.set(n + shift, line);
        }
      }
    }
    table.total = total;
    table.version = version;
  }

  function tableOf(view) {
    const basis = basisOf(view);
    let table = tables.get(view);
    if (table === undefined || table.basis !== basis) {
      table = emptyTable(basis);
      tables.set(view, table);
    }
    return table;
  }

  // A block never measured has no size; with none measured there is no
  // mean, and the view stays unseen until one is.
  function meanAdvance(table) {
    return table.advances.size > 0 ? table.sum / table.advances.size : null;
  }

  function meanPiece(table) {
    let sum = 0;
    let n = 0;
    for (const line of table.pieces.values()) {
      for (const advance of line.values()) {
        sum += advance;
        n++;
      }
    }
    return n > 0 ? sum / n : null;
  }

  // Where lines wrap Tuna counts each piece of a long line as a block in
  // the reach, so a view of long lines alone reaches by its pieces.
  function meanReach(table) {
    return meanAdvance(table) ?? meanPiece(table);
  }

  // A line's own advance is its pieces' together only where no stand-in
  // holds pieces of it, which it counts apart.
  function measureBlocks(view) {
    const table = tableOf(view);
    keepUnchanged(view, table);
    const items = viewItems(view);
    const boxes = items.map(box);
    const lines = view.querySelector(":scope > .view-content > .view-lines");
    if (lines === null) return table;
    const cut = new Set(standIns(view).map((spacer) => number(spacer, "data-piece-block")).filter((n) => n !== null));
    const end = lines.getBoundingClientRect().bottom;
    const advances = new Map();
    // A block its kind's CSS does not render, as a hidden section's fold
    // line is, takes no room, which it says of the blocks like it not
    // drawn; in a view not rendered nothing is measured.
    const rendered = view.getClientRects().length > 0;
    let first = true;
    for (let i = 0; i < items.length; i++) {
      const b = boxes[i];
      const n = number(items[i], "data-block");
      if (b === null && n !== null && rendered && !cut.has(n) && !advances.has(n)) advances.set(n, 0);
      if (b === null || n === null) continue;
      if (first && n === 0) table.lead = b.top - lines.getBoundingClientRect().top;
      first = false;
      let j = i + 1;
      while (j < items.length && boxes[j] === null) j++;
      const next = j < items.length ? boxes[j].top : end;
      const advance = Math.max(0, next - b.top);
      const piece = number(items[i], "data-segment");
      if (piece !== null) recordPiece(table, n, piece, advance);
      if (!cut.has(n)) advances.set(n, (advances.get(n) ?? 0) + advance);
    }
    for (const [n, advance] of advances) record(table, n, advance);
    return table;
  }

  function estimate(view, table, element) {
    const first = number(element, "data-block") ?? 0;
    const end = number(element, "data-end-block") ?? first;
    const count = number(element, "data-blocks") ?? 0;
    let advance = first === 0 && table.lead !== null ? table.lead : 0;
    let measured = 0;
    for (const [n, a] of table.advances) {
      if (n >= first && n < end) {
        advance += a;
        measured++;
      }
    }
    return advance + Math.max(0, count - measured) * (meanAdvance(table) ?? 0) + piecesEstimate(view, table, element);
  }

  function piecesEstimate(view, table, element) {
    const count = number(element, "data-pieces") ?? 0;
    if (count === 0) return 0;
    const from = number(element, "data-piece") ?? 0;
    const line = table.pieces.get(number(element, "data-piece-block")) ?? new Map();
    let advance = 0;
    let measured = 0;
    for (const [i, a] of line) {
      if (i >= from && i < from + count) {
        advance += a;
        measured++;
      }
    }
    return advance + (count - measured) * (meanPiece(table) ?? meanAdvance(table) ?? 0);
  }

  // 2^24 px is the largest whole number single precision holds exactly:
  // past it Chromium shifted a held block a CSS pixel at each correction,
  // and layout stops at 2^25. The stand-ins shrink by one factor, so the
  // drawn blocks keep their sizes.
  const mostContentPx = 2 ** 24;

  // Under a hand the stand-in above keeps its size, which the hold then
  // changes by what would move the drawn blocks.
  function sizeSpacers(view, keepAbove) {
    const table = measureBlocks(view);
    const spacers = standIns(view);
    if (spacers.length > 0) {
      const lines = view.querySelector(":scope > .view-content > .view-lines");
      const drawn = lines === null ? 0 : lines.getBoundingClientRect().height;
      const sizes = spacers.map((spacer) => estimate(view, table, spacer));
      const sum = sizes.reduce((a, b) => a + b, 0);
      const scale = sum + drawn > mostContentPx && sum > 0 ? Math.max(0, mostContentPx - drawn) / sum : 1;
      spacers.forEach((spacer, i) => {
        if (!(keepAbove && spacer.getAttribute("data-spacer") === "above")) setStandIn(spacer, sizes[i] * scale);
      });
    }
    sizeGaps(view);
    return table;
  }

  function sizeGaps(view) {
    if (!sideways(view)) return;
    const all = longLines(view);
    let width = 0;
    let n = 0;
    for (const line of all) {
      for (const piece of pieces(line)) {
        if (piece.hasAttribute("data-gap")) continue;
        width += piece.getBoundingClientRect().width;
        n++;
      }
    }
    if (n === 0) return;
    for (const line of all) {
      const gaps = pieces(line).filter((piece) => piece.hasAttribute("data-gap"));
      const sizes = gaps.map((gap) => (number(gap, "data-pieces") ?? 0) * (width / n));
      const sum = sizes.reduce((a, b) => a + b, 0);
      const drawn = line.getBoundingClientRect().width - gaps.reduce((a, gap) => a + gap.getBoundingClientRect().width, 0);
      const scale = sum + drawn > mostContentPx && sum > 0 ? Math.max(0, mostContentPx - drawn) / sum : 1;
      gaps.forEach((gap, i) => setGap(gap, sizes[i] * scale));
    }
  }

  function setGap(gap, n) {
    const size = `${n}px`;
    if (gap.style.getPropertyValue("--views-gap") !== size) gap.style.setProperty("--views-gap", size);
  }

  // A view is covered once what is drawn reaches both its edges, or the
  // buffer's own ends there. Until then it is unseen: a guess that fell
  // short costs a round trip of an empty view, never a view shown cut.
  function uncovered(view) {
    const lines = view.querySelector(":scope > .view-content > .view-lines");
    if (lines === null || view.clientHeight === 0) return { above: false, below: false };
    const b = lines.getBoundingClientRect();
    const top = contentTop(view);
    return {
      above: !view.hasAttribute("data-run-at-start") && b.top > top + 0.5,
      below: !view.hasAttribute("data-run-at-end") && b.bottom < top + view.clientHeight - 0.5,
    };
  }

  function covered(view) {
    const { above, below } = uncovered(view);
    return !above && !below;
  }

  // The morph keeps the content's style, and under opacity 0 both
  // engines measure and keep a written offset as when shown; a kind's
  // own visibility: visible would show through visibility: hidden.
  function setUnseen(view, unseen) {
    const c = content(view);
    if (c === null) return;
    if (unseen) {
      if (c.style.getPropertyValue("opacity") !== "0") c.style.setProperty("opacity", "0");
    } else {
      c.style.removeProperty("opacity");
    }
  }

  function placeView(view, fresh) {
    const kind = view.getAttribute("data-place-kind");
    if (kind === "position") {
      toPosition(view);
      return "top";
    }
    if (kind === "follow") {
      const edge = view.getAttribute("data-place-edge") ?? "top";
      if (fresh) toPosition(view);
      if (!view.hasAttribute("data-lead")) {
        keepAt(view, edge);
        return edge;
      }
      return follow(view) ?? edge;
    }
    if (kind === "top" || kind === "center" || kind === "bottom") {
      const b = extentOf(view, ".view-place", number(view, "data-place-at"));
      if (b !== null) {
        // Rows asked for are counted from the other edge once the rows
        // between it and the box are in view.
        const counted = view.hasAttribute("data-place-rows");
        const atTop = kind === "top" ? !counted : kind === "bottom" && counted;
        writeTop(view, kind === "center" ? b.top + b.height / 2 - view.clientHeight / 2
          : atTop ? b.top
          : b.top + b.height - view.clientHeight, view.scrollLeft);
      }
      return kind;
    }
    return "top";
  }

  const firstEdges = new WeakMap();

  function firstEdge(view, placement) {
    const first = firstEdges.get(view);
    return first !== undefined && first.placement === placement ? first.edge : null;
  }

  // A classic script cannot import a module, so the views module takes
  // what it shares with the first screen from this global.
  window.tunaViews = { number, box, viewItems, contentTop, contentLeft, extent, own, lineHeight, setScroll, byHand, forgetWrite,
                       sideways, textLeft, textRight, pieces, longLines, textBox, pointExtent, extentOf, margin, follow, keepAt,
                       charWidth, contentSize, setGap, sizeSpacers, placeView, firstEdge, content, standIn, setStandIn,
                       standInSize, writeTop, tableOf, meanReach, writeFacts, uncovered, covered, setUnseen };

  // The first screen comes inside the page and is placed by this classic
  // script before the browser paints it; a module runs too late for that.
  document.addEventListener("tuna-first-screen", () => {
    for (const view of document.querySelectorAll(".view[data-placement]")) {
      writeFacts(view);
      sizeSpacers(view);
      firstEdges.set(view, { edge: placeView(view, true), placement: number(view, "data-placement") });
      setUnseen(view, !covered(view));
    }
  });
})();
