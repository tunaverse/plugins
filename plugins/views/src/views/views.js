import { send, define } from "tuna";

const { number, box, viewItems, contentTop, contentLeft, extent, own, lineHeight, setScroll, byHand, forgetWrite, sideways,
        textLeft, textRight, pieces, longLines, textBox, pointExtent, margin, follow, keepAt, charWidth, contentSize,
        setGap, sizeSpacers, placeView, firstEdge, extentOf, content, standIn, setStandIn, standInSize, writeTop,
        tableOf, meanReach, writeFacts, uncovered, covered, setUnseen } = window.tunaViews;

// Kept by element, so a view element the morph makes anew is placed
// again.
const states = new WeakMap();
let reports = 0;

function newState() {
  return {
    placed: null, hand: false, moving: false, scrolling: false, pin: null, into: 0, unseen: false,
    held: null, wasAtEnd: false, edge: "top", edgeReported: null, pointShown: false,
    sent: null, owed: false, last: null, ask: null, named: null, showing: null,
    reportedCells: null, reportedLeft: 0, reportedTop: 0, currentCells: null, lines: null, widest: 0, widestBasis: null,
  };
}

function drawnScreens(view) {
  return number(view, "data-drawn-screens") ?? 2;
}

function atEnd(view) {
  return view.hasAttribute("data-run-at-end") && view.scrollTop + view.clientHeight >= view.scrollHeight - 1;
}

function toEnd(view) {
  setScroll(view, view.scrollHeight - view.clientHeight);
}

function mark(element) {
  const at = number(element, "data-at");
  return at !== null ? { at } : { line: number(element, "data-line") };
}

// A stand-in or a gap stands for blocks never drawn, so a place in it
// is the block, or the piece of a long line, its share names. A
// stand-in's pieces of a long line the run cuts lie between its blocks
// and the run.
function standInUnits(spacer) {
  const first = number(spacer, "data-block") ?? 0;
  const blocks = Math.max(0, (number(spacer, "data-end-block") ?? first) - first);
  const pieces = number(spacer, "data-pieces") ?? 0;
  return { first, blocks, pieces, piecesFirst: spacer.getAttribute("data-spacer") === "below" };
}

function standInUnit(spacer, share) {
  const u = standInUnits(spacer);
  const total = Math.max(1, u.blocks + u.pieces);
  const k = Math.min(1, Math.max(0, share)) * total;
  return { u, total, k: Math.min(total - 1, Math.floor(k)), into: Math.min(1, k - Math.floor(k)) };
}

function standInMark(spacer, share) {
  const { u, k } = standInUnit(spacer, share);
  const piece = u.piecesFirst ? k : k - u.blocks;
  if (piece >= 0 && piece < u.pieces) {
    return { at: number(spacer, "data-line-at"), piece: (number(spacer, "data-piece") ?? 0) + piece };
  }
  const block = u.piecesFirst ? k - u.pieces : k;
  return { block: u.first + Math.max(0, Math.min(block, u.blocks - 1)) };
}

function standInInto(spacer, share) {
  return standInUnit(spacer, share).into;
}

function gapMark(gap, share) {
  const pieces = number(gap, "data-pieces") ?? 1;
  return { at: number(gap, "data-at"), piece: Math.min(pieces - 1, Math.floor(Math.min(1, Math.max(0, share)) * pieces)) };
}

function spacerAt(view, y) {
  for (const spacer of view.querySelectorAll(":scope > .view-content > [data-spacer]")) {
    const b = spacer.getBoundingClientRect();
    if (b.height > 0 && b.top <= y && y < b.bottom) return spacer;
  }
  return null;
}

function spacerMarkAtY(spacer, y) {
  const b = spacer.getBoundingClientRect();
  return standInMark(spacer, (y - b.top) / Math.max(1, b.height));
}

function intoAtY(spacer, y) {
  const b = spacer.getBoundingClientRect();
  return standInInto(spacer, (y - b.top) / Math.max(1, b.height));
}

function firstNotBefore(all, before) {
  let low = 0;
  let high = all.length;
  while (low < high) {
    const middle = (low + high) >> 1;
    if (before(all[middle])) low = middle + 1; else high = middle;
  }
  return low;
}

function topItem(view) {
  const top = contentTop(view);
  for (const item of viewItems(view)) {
    const b = box(item);
    if (b !== null && b.bottom > top) return { item, box: b };
  }
  return null;
}

// The drawn item at the top edge; where the top edge lies in a stand-in
// nothing drawn is held, since a stand-in is an estimate, and a block
// drawn there goes where its share puts it.
function heldItem(view) {
  const found = topItem(view);
  if (found === null || spacerAt(view, contentTop(view)) !== null) return null;
  return found;
}

// What the estimates are made in: a resize, a font that loads or another
// buffer makes them anew.
function basis(view) {
  return `${lineHeight(view)} ${contentSize(view).width} ${charWidth(view)} ${view.getAttribute("data-showing")}`;
}

// Sideways the offset holds the drawn segment at the left edge, as it
// holds the item at the top. A font that loads or a resize changes the
// segment's width, so then the fraction of it before the edge is held.
function measureSide(view) {
  if (!sideways(view)) return null;
  const top = contentTop(view);
  const bottom = top + view.clientHeight;
  const edge = textLeft(view);
  for (const segment of view.querySelectorAll(".segment")) {
    if (!segment.id || !own(view, segment)) continue;
    const b = segment.getBoundingClientRect();
    if (b.bottom > top && b.top < bottom && b.left <= edge && b.right > edge) {
      return { id: segment.id, from: b.left - edge, fraction: (edge - b.left) / Math.max(1, b.width) };
    }
  }
  return null;
}

function holdSide(view, side, same, owned, scrolled) {
  if (side === null) return;
  const segment = document.getElementById(side.id);
  if (segment === null || !own(view, segment)) return;
  const b = segment.getBoundingClientRect();
  const edge = textLeft(view);
  const shift = (same ? b.left - (edge + side.from) : b.left + side.fraction * b.width - edge) + (owned ? scrolled : 0);
  if (Math.abs(shift) <= 0.5) return;
  if (!owned) {
    setScroll(view, view.scrollTop, Math.round(view.scrollLeft + shift));
    return;
  }
  let gap = segment.previousElementSibling;
  while (gap !== null && !gap.hasAttribute("data-gap")) gap = gap.previousElementSibling;
  if (gap !== null) setGap(gap, Math.max(0, gap.getBoundingClientRect().width - shift));
}

// Datastar's morph reuses an element without an id for whatever new
// content stands where it stood, and the browser's own scroll anchoring
// holds such elements still: it moved the view by the rows a cursor's
// move shifted the text node it held. The page holds an item still by
// its id instead, as CodeMirror holds a line block.
function capture(view, st) {
  // The browser sends a scroll event when it next paints, so a screen
  // can find the hand's scroll before its event does.
  const h = st.held;
  if (h !== null && (Math.abs(view.scrollTop - h.top) > 0.5 || Math.abs(view.scrollLeft - h.left) > 0.5)
      && byHand(view)) {
    handScrolled(view, st);
    st.scrolling = true;
  }
  const found = heldItem(view);
  st.held = {
    top: view.scrollTop,
    left: view.scrollLeft,
    item: found && found.item.id ? { id: found.item.id, offset: found.box.top - contentTop(view) } : null,
    basis: basis(view),
    side: measureSide(view),
  };
  st.wasAtEnd = atEnd(view);
}

// What is drawn stays still: the scroll offset follows the held item,
// since a spacer is only its guess and keeps nothing of what was drawn,
// and no scroll bar the hand holds is drawn from the offset. While the
// hand's scroll runs, the spacer above takes the shift instead, until
// the scroll ends: Safari ends a fling's momentum at any write to the
// offset, and WebKit ends a wheel turn's animation.
// A resize can come before the event of a hand's scroll since the held
// block was found, so under a hand what moved the block is told apart
// from what the hand scrolled.
function hold(view, st) {
  const h = st.held;
  if (h === null) return;
  const owned = handOwns(st);
  holdSide(view, h.side, h.basis === basis(view), owned, view.scrollLeft - h.left);
  moveDrawn(view, st, heldShift(view, st) + (owned ? view.scrollTop - h.top : 0));
}

function heldShift(view, st) {
  const h = st.held;
  if (h === null || h.item === null) return 0;
  const item = document.getElementById(h.item.id);
  const b = item && own(view, item) ? box(item) : null;
  return b === null ? 0 : b.top - contentTop(view) - h.item.offset;
}

// Both engines lay out in units of 1/64 px, so a shift smaller than one
// is rounding, not a move.
const layoutUnit = 1 / 64;

// While the hand owns the offset the stand-in above takes what would
// move the drawn blocks, below zero if it must: a write to the offset
// would end a fling in Safari and drop a thumb drag's move in Chromium.
// Otherwise the offset takes it, in one write of whole pixels.
function moveDrawn(view, st, shift) {
  if (Math.abs(shift) < layoutUnit) return;
  if (handOwns(st)) {
    const above = standIn(view, "above");
    if (above !== null) setStandIn(above, standInSize(above) - shift);
  } else {
    writeTop(view, view.scrollTop + shift);
  }
}

function handOwns(st) {
  return st.pin !== null;
}

function namedPlace(view, st) {
  const n = st.named;
  if (n === null || number(view, "data-placement") === st.placed || view.getAttribute("data-place-kind") !== "position"
      || number(view, "data-reported") !== n.report) return null;
  const item = viewItems(view).find((element) => number(element, "data-block") === n.block);
  if (item === undefined) return null;
  const b = box(item);
  return b === null ? null : { item, box: b };
}

function following(view, st) {
  return view.getAttribute("data-place-kind") === "follow" && !st.hand;
}

// A gutter's box reaches the end of the widest text the view lays out.
// The boxes count in the scroll width, so an extent read from it would
// hold the scroll width up after the widest line shrank.
function writeTextExtent(view) {
  if (!sideways(view) || view.querySelector(":scope > .view-content > .view-lines .view-gutter") === null) return;
  const start = textLeft(view) - view.scrollLeft;
  let widest = 0;
  for (const line of ownLines(view)) {
    const all = pieces(line);
    const right = all.length > 0 ? all[all.length - 1].getBoundingClientRect().right : textBox(line).right;
    widest = Math.max(widest, right - start);
  }
  setStyle(view, "--views-text-extent", `${widest}px`);
}

function setStyle(element, name, value) {
  if (element.style.getPropertyValue(name) !== value) element.style.setProperty(name, value);
}

// Where lines do not wrap, the content is as wide as the widest block
// this page measured since the last edit, and never narrower than the
// sideways place and the view's width, so the place holds as the widest
// block leaves the drawn run. An edit may have shrunk the widest block.
function sizeSideways(view, st) {
  const c = content(view);
  if (c === null || !sideways(view)) return;
  const b = `${basis(view)} ${view.getAttribute("data-version")}`;
  if (st.widestBasis !== b) {
    st.widest = 0;
    st.widestBasis = b;
  }
  const lines = c.querySelector(":scope > .view-lines");
  st.widest = Math.max(st.widest, lines === null ? 0 : lines.scrollWidth);
  const width = contentSize(view).width;
  const size = Math.ceil(Math.max(st.widest, view.scrollLeft + width));
  setStyle(c, "--views-content-reach", `${Math.max(0, size - width)}px`);
  // The gutter's cells keep to the view's edge only inside the gutter's
  // box, which must reach as far as the view can scroll.
  const extent = parseFloat(view.style.getPropertyValue("--views-text-extent"));
  if (Number.isFinite(extent) && extent < size) setStyle(view, "--views-text-extent", `${size}px`);
}

// Under a hand the scroller under it and every one around it keep their
// boxes and their content's, on both axes, from the first input to rest:
// Chromium drops a thumb drag's move whenever the scroll length changes,
// even by a pixel, and never regains it. Content past the pinned size is
// clipped. The page owns the view's style and the morph keeps it.
function pinsOf(view) {
  const all = [];
  for (let v = view; v !== null; v = v.parentElement?.closest(".view[data-placement]") ?? null) all.push(v);
  return all;
}

function pin(view) {
  for (const v of pinsOf(view)) {
    const st = states.get(v);
    if (st === undefined || st.pin !== null) continue;
    const c = content(v);
    const outer = v.getBoundingClientRect();
    // The view's scroll extents are rounded to whole pixels, so pinned to
    // them a content of fractional size would overflow its view by the
    // fraction and give it a scroll range of its own while the hand is
    // on another scroller. The content's border box is the extent itself.
    const box = c === null ? null : c.getBoundingClientRect();
    st.pin = { block: outer.height, inline: outer.width };
    setStyle(v, "box-sizing", "border-box");
    setStyle(v, "block-size", `${outer.height}px`);
    setStyle(v, "inline-size", `${outer.width}px`);
    setStyle(v, "flex", "none");
    // The content keeps its border box, which it clips to; its end
    // padding keeps its content box, and so the lines, as wide as the
    // view.
    if (c !== null) {
      setStyle(c, "box-sizing", "border-box");
      setStyle(c, "block-size", `${box.height}px`);
      setStyle(c, "inline-size", `${box.width}px`);
      setStyle(c, "overflow", "clip");
    }
  }
}

// At rest the stand-ins take their sizes, and the offset that holds the
// block at the top edge is found, while the boxes are still pinned; the
// pin then goes and the offset is written with no layout between, so the
// browser never sees content shorter than an offset the page is about
// to move.
function unpin(view, st) {
  if (st.pin === null) return;
  sizeSpacers(view, false);
  const target = view.scrollTop + heldShift(view, st);
  const left = view.scrollLeft;
  st.pin = null;
  for (const name of ["box-sizing", "block-size", "inline-size", "flex"]) view.style.removeProperty(name);
  const c = content(view);
  if (c !== null) for (const name of ["box-sizing", "block-size", "inline-size", "overflow"]) c.style.removeProperty(name);
  writeTop(view, target, left);
}

// As plain HTML shows at a point as far down the view as the thumb is
// down its track the content at the thumb's share of the whole, a block
// named under a hand where only stand-in lies goes to that point.
function keptPoint(view) {
  const range = view.scrollHeight - view.clientHeight;
  const share = range > 0 ? view.scrollTop / range : 0;
  return contentTop(view) + share * view.clientHeight;
}

// A view is unseen from its first screen, and from one that shows it
// another buffer, until what is drawn covers it.
function afterChange(view, st, fresh) {
  if (fresh || (st.showing !== null && view.getAttribute("data-showing") !== st.showing)) st.unseen = true;
  if (!handOwns(st)) writeFacts(view);
  const lines = view.querySelector(":scope > .view-content > .view-lines");
  if (lines !== st.lines) {
    if (st.lines) sizes.unobserve(st.lines);
    if (lines) sizes.observe(lines);
    st.lines = lines;
  }
  writeTextExtent(view);
  // Under a hand the stand-in above keeps its size while a block drawn
  // at the top edge is held; where only stand-in lay there, nothing seen
  // moves, so it takes its estimate and the blocks drawn go where the
  // estimate puts them, as they would at the kept point that named them
  // had the hand stood still.
  const holding = handOwns(st) && st.held !== null && st.held.item !== null;
  sizeSpacers(view, holding);
  const placement = number(view, "data-placement");
  // A place this page named from a stand-in is laid only by the
  // placement Tuna made from that report; any later screen ends it.
  const named = fresh || handOwns(st) ? null : namedPlace(view, st);
  if (st.named !== null && (number(view, "data-reported") ?? -1) >= st.named.report && named === null) st.named = null;
  if (!fresh) hold(view, st);
  if (named !== null) {
    const at = named.box.top + st.named.into * named.box.height;
    moveDrawn(view, st, at - contentTop(view));
    st.named = null;
    st.placed = placement;
    st.pointShown = false;
    st.owed = st.moving ? true : "settled";
  } else if (placement !== st.placed && handOwns(st) && !fresh) {
    // Under a hand another placement waits for rest, when this page's
    // own place wins: a key or a press here brings rest before its own.
    st.placed = placement;
  } else if (fresh || placement !== st.placed) {
    // A placement the first screen's script carried out is carried out
    // again, since a web font may have loaded since and moved the text.
    // Where the view was scrolled in another buffer says nothing of this
    // one, so following point there starts from the base it is sent.
    const placed = placeView(view, fresh || view.getAttribute("data-showing") !== st.showing);
    placeRows(view);
    st.placed = placement;
    st.pointShown = false;
    st.hand = false;
    st.edge = (fresh ? firstEdge(view, placement) : null) ?? placed;
    st.owed = true;
  } else {
    if (view.hasAttribute("data-tail") && st.wasAtEnd && !handOwns(st)) toEnd(view);
    // Point stays in view after every change while the view follows it,
    // as Emacs's redisplay keeps it, not only after a command moved it.
    if (following(view, st)) {
      if (view.hasAttribute("data-lead")) st.edge = follow(view) ?? st.edge;
      else keepAt(view, view.getAttribute("data-place-edge") ?? "top");
    }
  }
  if (!handOwns(st)) sizeSideways(view, st);
  if (st.unseen && covered(view)) st.unseen = false;
  setUnseen(view, st.unseen);
  st.showing = view.getAttribute("data-showing");
  const reported = number(view, "data-reported");
  if (st.sent !== null && reported === st.sent) st.sent = null;
  capture(view, st);
  if (!sendMove(view)) reportIfDue(view, st, false);
}

function elementOf(node) {
  return node.nodeType === Node.ELEMENT_NODE ? node : node.parentElement;
}

// A segment holds text from data-at to data-to; any other element
// marked with data-to stands for tokens.
function standsForTokens(element) {
  return element.hasAttribute("data-to") && !element.classList.contains("segment");
}

function markedAncestor(element, within, token) {
  for (let e = element; e !== null && e !== within; e = e.parentElement) {
    if (standsForTokens(e)) return e;
    if (!token && (e.hasAttribute("data-at") || e.hasAttribute("data-line"))) return e;
  }
  return null;
}

function codePoints(text) {
  let n = 0;
  for (const _ of text) n++;
  return n;
}

// Tuna draws marks only where a line's characters stop being the
// buffer's next tokens: past an element that stands for tokens, the
// count starts again after them.
// A run of raw bytes or control characters is one element, so the
// caret's offset in it names the token. A node drawn in a line, as a
// link is, holds its children drawn with their own marks, so a caret
// among them is counted on the innermost, not taken past the node.
function placeIn(marked, node, offset) {
  if (standsForTokens(marked)) {
    const glyphs = number(marked, "data-glyphs");
    const at = number(marked, "data-at");
    if (glyphs === null || node === undefined) return { token: at };
    const range = document.createRange();
    range.selectNodeContents(marked);
    range.setEnd(node, offset);
    return { token: Math.min(number(marked, "data-to") - 1, at + Math.floor(codePoints(range.toString()) / glyphs)) };
  }
  let at = number(marked, "data-at");
  let count = 0;
  let done = false;
  let inside = null;
  const visit = (n) => {
    if (n === node) {
      if (n.nodeType === Node.TEXT_NODE) count += codePoints(n.data.slice(0, offset));
      else for (let i = 0; i < offset && i < n.childNodes.length && !done; i++) visit(n.childNodes[i]);
      done = true;
    } else if (n.nodeType === Node.TEXT_NODE) {
      count += codePoints(n.data);
    } else if (n.nodeType === Node.ELEMENT_NODE) {
      if (n !== marked && standsForTokens(n)) {
        if (n.contains(node)) {
          inside = placeIn(markedAncestor(elementOf(node), n.parentElement, false), node, offset);
          done = true;
        } else {
          at = number(n, "data-to");
          count = 0;
        }
      } else {
        if (n !== marked && n.classList.contains("segment")) {
          at = number(n, "data-at");
          count = 0;
        }
        for (const child of n.childNodes) {
          visit(child);
          if (done) return;
        }
      }
    }
  };
  visit(marked);
  if (inside !== null) return inside;
  return at !== null ? { at, count } : { line: number(marked, "data-line"), count };
}

// WebKit gives an offset past the end of an empty element, such as a
// gap, under the point.
function caretAt(x, y) {
  const within = (node, offset) =>
    ({ node, offset: Math.min(offset, node.nodeType === Node.TEXT_NODE ? node.data.length : node.childNodes.length) });
  if (typeof document.caretPositionFromPoint === "function") {
    const caret = document.caretPositionFromPoint(x, y);
    return caret && within(caret.offsetNode, caret.offset);
  }
  if (typeof document.caretRangeFromPoint === "function") {
    const range = document.caretRangeFromPoint(x, y);
    return range && within(range.startContainer, range.startOffset);
  }
  return null;
}

function caretBox(caret) {
  const range = document.createRange();
  range.setStart(caret.node, caret.offset);
  range.collapse(true);
  const rects = range.getClientRects();
  if (rects.length > 0) return rects[0];
  const element = caret.node.nodeType === Node.ELEMENT_NODE ? caret.node.childNodes[caret.offset] ?? caret.node : caret.node.parentElement;
  return element instanceof Element ? element.getBoundingClientRect() : null;
}

function ownLines(view) {
  return Array.from(view.querySelectorAll(".line[data-line]")).filter((line) => own(view, line));
}

function firstEndingBelow(lines, y) {
  return firstNotBefore(lines, (line) => line.getBoundingClientRect().bottom <= y);
}

function lineAbove(view, y) {
  const lines = ownLines(view);
  const i = firstEndingBelow(lines, y);
  if (i < lines.length && lines[i].getBoundingClientRect().top <= y) return lines[i];
  return i > 0 ? lines[i - 1] : null;
}

function placeOf(view, target, x, y) {
  const caret = caretAt(x, y);
  const caretElement = caret && elementOf(caret.node);
  const inView = caretElement !== null && caretElement !== undefined && own(view, caretElement);
  const token = target instanceof Element ? markedAncestor(target, view, true) : null;
  if (token !== null && !(inView && token.contains(caretElement))) return placeIn(token);
  if (inView) {
    const marked = markedAncestor(caretElement, view, false);
    const line = caretElement.closest(".line");
    if (marked !== null && !(line !== null && view.contains(line) && y > line.getBoundingClientRect().bottom)) {
      return placeIn(marked, caret.node, caret.offset);
    }
  }
  const line = lineAbove(view, y);
  return line === null ? null : placeIn(line, line, line.childNodes.length);
}

function markAtX(line, x, y) {
  for (const piece of pieces(line)) {
    const b = piece.getBoundingClientRect();
    if (x < b.left || x >= b.right) continue;
    if (piece.hasAttribute("data-gap")) return gapMark(piece, (x - b.left) / Math.max(1, b.width));
    const caret = caretAt(x, y);
    if (caret && piece.contains(caret.node)) return placeIn(piece, caret.node, caret.offset);
    const at = number(piece, "data-at");
    const length = number(piece, "data-to") - at;
    return { at, count: Math.min(length - 1, Math.floor(((x - b.left) / Math.max(1, b.width)) * length)) };
  }
  const all = pieces(line);
  if (all.length > 0) {
    const last = all[all.length - 1];
    return last.hasAttribute("data-gap") ? gapMark(last, 1) : { at: number(last, "data-to") - 1 };
  }
  const caret = caretAt(x, y);
  return caret && line.contains(caret.node) ? placeIn(line, caret.node, caret.offset) : placeIn(line, line, line.childNodes.length);
}

// A caret at the start of a wrapped row is also the end of the row
// before, and Chrome gives one on the row before, so the row's start is
// its first character whose box is on the row.
function rowAt(view, x, y) {
  const target = document.elementFromPoint(x, y);
  if (!target || !view.contains(target)) return null;
  const caret = caretAt(x, y);
  let b = caret && caretBox(caret);
  if (!b) return null;
  if (caret.node.nodeType === Node.TEXT_NODE) {
    const range = document.createRange();
    const half = lineHeight(view) / 2;
    while (caret.offset < caret.node.data.length) {
      range.setStart(caret.node, caret.offset);
      range.setEnd(caret.node, caret.offset + 1);
      const r = range.getBoundingClientRect();
      if (r.bottom > y - half) { b = r; break; }
      caret.offset++;
    }
  }
  const element = elementOf(caret.node);
  const marked = element && view.contains(element) ? markedAncestor(element, view, false) : null;
  const at = marked !== null ? placeIn(marked, caret.node, caret.offset) : placeOf(view, target, x, y);
  return at ? { at, top: b.top, bottom: b.bottom, caret } : null;
}

// In a stand-in the row at y is the block its share names, over the
// stretch of the stand-in that share gives it.
function rowAtY(view, x, y) {
  const spacer = spacerAt(view, y);
  if (spacer === null) return rowAt(view, x, y);
  const b = spacer.getBoundingClientRect();
  const share = (y - b.top) / Math.max(1, b.height);
  const { total, k } = standInUnit(spacer, share);
  const top = b.top + (k * b.height) / total;
  return { at: standInMark(spacer, share), top, bottom: top + b.height / total };
}

function rowsInView(view) {
  const top = contentTop(view);
  const bottom = top + view.clientHeight;
  const m = margin(view);
  const x = textLeft(view) + 1;
  let first = rowAtY(view, x, top + m + 1);
  if (first !== null && first.top < top + m - 0.5) first = rowAtY(view, x, first.bottom + 1) ?? first;
  let last = rowAtY(view, x, bottom - m - 1);
  if (last !== null && last.bottom > bottom - m + 0.5) last = rowAtY(view, x, last.top - 1) ?? last;
  return { start: first?.at ?? null, end: last?.at ?? null };
}

// The place after the last character of ROW: the end of its line, or,
// where the line, or the node drawn whole it is in, goes on below the
// row, where the next row starts. The point at the row's right end may
// be a scroll bar's, so the row's characters are walked from its first,
// as rowAt walks to it, through WITHIN, so a table row's later cells
// count.
function rowEnd(view, row, within) {
  const line = lineAbove(view, (row.top + row.bottom) / 2);
  if (line === null) return null;
  const root = within ?? line;
  const start = row.caret?.node;
  if (start && root.contains(start) && root.getBoundingClientRect().bottom > row.bottom + 0.5) {
    const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
    walker.currentNode = start;
    const range = document.createRange();
    let node = start.nodeType === Node.TEXT_NODE ? start : walker.nextNode();
    let i = node === start ? row.caret.offset : 0;
    for (; node !== null; node = walker.nextNode(), i = 0) {
      for (; i < node.data.length; i++) {
        range.setStart(node, i);
        range.setEnd(node, i + 1);
        const r = range.getBoundingClientRect();
        if (r.height > 0 && r.top >= row.bottom - 0.5) {
          const marked = markedAncestor(elementOf(node), view, false);
          if (marked !== null) return placeIn(marked, node, i);
        }
      }
    }
  }
  return placeIn(line, line, line.childNodes.length);
}

function lastItemAbove(view, y) {
  const items = viewItems(view);
  const end = firstNotBefore(items, (item) => {
    const b = box(item);
    return b === null || b.top < y - 0.5;
  });
  for (let k = end - 1; k >= 0; k--) {
    const b = box(items[k]);
    if (b !== null) return { item: items[k], box: b };
  }
  return null;
}

// The text of the rows at least partly in view, the scroll margin
// ignored, as avy and flash search from window-start to window-end. A
// row in a spacer shows no text, so the range ends where it stands; an
// atom has no row, so the range takes it whole, as it does a node drawn
// whole that ends in view.
function rangeShown(view) {
  const top = contentTop(view);
  const bottom = top + view.clientHeight;
  const x = textLeft(view) + 1;
  const first = rowAtY(view, x, top + 1);
  const start = first?.at ?? null;
  if (spacerAt(view, bottom - 1) !== null) return { start, end: rowAtY(view, x, bottom - 1)?.at ?? null };
  const found = lastItemAbove(view, bottom);
  if (found === null) return { start, end: null };
  const node = found.item.classList.contains("node") ? found.item : null;
  if (node !== null && (found.box.bottom <= bottom + 0.5 || node.querySelector(".line[data-line]") === null)) {
    return { start, end: { at: number(node, "data-to"), count: 0 } };
  }
  const last = rowAt(view, x, Math.min(bottom, found.box.bottom) - 1);
  return { start, end: last === null ? null : rowEnd(view, last, node) };
}

// The rows wholly in view, top to bottom, as Emacs counts a window's
// lines: a row partly above the top edge is not one.
function rowsShown(view) {
  const lh = lineHeight(view);
  const top = contentTop(view);
  const bottom = top + view.clientHeight;
  const x = textLeft(view) + 1;
  const rows = [];
  let y = top + 1;
  while (y < bottom) {
    const row = rowAtY(view, x, y);
    if (row === null) { y += lh; continue; }
    if (row.top >= top - 0.5 && row.bottom <= bottom + 0.5) rows.push(row);
    y = Math.max(y + 1, row.bottom + 1);
  }
  return rows;
}

// As Emacs's recenter counts screen lines, the rows a placement asks for
// are the rows M-r counts, wherever their heights differ, and stay
// outside the scroll margin, at most a quarter of them.
function placeRows(view) {
  const asked = number(view, "data-place-rows");
  const kind = view.getAttribute("data-place-kind");
  const b = asked === null ? null : extentOf(view, ".view-place", number(view, "data-place-at"));
  if (b === null || (kind !== "top" && kind !== "bottom")) return;
  const rows = rowsShown(view);
  const top = contentTop(view);
  const y = b.top - view.scrollTop + top + 0.5;
  const at = rows.findIndex((row) => row.top <= y && y < row.bottom);
  if (at < 0) return;
  const m = Math.min(number(view, "data-scroll-margin") ?? 0, Math.floor(rows.length / 4));
  const n = Math.max(m, Math.min(asked, rows.length - 1 - m));
  if (kind === "top") setScroll(view, view.scrollTop + rows[Math.max(0, at - n)].top - top);
  else setScroll(view, view.scrollTop + rows[Math.min(rows.length - 1, at + n)].bottom - (top + view.clientHeight));
}

function inViewRows(view, element) {
  const b = element.getBoundingClientRect();
  const top = contentTop(view);
  return b.bottom > top + 0.5 && b.top < top + view.clientHeight - 0.5;
}

function rowY(view, b) {
  const top = contentTop(view);
  return Math.min(Math.max(b.top + b.height / 2, top + 1), top + view.clientHeight - 1);
}

function cuts(b, x) {
  return b.left < x - 0.5 && b.right > x + 0.5;
}

// The column at the left edge is counted on the first line in view that
// it cuts, in positions from its start. Where it cuts none, as when lines
// start right of the edge or end left of it, or the content is a node
// such as a table, the place is the length the view is scrolled by.
function columnOf(view) {
  if (!sideways(view)) return { left: null, length: null };
  const left = textLeft(view);
  const cut = ownLines(view).find((line) => inViewRows(view, line) && cuts(textBox(line), left));
  if (cut) return { left: markAtX(cut, left + 0.5, rowY(view, textBox(cut))), length: null };
  return { left: null, length: view.scrollLeft };
}

// Each line in view, and each long line drawn, names where the view's
// edges cut it, since a line of wider characters shows fewer at the same
// scroll offset; a long line above or below the view too, or it would be
// drawn around a column counted on another line, its end drawn where the
// view is not, and its width would change the scroll width. An edge that
// does not cut a line names nothing for it, and Tuna finds the line's
// start or end in its text: the page cannot name the end of a long line
// it draws in part.
// Each edge is the caret's place there, so a character an edge cuts is
// shown when most of it is in view.
function sidesOf(view) {
  if (!sideways(view)) return [];
  const left = textLeft(view);
  const right = textRight(view);
  return ownLines(view).filter((line) => pieces(line).length > 0 || inViewRows(view, line)).map((line) => {
    const b = textBox(line);
    const y = rowY(view, line.getBoundingClientRect());
    return {
      line: mark(line),
      left: cuts(b, left) ? markAtX(line, left + 0.5, y) : null,
      right: cuts(b, right) ? markAtX(line, right - 0.5, y) : null,
      beyond: b.left < left - 0.5 && b.right <= left + 0.5 ? "left" : b.left >= right - 0.5 ? "right" : null,
    };
  });
}

function gapNearSides(view) {
  if (!sideways(view)) return false;
  const reach = (drawnScreens(view) * contentSize(view).width) / 2;
  const from = textLeft(view) - reach;
  const to = textRight(view) + reach;
  return longLines(view).some((line) => inViewRows(view, line) && pieces(line).some((piece) => {
    if (!piece.hasAttribute("data-gap")) return false;
    const b = piece.getBoundingClientRect();
    return b.right > from && b.left < to;
  }));
}

function pointVisible(view) {
  const b = pointExtent(view);
  return b !== null && b.top + b.height > view.scrollTop + 0.5 && b.top < view.scrollTop + view.clientHeight - 0.5;
}

// A probe costs a layout, and a mouse event would make one each, so an
// element's cells are measured again only after a screen, a resize or a
// font that loads.
let cellSizes = new WeakMap();

function forgetCells() {
  cellSizes = new WeakMap();
}

function cellSize(element) {
  let cell = cellSizes.get(element);
  if (cell === undefined) {
    const probe = document.createElement("span");
    probe.textContent = "0";
    probe.style.cssText = "position: absolute; visibility: hidden;";
    element.append(probe);
    const height = probe.getBoundingClientRect().height || lineHeight(element);
    probe.remove();
    cell = { width: charWidth(element), height };
    cellSizes.set(element, cell);
  }
  return cell;
}

// An element marked data-body-cells, such as a terminal's screen, has
// cells of its own font; other views count cells of the view's.
function cells(view) {
  const marked = view.querySelector("[data-body-cells]");
  const cell = cellSize(marked && own(view, marked) ? marked : view);
  const { width, height } = contentSize(view);
  return { columns: Math.max(1, Math.floor(width / cell.width)), rows: Math.max(1, Math.floor(height / cell.height)) };
}

// The reach: views:drawn-screens view heights beyond each edge, in
// blocks at the advance this page measured of them on average; with no
// block measured, twice the last ask where the view is not
// covered, and nothing, null, where it is, since there is nothing to
// count by. Beyond each side of a line that does not wrap, the screens'
// width in positions at the width this page measured the pieces drawn to
// take, or, with none measured, null, which Tuna takes as one piece.
function wanted(view, st) {
  const count = drawnScreens(view);
  const mean = meanReach(tableOf(view));
  const blocks = mean !== null ? Math.ceil((count * view.clientHeight) / Math.max(1, mean)) + 1
    : covered(view) ? null
    : Math.min(mostAsked(view), 2 * Math.max(1, st.ask?.above ?? 0, st.ask?.below ?? 0, drawnBlocks(view)));
  const perPx = positionsPerPx(view);
  return { above: blocks, below: blocks, side: perPx === null ? null : Math.max(1, Math.ceil(count * contentSize(view).width * perPx)) };
}

// Tuna refuses an ask of its most or more.
function mostAsked(view) {
  return number(view, "data-most-wanted") - 1;
}

function drawnBlocks(view) {
  return viewItems(view).filter((item) => number(item, "data-block") !== null).length;
}

// While a view is unseen, an answer that left a side uncovered at the
// same mean is asked again for twice that side, so each answer draws
// more or reaches the buffer's end and the view is shown.
function widened(view, st, ask) {
  if (!st.unseen || st.ask === null) return ask;
  const gap = uncovered(view);
  const w = { ...ask };
  for (const side of ["above", "below"]) {
    if (gap[side] && w[side] <= st.ask[side]) w[side] = Math.min(mostAsked(view), 2 * st.ask[side]);
  }
  return w;
}

function positionsPerPx(view) {
  let positions = 0;
  let width = 0;
  for (const line of longLines(view)) {
    for (const piece of pieces(line)) {
      if (piece.hasAttribute("data-gap")) continue;
      positions += number(piece, "data-to") - number(piece, "data-at");
      width += piece.getBoundingClientRect().width;
    }
  }
  return width > 0 ? positions / width : null;
}

function drawnBeyond(view) {
  const lines = content(view)?.querySelector(":scope > .view-lines");
  if (!lines) return null;
  const b = lines.getBoundingClientRect();
  const top = contentTop(view);
  return { above: top - b.top, below: b.bottom - (top + view.clientHeight) };
}

// Less than half the reach drawn beyond an edge the run does not reach
// the buffer's end at, so a scroll asks again well before it reaches
// what is not drawn, and a run drawn for the reach asks nothing. A run
// drawn for an ask that still falls short, as when its blocks are
// smaller than the mean, is asked again only once the mean has changed
// the ask, since a report that tells nothing new is not sent.
function short(view) {
  const d = drawnBeyond(view);
  if (d === null) return false;
  const need = (drawnScreens(view) * view.clientHeight) / 2;
  return (!view.hasAttribute("data-run-at-start") && d.above < need)
    || (!view.hasAttribute("data-run-at-end") && d.below < need);
}

// More drawn beyond an edge than Tuna keeps a run for, as a first guess
// larger than the view needs is: every later screen would carry it.
function excess(view) {
  const d = drawnBeyond(view);
  if (d === null || meanReach(tableOf(view)) === null) return false;
  const most = number(view, "data-kept-past-ask") * drawnScreens(view) * view.clientHeight;
  return d.above > most || d.below > most;
}

// Where the top edge lies in a stand-in, the top is the block its share
// names; under a hand, where only stand-in lies at the kept point, the
// block named there.
function topPlace(view, st) {
  if (handOwns(st)) {
    const kept = keptPoint(view);
    const spacer = spacerAt(view, kept);
    if (spacer !== null) return { mark: spacerMarkAtY(spacer, kept), fraction: 0, spacer: true, into: intoAtY(spacer, kept), kept: true };
  }
  const top = contentTop(view);
  const spacer = spacerAt(view, top);
  if (spacer !== null) return { mark: spacerMarkAtY(spacer, top), fraction: 0, spacer: true, into: intoAtY(spacer, top) };
  const found = topItem(view);
  return found
    ? { mark: mark(found.item), fraction: Math.min(1, Math.max(0, (top - found.box.top) / Math.max(1, found.box.height))), spacer: false }
    : { mark: null, fraction: 0, spacer: false };
}

function measure(view, st, settled, reask) {
  const at = topPlace(view, st);
  st.into = at.into ?? 0;
  // The rows Tuna draws around are those the named block will show.
  const { start, end } = at.kept ? { start: at.mark, end: at.mark } : rowsInView(view);
  const shown = rangeShown(view);
  const { columns, rows } = st.reportedCells ?? cells(view);
  const { left, length } = columnOf(view);
  return {
    type: "scroll",
    view: number(view, "data-view"),
    placement: st.placed,
    version: number(view, "data-version"),
    top: at.mark,
    spacer: at.spacer,
    fraction: at.fraction,
    left,
    length,
    sides: sidesOf(view),
    start,
    end,
    shownStart: shown.start,
    shownEnd: shown.end,
    atStart: view.hasAttribute("data-run-at-start") && view.scrollTop <= 0.5,
    atEnd: atEnd(view),
    columns,
    rows,
    pointVisible: pointVisible(view),
    wanted: reask || st.ask === null ? widened(view, st, wanted(view, st)) : st.ask,
    hand: st.moving || settled,
    settled,
    edge: st.edge,
  };
}

// One report is on its way per view until a screen brings its number
// back: over a slow link, reports sent faster than screens return would
// queue up and describe the past. Each report makes Tuna draw its client
// again, so one that tells nothing new is not sent.
function reportIfDue(view, st, settled) {
  if (st.sent === null) decideReport(view, st, settled);
  else if (settled) st.owed = "settled";
}

function decideReport(view, st, settled) {
  if (!view.isConnected || view.clientHeight === 0) return;
  const lacking = short(view);
  const trim = excess(view);
  // A view's size is the cells of text that fit it: in WebKit a view in
  // a flex column, sized from content of hundreds of thousands of px,
  // is 1/64 px taller or shorter with each run, and its whole px flip.
  // A screen can resize the view before the observer's callback forgets
  // the cells, so they are kept only for the size they were counted in.
  const size = `${view.clientWidth} ${view.clientHeight}`;
  if (st.currentCells === null || st.currentCells.size !== size) st.currentCells = { ...cells(view), size };
  const fit = st.currentCells;
  const resized = st.reportedCells?.columns !== fit.columns || st.reportedCells?.rows !== fit.rows;
  const gapNear = gapNearSides(view);
  const lead = view.hasAttribute("data-lead");
  // The other devices keep point at the edge following it brought it to.
  const turned = lead && following(view, st) && st.edge !== st.edgeReported;
  // Point shown at the last check that left the view by a resize, a
  // font, a screen or an edit, not by the hand, is followed, as Emacs's
  // redisplay keeps point in view; the hand's scroll and a placement
  // leave point where they put it.
  const visible = pointVisible(view);
  const lost = lead && st.pointShown && !visible && !st.moving && !following(view, st);
  st.pointShown = visible;
  // Following point moves a view sideways without the hand, and what
  // each line shows, which Tuna reads from the report, moves with it;
  // the hand's slide is reported at rest.
  const slid = !st.moving && sideways(view) && Math.abs(view.scrollLeft - st.reportedLeft) >= 0.5;
  // Tuna keeps the top line following point brings the leading view to,
  // for the pages that show the view after it.
  const followed = lead && following(view, st) && Math.abs(view.scrollTop - st.reportedTop) >= 0.5;
  if (!(st.owed || lacking || trim || gapNear || resized || turned || settled || lost || slid || followed)) return;
  st.reportedCells = fit;
  st.reportedLeft = view.scrollLeft;
  st.reportedTop = view.scrollTop;
  // The page asks anew only with the hand, a size or a placement.
  const reask = Boolean(st.owed) || resized || settled || st.moving || lacking || trim;
  const report = { ...measure(view, st, settled || st.owed === "settled", reask), lost };
  const text = JSON.stringify(report);
  if (text === st.last) return;
  st.last = text;
  st.owed = false;
  st.edgeReported = st.edge;
  st.ask = report.wanted;
  send(numbered(view, st, report));
}

// A report whose top lies in a stand-in names a block there; the page
// keeps it, to put the block where it named it once it is drawn.
function numbered(view, st, report) {
  st.sent = ++reports;
  if (report.spacer && report.top?.block !== undefined) st.named = { report: st.sent, block: report.top.block, into: st.into };
  return { ...report, report: st.sent };
}

function stateOf(view) {
  let st = states.get(view);
  if (st === undefined) {
    st = newState();
    states.set(view, st);
    sizes.observe(view);
    afterChange(view, st, true);
  }
  return st;
}

function eachView(proc) {
  for (const view of document.querySelectorAll(".view[data-placement]")) proc(view);
}

// Datastar dispatches each event of its stream as a datastar-fetch event
// on the document and patches in its own listener there: a capturing
// listener on the window runs before the patch, and one on the document
// added after Datastar's module runs after it, before the browser paints.
window.addEventListener("datastar-fetch", (event) => {
  if (event.detail.type !== "datastar-patch-elements") return;
  eachView((view) => {
    const st = states.get(view);
    if (st !== undefined) capture(view, st);
  });
}, { capture: true });

document.addEventListener("datastar-fetch", (event) => {
  if (event.detail.type !== "datastar-patch-elements") return;
  forgetCells();
  eachView((view) => {
    const st = states.get(view);
    if (st === undefined) stateOf(view); else afterChange(view, st, false);
  });
});

// Items change size without an edit, as an image decodes or fonts load,
// and the browser's anchoring, which would hold the view still, is off.
const sizes = new ResizeObserver((entries) => {
  forgetCells();
  const changed = new Set();
  for (const entry of entries) {
    const view = entry.target.closest(".view[data-placement]");
    if (!entry.target.isConnected || !states.has(view)) {
      sizes.unobserve(entry.target);
      continue;
    }
    changed.add(view);
  }
  for (const view of changed) {
    const st = states.get(view);
    st.currentCells = null;
    afterChange(view, st, false);
  }
});

// A line that does not wrap is as wide as the view whatever its text,
// so a font that loads changes no size the observer sees; its glyphs'
// widths move the text under the left edge.
document.fonts.addEventListener("loadingdone", () => {
  forgetCells();
  eachView((view) => {
    const st = states.get(view);
    if (st === undefined) return;
    st.currentCells = null;
    afterChange(view, st, false);
  });
});

document.addEventListener("scroll", (event) => {
  const view = event.target;
  if (!(view instanceof Element) || !view.hasAttribute("data-placement")) return;
  const st = states.get(view);
  if (st === undefined) return;
  if (byHand(view)) {
    handScrolled(view, st);
    st.scrolling = true;
  }
  capture(view, st);
  reportIfDue(view, st, false);
}, { capture: true, passive: true });

function handScrolled(view, st) {
  if (!st.moving) st.owed ||= true;
  pin(view);
  st.pointShown = false;
  st.hand = true;
  st.moving = true;
  st.edge = "top";
  forgetWrite(view);
}

// Rest: the scroll has ended and no button or finger is down. The page
// unpins, sizes the stand-ins from what it measured, holds the block at
// the top edge with one write of whole pixels, and reports the place, so
// a fling moves the other clients once, where it ends. A scroll made of
// steps, as a wheel's notches are, ends at each step.
let pressed = false;
let touches = 0;

function rest(view, st, now) {
  if (st.pin === null && !st.moving) return;
  st.scrolling = false;
  for (const v of pinsOf(view)) {
    const outer = states.get(v);
    if (outer !== undefined && (v === view || !outer.moving)) unpin(v, outer);
  }
  afterChange(view, st, false);
  if (!st.moving) return;
  st.moving = false;
  if (now) decideReport(view, st, true); else reportIfDue(view, st, true);
}

function restIdle() {
  if (pressed || touches > 0) return;
  restScrollers();
  eachView((view) => {
    const st = states.get(view);
    if (st !== undefined && !st.scrolling) rest(view, st, false);
  });
}

document.addEventListener("scrollend", (event) => {
  const view = event.target;
  if (!(view instanceof Element) || !view.hasAttribute("data-placement")) return;
  const st = states.get(view);
  if (st === undefined) return;
  st.scrolling = false;
  if (!pressed && touches === 0) rest(view, st, false);
}, { capture: true, passive: true });

// The view's content covers the whole of its padding box, so the only
// press whose target is the view element itself is one on its own scroll
// bars, classic or overlay, or the corner between them: the browser hit
// tests those parts as the scroller, and an overlay bar only while it
// shows, when it would take the press.
function barPressed(event) {
  const target = event.target;
  return target instanceof Element && target.matches(".view[data-placement]") ? target : null;
}

// A key or a press elsewhere brings rest first: it may make the view
// element anew, as a tab switch does, and the new element is placed
// where the last report left it, so a hand's scroll not yet at rest is
// reported at rest first, even past the report in flight, whose screen
// the element may not live to see.
function restBeforeInput(except) {
  eachView((view) => {
    const st = states.get(view);
    if (st === undefined || (except !== null && pinsOf(except).includes(view))) return;
    rest(view, st, true);
  });
}

document.addEventListener("keydown", () => restBeforeInput(null), { capture: true });

document.addEventListener("pointerdown", (event) => {
  if (event.pointerType !== "touch") pressed = true;
  const bar = barPressed(event);
  restBeforeInput(bar);
  if (bar !== null) pin(bar);
}, { capture: true, passive: true });

for (const type of ["pointerup", "pointercancel"]) {
  window.addEventListener(type, (event) => {
    if (event.pointerType === "touch") return;
    pressed = false;
    restIdle();
  }, { capture: true, passive: true });
}

for (const type of ["touchstart", "touchend", "touchcancel"]) {
  window.addEventListener(type, (event) => {
    touches = event.touches.length;
    restIdle();
  }, { capture: true, passive: true });
}

window.addEventListener("resize", () => restBeforeInput(null), { passive: true });

// C-v's step: the view's height less the context lines, as Emacs
// scrolls by the window's height less next-screen-context-lines. A page
// with less drawn past its edge than a step asks for more and is asked
// again, and then steps as far as it has drawn. The step moves the view
// as the hand does, and the answer is the report of its rest, which the
// page also sends as a report: a command quit before it took the answer
// leaves the report to tell Tuna where the view went, and one that took
// it finds the report changes nothing.
// Sideways, as C-x < scrolls, the step is the view's width less the
// context columns, in the cells the page shows, as Emacs counts columns;
// what lies past it is drawn, or a gap whose place the report names.
// BY, rows or columns, makes the step that many. KEEP asks for point's
// place in the view to be kept, at the place given or at point's.
define("views-page", ({ view: id, forward, context, again, sideways: across, by, keep }) => {
  const view = document.getElementById(`view-${id}`);
  if (view === null || number(view, "data-view") !== id) return null;
  const st = stateOf(view);
  if (across) {
    const cw = charWidth(view);
    const step = by === null ? Math.max(cw, contentSize(view).width - context * cw) : by * cw;
    setScroll(view, view.scrollTop, forward ? view.scrollLeft + step : Math.max(0, view.scrollLeft - step));
    return pageReport(view, st);
  }
  const lh = lineHeight(view);
  const step = by === null ? Math.max(lh, view.clientHeight - context * lh) : by * lh;
  const all = viewItems(view);
  const first = all.length > 0 ? box(all[0]) : null;
  const last = all.length > 0 ? box(all[all.length - 1]) : null;
  const top = contentTop(view);
  const drawnTop = first ? first.top - top + view.scrollTop : 0;
  const drawnBottom = last ? last.bottom - top + view.scrollTop : 0;
  const most = Math.min(view.scrollHeight - view.clientHeight, Math.max(0, drawnBottom - view.clientHeight));
  const least = Math.max(0, drawnTop);
  const atStart = view.hasAttribute("data-run-at-start");
  const atEndOfRun = view.hasAttribute("data-run-at-end");
  if (forward ? view.scrollTop >= most - 0.5 && atEndOfRun : view.scrollTop <= least + 0.5 && atStart) {
    return { limit: true };
  }
  if (!again && (forward ? view.scrollTop + step > most + 0.5 && !atEndOfRun : view.scrollTop - step < least - 0.5 && !atStart)) {
    return { more: true };
  }
  const at = keep === true ? pointPlace(view) : keep || null;
  setScroll(view, forward ? Math.min(most, view.scrollTop + step) : Math.max(least, view.scrollTop - step));
  return { ...pageReport(view, st), ...keptAnswer(view, at) };
});

// As Emacs's scroll-preserve-screen-position t, the place is x and y
// from the view's top left inside its border, so it outlasts the scroll.
function pointPlace(view) {
  const b = pointExtent(view);
  if (b === null || b.top + b.height <= view.scrollTop || b.top >= view.scrollTop + view.clientHeight) return null;
  return { x: b.left - view.scrollLeft, y: b.top - view.scrollTop + b.height / 2 };
}

// As Emacs's t leaves point that the scroll did not take out of view.
function keptAnswer(view, at) {
  if (at === null) return {};
  const b = pointExtent(view);
  const m = margin(view);
  if (b !== null && b.top >= view.scrollTop + m - 0.5 && b.top + b.height <= view.scrollTop + view.clientHeight - m + 0.5) {
    return { keptAt: at };
  }
  const rows = rowsShown(view);
  if (rows.length === 0) return { keptAt: at };
  const n = Math.min(number(view, "data-scroll-margin") ?? 0, Math.floor(rows.length / 4));
  const y = contentTop(view) + at.y;
  const below = rows.findIndex((row) => y < row.bottom);
  const row = rows[Math.max(n, Math.min(below < 0 ? rows.length - 1 : below, rows.length - 1 - n))];
  const x = contentLeft(view) + at.x;
  const middle = (row.top + row.bottom) / 2;
  return { keptAt: at, kept: placeOf(view, document.elementFromPoint(x, middle), x, middle) };
}

function pageReport(view, st) {
  st.pointShown = false;
  st.hand = true;
  st.edge = "top";
  capture(view, st);
  const report = numbered(view, st, measure(view, st, true, true));
  st.ask = report.wanted;
  send(report);
  return { report };
}

// The start of a row wholly in view: ROW from 0 at the top, or from -1
// at the bottom; null, the middle one. A row past the last is the last,
// as move-to-window-line stops at the window's last line.
define("views-row", ({ view: id, row }) => {
  const view = document.getElementById(`view-${id}`);
  if (view === null || number(view, "data-view") !== id) return null;
  const rows = rowsShown(view);
  if (rows.length === 0) return null;
  const index = row === null ? Math.floor(rows.length / 2) : row < 0 ? rows.length + row : row;
  return { version: number(view, "data-version"), at: rows[Math.min(rows.length - 1, Math.max(0, index))].at };
});

define("views-shown", ({ view: id }) => {
  const view = document.getElementById(`view-${id}`);
  if (view === null || number(view, "data-view") !== id) return null;
  const { start, end } = rangeShown(view);
  return start === null || end === null ? null : { version: number(view, "data-version"), start, end, sides: sidesOf(view) };
});

const scrollers = new WeakMap();

// What a browser rounds an edge to.
const itemTolerance = 1;

function rowAxis(scroller) {
  return scroller.getAttribute("data-axis") !== "column";
}

function scrollPosition(scroller) {
  return rowAxis(scroller) ? scroller.scrollLeft : scroller.scrollTop;
}

function setScrollPosition(scroller, position) {
  if (rowAxis(scroller)) scroller.scrollLeft = position; else scroller.scrollTop = position;
}

function scrollerLength(scroller) {
  return rowAxis(scroller) ? scroller.clientWidth : scroller.clientHeight;
}

function scrollerItems(scroller) {
  return Array.from(scroller.children).filter((child) => child.hasAttribute("data-item"));
}

function itemNamed(scroller, name) {
  return name === null ? undefined : scrollerItems(scroller).find((item) => number(item, "data-item") === name);
}

function edges(scroller, item) {
  const outer = scroller.getBoundingClientRect();
  const b = item.getBoundingClientRect();
  const at = scrollPosition(scroller);
  return rowAxis(scroller)
    ? [b.left - outer.left - scroller.clientLeft + at, b.right - outer.left - scroller.clientLeft + at]
    : [b.top - outer.top - scroller.clientTop + at, b.bottom - outer.top - scroller.clientTop + at];
}

function wholly(scroller, item, at) {
  const [start, end] = edges(scroller, item);
  return start >= at - itemTolerance && end <= at + scrollerLength(scroller) + itemTolerance;
}

// An item longer than the scroller shows its start, as Niri shows a
// column wider than the screen.
function nearest(scroller, item, at) {
  const [start, end] = edges(scroller, item);
  const length = scrollerLength(scroller);
  if (start >= at - itemTolerance && end <= at + length + itemTolerance) return at;
  if (start < at || end - start > length) return start;
  return end - length;
}

function itemsInView(scroller) {
  const at = scrollPosition(scroller);
  const length = scrollerLength(scroller);
  return scrollerItems(scroller)
    .filter((item) => {
      const [start, end] = edges(scroller, item);
      return end > at + itemTolerance && start < at + length - itemTolerance;
    })
    .map((item) => number(item, "data-item"));
}

function whollyInView(scroller) {
  const at = scrollPosition(scroller);
  return scrollerItems(scroller)
    .filter((item) => wholly(scroller, item, at))
    .map((item) => number(item, "data-item"));
}

function placeScroller(scroller, placement) {
  const item = itemNamed(scroller, number(scroller, "data-place-item"));
  const focus = itemNamed(scroller, number(scroller, "data-place-focus"));
  let at = scrollPosition(scroller);
  if (item !== undefined) {
    const [start, end] = edges(scroller, item);
    const length = scrollerLength(scroller);
    switch (scroller.getAttribute("data-place-align")) {
      case "start": at = start; break;
      case "end": at = end - length; break;
      case "center": at = (start + end) / 2 - length / 2; break;
      default: at = nearest(scroller, item, at);
    }
  }
  if (focus !== undefined) at = nearest(scroller, focus, at);
  setScrollPosition(scroller, at);
  scrollers.set(scroller, {
    placed: placement, at: scrollPosition(scroller), gesture: false,
    sent: null, owed: true, reported: null, scrolling: false,
  });
  checkScroller(scroller, false);
}

function restingPlace(scroller, state) {
  const at = scrollPosition(scroller);
  const length = scrollerLength(scroller);
  const all = scrollerItems(scroller);
  let best = null;
  for (const item of all) {
    const [start, end] = edges(scroller, item);
    const candidates = getComputedStyle(item).scrollSnapAlign.includes("center")
      ? [["center", (start + end) / 2 - at - length / 2]]
      : [["start", start - at], ["end", end - at - length]];
    for (const [align, distance] of candidates) {
      if (best === null || Math.abs(distance) < Math.abs(best.distance)) best = { item, align, distance };
    }
  }
  if (best === null) return null;
  let index = all.indexOf(best.item);
  // The furthest item wholly in view in the direction the hand moved, as
  // Niri's view_offset_gesture_end chooses.
  const step = at >= state.at ? 1 : -1;
  if (!wholly(scroller, all[index], at)) {
    const next = all[index + step];
    if (next !== undefined && wholly(scroller, next, at)) index += step;
  }
  while (all[index + step] !== undefined && wholly(scroller, all[index + step], at)) index += step;
  return {
    item: number(best.item, "data-item"),
    align: best.align,
    focus: number(all[index], "data-item"),
  };
}

// As for a view, one report is on its way per scroller until a screen
// brings its number back.
function checkScroller(scroller, resting) {
  const state = scrollers.get(scroller);
  if (state === undefined) return;
  if (state.sent !== null) {
    if (resting) state.owed = "rest";
    else if (state.owed !== "rest") state.owed = true;
    return;
  }
  if (!scroller.isConnected || scrollerLength(scroller) === 0) return;
  if (number(scroller, "data-placement") !== state.placed) return;
  const id = number(scroller, "data-scroller");
  if (id === null) return;
  const shown = itemsInView(scroller);
  const whole = whollyInView(scroller);
  const key = `${shown.join(" ")} | ${whole.join(" ")}`;
  const moved = Math.abs(scrollPosition(scroller) - state.at) > itemTolerance;
  if (resting && !moved) state.gesture = false;
  const settled = (resting || state.owed === "rest") && state.gesture && moved;
  if (!settled && !state.owed && key === state.reported) return;
  const report = { type: "scroller", scroller: id, placement: state.placed, items: shown, whole, settled };
  if (settled) {
    const found = restingPlace(scroller, state);
    if (found === null) return;
    Object.assign(report, found);
    state.at = scrollPosition(scroller);
    state.gesture = false;
  }
  state.owed = false;
  state.reported = key;
  state.sent = ++reports;
  send({ ...report, report: state.sent });
}

function scrollersArrived() {
  for (const scroller of document.querySelectorAll("[data-scroller][data-placement]")) {
    const placement = number(scroller, "data-placement");
    const state = scrollers.get(scroller);
    if (state === undefined || state.placed !== placement) {
      placeScroller(scroller, placement);
    } else if (state.sent !== null && number(scroller, "data-reported") === state.sent) {
      state.sent = null;
      checkScroller(scroller, false);
    }
  }
}

// Only a scroll the hand began moves the focus or, at rest, the view in
// the other clients: a placement, or a browser holding its scroll anchor
// or a snap position as the page changes, scrolls too. The hand's wheel,
// touch or press lands inside the scroller it scrolls.
for (const type of ["wheel", "touchstart", "pointerdown"]) {
  document.addEventListener(type, (event) => {
    for (let e = event.target instanceof Element ? event.target.closest("[data-scroller]") : null; e !== null;
         e = e.parentElement?.closest("[data-scroller]") ?? null) {
      const state = scrollers.get(e);
      if (state !== undefined) state.gesture = true;
    }
  }, { capture: true, passive: true });
}

document.addEventListener("scroll", (event) => {
  const scroller = event.target;
  if (!(scroller instanceof Element) || !scroller.hasAttribute("data-scroller")) return;
  const state = scrollers.get(scroller);
  if (state !== undefined) state.scrolling = true;
  checkScroller(scroller, false);
}, { capture: true, passive: true });

// A strip rests as a view does: its scroll has ended and no button or
// finger is down.
function restScrollers() {
  if (pressed || touches > 0) return;
  for (const scroller of document.querySelectorAll("[data-scroller][data-placement]")) {
    const state = scrollers.get(scroller);
    if (state !== undefined && !state.scrolling && state.gesture) checkScroller(scroller, true);
  }
}

document.addEventListener("scrollend", (event) => {
  const scroller = event.target;
  if (!(scroller instanceof Element) || !scroller.hasAttribute("data-scroller")) return;
  const state = scrollers.get(scroller);
  if (state === undefined) return;
  state.scrolling = false;
  if (!pressed && touches === 0) checkScroller(scroller, true);
}, { capture: true, passive: true });

let scheduled = false;
new MutationObserver((records) => {
  wheelMarksArrived(records);
  if (scheduled) return;
  scheduled = true;
  requestAnimationFrame(() => {
    scheduled = false;
    scrollersArrived();
  });
}).observe(document.documentElement, {
  subtree: true,
  childList: true,
  attributes: true,
  attributeFilter: ["data-placement", "data-reported", "data-wheel"],
});

export const dragThreshold = 3;
let press = null;

function modifierNames(event) {
  const names = [];
  if (event.ctrlKey) names.push("control");
  if (event.altKey) names.push("alt");
  if (event.shiftKey) names.push("shift");
  if (event.metaKey) names.push("super");
  return names;
}

// The innermost element marked with the attribute from the target up to
// and including the view, so a mark drawn around a view never takes the
// clicks on its text.
function markedWithin(target, view, attribute) {
  for (let e = target; e !== null; e = e.parentElement) {
    if (e.hasAttribute(attribute)) return e;
    if (e === view) return null;
  }
  return null;
}

// A mark names its modifier as keys:event-modifiers does, since plugins
// write it in Scheme.
const markModifierHeld = new Map([
  ["control", (event) => event.ctrlKey],
  ["meta", (event) => event.altKey],
  ["shift", (event) => event.shiftKey],
  ["super", (event) => event.metaKey],
]);

function takenWithin(target, view, attribute, event) {
  const element = markedWithin(target, view, attribute);
  if (element === null) return null;
  const held = markModifierHeld.get(element.getAttribute(attribute));
  return held !== undefined && held(event) ? null : element;
}

// An event in a grid names the node it stands for, never a character,
// so it is never stale while the node lives.
function placeFor(view, grid, target, x, y) {
  if (grid !== null) {
    const marked = markedAncestor(grid, view, true);
    return marked === null ? null : placeIn(marked);
  }
  return placeOf(view, target, x, y);
}

function referenceOf(target, view, grid) {
  for (let e = target; e !== null; e = e.parentElement) {
    if (e === grid || e === view || e.hasAttribute("data-keymap")) return e;
  }
  return view;
}

function keymapsOf(target, view) {
  const keymaps = [];
  for (let e = target; e !== null; e = e.parentElement) {
    if (e.hasAttribute("data-keymap")) keymaps.push(parseInt(e.getAttribute("data-keymap"), 10));
    if (e === view) break;
  }
  return keymaps;
}

function contentBox(element) {
  const b = element.getBoundingClientRect();
  const style = getComputedStyle(element);
  return {
    left: b.left + element.clientLeft + parseFloat(style.paddingInlineStart),
    top: b.top + element.clientTop + parseFloat(style.paddingBlockStart),
  };
}

// The cell under the pointer is counted here, in the reference's own
// cells, since Tuna keeps no size of the page's.
function pointer(reference, event) {
  const content = contentBox(reference);
  const x = event.clientX - content.left;
  const y = event.clientY - content.top;
  const cell = cellSize(reference);
  return { x, y, column: Math.max(0, Math.floor(x / cell.width)), row: Math.max(0, Math.floor(y / cell.height)) };
}

function sendMouse(view, action, place, extra) {
  const version = number(view, "data-version");
  const showing = number(view, "data-showing");
  const id = number(view, "data-view");
  if (version === null || showing === null || id === null) return;
  send({ type: "mouse", action, view: id, version, showing, ...place, ...extra });
}

// A drag's moves share the view's one report in flight, so a selection
// keeps pace with the screens that draw it.
function sendMove(view) {
  const p = press;
  if (p === null || p.view !== view || p.pending === null) return false;
  const state = states.get(view);
  if (state === undefined || state.sent !== null) return false;
  const { x, y } = p.pending;
  // The screen that frees the move may have replaced the element under
  // the pointer.
  const target = p.pending.target.isConnected ? p.pending.target : document.elementFromPoint(x, y);
  p.pending = null;
  if (!(target instanceof Element) || !own(view, target)) return false;
  const place = placeFor(view, p.grid, target, x, y);
  if (place === null) return false;
  state.sent = ++reports;
  const at = { clientX: x, clientY: y };
  sendMouse(view, "move", place, { modifiers: [], report: state.sent, ...pointer(p.reference, at),
                                   ...namedField(partAgain(p, at)) });
  return true;
}

function keymapsField(keymaps) {
  return keymaps.length === 0 ? {} : { keymaps };
}

// The press's element answers for the release and the drag's moves too,
// so a drag that ends outside it still names the part.
function namedPart(target, view) {
  const named = target.closest("[data-part]");
  return named !== null && view.contains(named) ? named.getAttribute("data-part") : null;
}

// Only the code that drew an element can turn a place into a part, as a
// chart turns it into the time under the pointer.
function askedPart(target, reference, at) {
  const { x, y } = pointer(reference, at);
  const ask = new CustomEvent("tuna-part", { bubbles: true, composed: true, detail: { x, y, part: null } });
  target.dispatchEvent(ask);
  return ask.detail.part ?? null;
}

function partAgain(p, at) {
  if (p.asked === null || !p.asked.isConnected) return p.named;
  return askedPart(p.asked, p.reference, at) ?? p.named;
}

function namedField(named) {
  return named === null ? {} : { "element-part": named };
}

function release(event) {
  const p = press;
  press = null;
  const inView = event.target instanceof Element && own(p.view, event.target);
  const place = inView ? placeFor(p.view, p.grid, event.target, event.clientX, event.clientY) : null;
  sendMouse(p.view, p.dragging ? "drag" : "click", place ?? {},
    { button: p.button, clicks: p.clicks, modifiers: modifierNames(event), ...keymapsField(p.keymaps),
      ...(inView ? pointer(p.reference, event) : {}), ...namedField(partAgain(p, event)) });
}

// Tuna numbers the buttons as Emacs does on X: the left, middle and
// right buttons, then back and forward.
const buttonNumbers = [1, 2, 3, 8, 9];
const buttonMasks = [1, 4, 2, 8, 16];

// A press Tuna took is Tuna's alone, so what the browser would do after
// it, a click, a right press's menu, going back or forward, is cancelled
// until the next press.
let taken = false;

function cancel(event) {
  if (!taken) return;
  event.preventDefault();
  event.stopPropagation();
}

// Taking a press keeps the browser from selecting text and the keyboard
// focus where it is. A press on a view's bar is the browser's.
document.addEventListener("mousedown", (event) => {
  if (press !== null) {
    event.preventDefault();
    return;
  }
  taken = false;
  const button = buttonNumbers[event.button];
  if (button === undefined || !(event.target instanceof Element)) return;
  const view = event.target.closest("[data-view]");
  if (view === null || barPressed(event) !== null) return;
  event.preventDefault();
  taken = true;
  const grid = takenWithin(event.target, view, "data-grid", event);
  const keymaps = keymapsOf(event.target, view);
  const reference = referenceOf(event.target, view, grid);
  const part = askedPart(event.target, reference, event);
  const asked = part === null ? null : event.target;
  const named = part ?? namedPart(event.target, view);
  press = { view, x: event.clientX, y: event.clientY, clicks: event.detail, button, mask: buttonMasks[event.button],
            keymaps, grid, reference, dragging: false, pending: null, named, asked };
  const fields = { button, clicks: event.detail, modifiers: modifierNames(event), ...keymapsField(keymaps),
                   ...pointer(reference, event), ...namedField(named) };
  const place = placeFor(view, grid, event.target, event.clientX, event.clientY) ?? {};
  sendMouse(view, "down", place, fields);
}, true);

// A release outside the window sends no mouseup, so a move with the
// button up ends the press.
window.addEventListener("mousemove", (event) => {
  const p = press;
  if (p === null) return;
  if ((event.buttons & p.mask) === 0) {
    release(event);
    return;
  }
  if (!p.dragging && Math.hypot(event.clientX - p.x, event.clientY - p.y) <= dragThreshold) return;
  p.dragging = true;
  p.pending = { x: event.clientX, y: event.clientY, target: event.target };
  sendMove(p.view);
}, { passive: true });

window.addEventListener("mouseup", (event) => {
  if (press !== null && buttonNumbers[event.button] === press.button) {
    event.preventDefault();
    release(event);
  } else if (taken) {
    event.preventDefault();
  }
}, true);

window.addEventListener("click", cancel, true);
window.addEventListener("auxclick", cancel, true);
window.addEventListener("contextmenu", cancel, true);

// Elsewhere the browser scrolls, which keeps its momentum and the scroll
// reports; an element that takes the wheel gets a wheel key for each line
// the browser would have scrolled.
const wheelRest = new WeakMap();

function wheelLines(element, event, delta) {
  const lh = lineHeight(element) || 16;
  if (event.deltaMode === WheelEvent.DOM_DELTA_LINE) return delta;
  if (event.deltaMode === WheelEvent.DOM_DELTA_PAGE) return delta * Math.max(1, Math.floor(element.clientHeight / lh));
  return delta / lh;
}

function wheelTurned(event) {
  const element = event.currentTarget;
  if (!(event.target instanceof Element)) return;
  const view = event.target.closest("[data-view]");
  if (view === null || takenWithin(event.target, view, "data-wheel", event) !== element) return;
  event.preventDefault();
  const rest = wheelRest.get(element) ?? { x: 0, y: 0 };
  rest.x += wheelLines(element, event, event.deltaX);
  rest.y += wheelLines(element, event, event.deltaY);
  wheelRest.set(element, rest);
  // A turn names the node the element stands for, as a grid's events
  // do, so a redraw between turns never makes its place stale.
  const grid = takenWithin(event.target, view, "data-grid", event) ?? element;
  const reference = referenceOf(event.target, view, grid);
  const place = placeFor(view, grid, event.target, event.clientX, event.clientY) ?? {};
  const extra = { modifiers: modifierNames(event), ...keymapsField(keymapsOf(event.target, view)), ...pointer(reference, event) };
  for (const [axis, less, more] of [["y", "up", "down"], ["x", "left", "right"]]) {
    while (Math.abs(rest[axis]) >= 1) {
      const step = Math.sign(rest[axis]);
      rest[axis] -= step;
      sendMouse(view, "wheel", place, { direction: step < 0 ? less : more, ...extra });
    }
  }
}

// The browser waits for the page before it scrolls wherever a wheel
// listener may cancel, so only the elements that take the wheel carry one.
function takeWheel(element) {
  if (element.hasAttribute("data-wheel")) element.addEventListener("wheel", wheelTurned, { passive: false });
  else element.removeEventListener("wheel", wheelTurned);
}

function wheelMarksArrived(records) {
  for (const record of records) {
    if (record.type === "attributes") {
      if (record.attributeName === "data-wheel") takeWheel(record.target);
      continue;
    }
    for (const node of record.addedNodes) {
      if (!(node instanceof Element)) continue;
      if (node.hasAttribute("data-wheel")) takeWheel(node);
      for (const element of node.querySelectorAll("[data-wheel]")) takeWheel(element);
    }
  }
}

eachView(stateOf);
scrollersArrived();
for (const element of document.querySelectorAll("[data-wheel]")) takeWheel(element);
