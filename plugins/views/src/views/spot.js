import { action } from 'datastar'
import { event, report } from 'tuna'

// A spot is named by the elements the server marked, from the innermost
// outwards, and by how far into the innermost one it lies: the server
// resolves a mark from its value alone, whatever the layout. A row and a
// piece of a cut line are marks by their numbers.
const MARKS = '[data-tuna-at], [data-tuna-row], [data-tuna-piece]'

function namesOf(el) {
  const names = []
  if (el.hasAttribute('data-tuna-at')) names.push(el.getAttribute('data-tuna-at'))
  if (el.hasAttribute('data-tuna-piece')) names.push(`p${el.getAttribute('data-tuna-piece')}`)
  if (el.hasAttribute('data-tuna-row')) names.push(`r${el.getAttribute('data-tuna-row')}`)
  return names
}

function marksFrom(el) {
  const at = []
  for (let e = el.closest(MARKS); e !== null; e = e.parentElement?.closest(MARKS) ?? null) at.push(...namesOf(e))
  return at
}

// The marked elements from EL outwards, each once for every mark it is
// named by, so they stand in the order of the marks.
function markedFrom(el) {
  const els = []
  for (let e = el.closest(MARKS); e !== null; e = e.parentElement?.closest(MARKS) ?? null) els.push(...namesOf(e).map(() => e))
  return els
}

function codePoints(text) {
  let n = 0
  for (const _ of text) n++
  return n
}

const share = (x) => Math.round(x * 1e4) / 1e4

// WebKit gives an offset past the end of an empty element under the
// point.
function caretAt(x, y) {
  const within = (node, offset) =>
    ({ node, offset: Math.min(offset, node.nodeType === Node.TEXT_NODE ? node.data.length : node.childNodes.length) })
  if (typeof document.caretPositionFromPoint === 'function') {
    const caret = document.caretPositionFromPoint(x, y)
    return caret && within(caret.offsetNode, caret.offset)
  }
  const range = document.caretRangeFromPoint(x, y)
  return range && within(range.startContainer, range.startOffset)
}

// A caret is a boundary point: in text its offset counts characters, in
// an element it counts children, so a caret in an element names the end
// of the text before that boundary, or else the start of the text after.
function inText(caret, within) {
  if (caret.node.nodeType === Node.TEXT_NODE) return caret
  const boundary = document.createRange()
  boundary.setStart(caret.node, caret.offset)
  const walk = document.createTreeWalker(within, NodeFilter.SHOW_TEXT)
  let before = null
  for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) {
    if (boundary.comparePoint(t, t.data.length) > 0) return before ? { node: before, offset: before.data.length } : { node: t, offset: 0 }
    before = t
  }
  return before && { node: before, offset: before.data.length }
}

// The spot under the pointer, and its innermost marked element. A spot
// is two facts: the marks of what the pointer is over, from the innermost
// out, with the point's share of the innermost; and where the caret
// would go, the mark of the text it is in and the code points from that
// mark's start, which need not be among the first, as past the end of a
// name in a row.
function spotUnder(target, x, y) {
  const mark = target.closest(MARKS)
  if (mark === null) return null
  const r = mark.getBoundingClientRect()
  const spot = { at: marksFrom(mark), in: [share((x - r.left) / r.width), share((y - r.top) / r.height)] }
  const found = caretAt(x, y)
  const caret = found !== null && mark.contains(found.node) ? inText(found, mark) : null
  if (caret !== null) {
    const own = caret.node.parentElement.closest(MARKS)
    const range = document.createRange()
    range.selectNodeContents(own)
    range.setEnd(caret.node, caret.offset)
    spot.caret = [namesOf(own)[0], codePoints(range.toString())]
  }
  return { mark, spot }
}

function mods(e) {
  const names = []
  if (e.ctrlKey) names.push('control')
  if (e.altKey) names.push('alt')
  if (e.shiftKey) names.push('shift')
  if (e.metaKey) names.push('super')
  return names
}

// A press past the padding box of a target that scrolls is on the
// target's own scroll bar, which is the browser's. Past the padding box
// of any other target it is on the target's border, and an element laid
// out in a line has no such box. A listener on the window is told the
// host of a box that scrolls inside a shadow root, so the box is the
// first of the event's path.
function onBar(e) {
  const t = e.composedPath()[0]
  if (!(t instanceof Element) || (t.clientWidth === 0 && t.clientHeight === 0)) return false
  if (t.scrollWidth <= t.clientWidth && t.scrollHeight <= t.clientHeight) return false
  const r = t.getBoundingClientRect()
  return e.clientX >= r.left + t.clientLeft + t.clientWidth || e.clientY >= r.top + t.clientTop + t.clientHeight
}

// Which edges of each of the press's marked elements the pointer is
// beyond, in the order of the press's marks: only the server knows which
// of them is the box that scrolls.
function beyond(marked, e) {
  const out = marked.map((el) => {
    const r = el.getBoundingClientRect()
    return [e.clientX < r.left ? -1 : e.clientX > r.right ? 1 : 0, e.clientY < r.top ? -1 : e.clientY > r.bottom ? 1 : 0]
  })
  return out.some(([x, y]) => x || y) ? { out } : {}
}

// The buttons are numbered as Emacs numbers them on X: left, middle and
// right, then back and forward.
const buttons = [1, 2, 3, 8, 9]
const masks = [1, 4, 2, 8, 16]
const dragThreshold = 4
let press = null

function release(e) {
  const p = press
  press = null
  const spot = e.target instanceof Element ? spotUnder(e.target, e.clientX, e.clientY)?.spot : null
  return event({ type: 'pointer', action: 'up', button: p.button, clicks: p.clicks, mods: mods(e), ...(p.drag ? { drag: true } : {}), ...spot })
}

// The length of one of EL's own lines.
function lineOf(el) {
  const style = getComputedStyle(el)
  return parseFloat(style.lineHeight) || parseFloat(style.fontSize)
}

// What a wheel has turned over an element and not yet told, in the
// element's lines: whole steps are told, the rest waits for the next.
const turned = new WeakMap()

function wheel(ctx, e) {
  const line = lineOf(ctx.el)
  const per = e.deltaMode === 1 ? 1 : e.deltaMode === 2 ? ctx.el.clientHeight / line : 1 / line
  const was = turned.get(ctx.el) ?? [0, 0]
  const now = [was[0] + e.deltaX * per, was[1] + e.deltaY * per]
  const turn = now.map(Math.trunc)
  turned.set(ctx.el, [now[0] - turn[0], now[1] - turn[1]])
  if (turn[0] === 0 && turn[1] === 0) return
  return event({ type: 'pointer', action: 'wheel', mods: mods(e), at: marksFrom(ctx.el), turn })
}

action({
  name: 'tunaPointer',
  apply(ctx, e) {
    switch (e.type) {
      case 'mousedown': {
        const button = buttons[e.button]
        if (press !== null || button === undefined || !(e.target instanceof Element) || onBar(e)) return
        const found = spotUnder(e.target, e.clientX, e.clientY)
        if (found === null) return
        const { mark, spot } = found
        // Taking the press keeps the browser from selecting text.
        e.preventDefault()
        press = { x: e.clientX, y: e.clientY, at: e.timeStamp, button, mask: masks[e.button], clicks: e.detail, drag: false, marked: markedFrom(mark), told: '' }
        return event({ type: 'pointer', action: 'down', button, clicks: e.detail, mods: mods(e), ...spot })
      }
      case 'mousemove': {
        const p = press
        // A throttled move arrives late, and one made before the press
        // has no button down.
        if (p === null || e.timeStamp <= p.at) return
        // A release outside the window sends no mouseup, so a move with
        // the button up ends the press.
        if ((e.buttons & p.mask) === 0) return release(e)
        if (!p.drag && Math.hypot(e.clientX - p.x, e.clientY - p.y) <= dragThreshold) return
        p.drag = true
        const spot = e.target instanceof Element ? spotUnder(e.target, e.clientX, e.clientY)?.spot : null
        const out = beyond(p.marked, e)
        const now = JSON.stringify([spot?.at, spot?.caret, out])
        if (now === p.told) return
        p.told = now
        return event({ type: 'pointer', action: 'move', mods: mods(e), ...spot, ...out })
      }
      case 'mouseup':
        if (press !== null && buttons[e.button] === press.button) return release(e)
        return
      case 'wheel':
        return wheel(ctx, e)
    }
  },
})

// A spot the server names. It is found from the boxes of laid-out text
// and never by asking what is under a point, since something drawn over
// the text, such as a popup, would answer instead.

const clientBox = (el) => {
  const r = el.getBoundingClientRect()
  return { left: r.left + el.clientLeft, top: r.top + el.clientTop, width: el.clientWidth, height: el.clientHeight }
}

// The marks in BOX that hold no other mark: the units a spot is counted in.
const leavesIn = (box) => [...box.querySelectorAll(MARKS)].filter((el) => el.querySelector(MARKS) === null)

const middle = (line) => (line.top + line.bottom) / 2

// The lines of laid-out text in EL, top to bottom: each the union of the
// boxes whose middles lie in it. The boxes are sorted first: a browser
// lists an element's boxes and then its text's, so they do not come in
// the order they are laid. An element with nothing laid out in it is one
// line, its own box.
function linesOf(el) {
  const range = document.createRange()
  range.selectNodeContents(el)
  const lines = []
  for (const r of [...range.getClientRects()].sort((a, b) => middle(a) - middle(b))) {
    const last = lines[lines.length - 1]
    if (last && middle(r) < last.bottom) {
      last.bottom = Math.max(last.bottom, r.bottom)
      last.left = Math.min(last.left, r.left)
      last.right = Math.max(last.right, r.right)
    } else {
      lines.push({ el, top: r.top, bottom: r.bottom, left: r.left, right: r.right })
    }
  }
  if (lines.length === 0) {
    const r = el.getBoundingClientRect()
    lines.push({ el, top: r.top, bottom: r.bottom, left: r.left, right: r.right })
  }
  return lines
}

const away = (x, lo, hi) => (x < lo ? lo - x : x > hi ? x - hi : 0)

// The code points from EL's start to the caret nearest X on the line of
// laid-out text around Y. Single characters' boxes are in reading order,
// so the first character not before the point is found by halving. A
// caret past the last character of a line that wraps would show on the
// next line, so it stays before that character.
function countAt(el, x, y) {
  const texts = []
  let total = 0
  const walk = document.createTreeWalker(el, NodeFilter.SHOW_TEXT)
  for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) {
    texts.push([t, total])
    total += t.data.length
  }
  if (total === 0) return undefined
  const range = document.createRange()
  const boxAt = (k) => {
    let i = texts.length - 1
    while (texts[i][1] > k) i--
    range.setStart(texts[i][0], k - texts[i][1])
    range.setEnd(texts[i][0], k - texts[i][1] + 1)
    return range.getClientRects()[0]
  }
  // A character with no box, such as a space that a line break took,
  // lies where the next one with a box does.
  const boxFrom = (k) => {
    for (; k < total; k++) {
      const r = boxAt(k)
      if (r !== undefined) return r
    }
    return null
  }
  const before = (r) => r !== null && (r.bottom <= y || (r.top <= y && (r.left + r.right) / 2 <= x))
  let lo = 0
  let hi = total
  while (lo < hi) {
    const mid = (lo + hi) >> 1
    if (before(boxFrom(mid))) lo = mid + 1
    else hi = mid
  }
  const next = boxFrom(lo)
  if (lo > 0 && next !== null && next.top > y) lo--
  let count = 0
  for (const [t, base] of texts) {
    if (base >= lo) break
    count += codePoints(t.data.slice(0, lo - base))
  }
  return count
}

// The line N lines of laid-out text below the one REF is on, or above
// for a negative N, among the units of BOX in order; and the unit on that
// line nearest X. Units side by side on one line, as the pieces of a
// line cut across, are one line.
function lineFrom(box, ref, n, x) {
  const leaves = leavesIn(box)
  let k = leaves.findIndex((el) => el.contains(ref))
  if (k < 0) return null
  const r = ref.getClientRects()[0] ?? ref.getBoundingClientRect()
  let lines = linesOf(leaves[k])
  let i = Math.max(0, lines.findIndex((l) => (r.top + r.bottom) / 2 < l.bottom))
  const step = (way) => {
    i += way
    while (i < 0 || i >= lines.length) {
      k += way
      if (k < 0 || k >= leaves.length) return null
      lines = linesOf(leaves[k])
      i = way > 0 ? 0 : lines.length - 1
    }
    return lines[i]
  }
  const beside = (a, b) => middle(a) >= b.top && middle(a) < b.bottom
  const way = Math.sign(n) || 1
  let line = lines[i]
  for (let left = Math.abs(n); left > 0; ) {
    const next = step(way)
    if (next === null) return line
    if (beside(next, line)) continue
    line = next
    left--
  }
  let best = line
  const at = x ?? r.left
  for (let next = step(way); next !== null && beside(next, line); next = step(way)) {
    if (away(at, next.left, next.right) < away(at, best.left, best.right)) best = next
  }
  return best
}

// The line of BOX's units nearest the point X, Y. A point as near two
// lines is on the lower, as a point on the edge between two boxes is in
// the lower one.
function lineNear(box, x, y) {
  let best = null
  let least = Infinity
  for (const leaf of leavesIn(box)) {
    for (const r of leaf.getClientRects()) {
      const d = away(y, r.top, r.bottom) * 1e6 + away(x, r.left, r.right)
      if (d <= least) [best, least] = [leaf, d]
    }
  }
  if (best === null) return null
  return linesOf(best).reduce((a, b) => (away(y, b.top, b.bottom) <= away(y, a.top, a.bottom) ? b : a))
}

// A computed length is a number of pixels. Any other text is none: a
// property not registered as a length keeps what was written, and "1lh"
// read as a number would be a line one pixel long.
function pixels(text) {
  const m = /^(\d+(?:\.\d+)?)px$/.exec(text.trim())
  return m !== null && Number(m[1]) > 0 ? Number(m[1]) : null
}

// FROM names an element. With LINE the spot is that many lines of
// laid-out text from the element's own, at X: a share of the width of
// the box IN, "start", "end", or by default where the element is. With
// AT the element is a box and the spot is on the line at its start,
// centre or end, inside its scroll padding, OFF lines inward, each as
// long as the box's property UNIT says: a box whose line height is
// "normal" has no length to read there. The box's marks are its own;
// its edges and scroll padding are those of the element that scrolls
// in its shadow root, and a box with none has no spot to name.
function probe({ from, line, x, at, off, unit, in: within }) {
  const ref = document.getElementById(from)
  const box = line === undefined ? ref : document.getElementById(within)
  const scroller = box?.shadowRoot?.getElementById('scroller') ?? null
  if (ref === null || scroller === null) return {}
  const b = clientBox(scroller)
  // A line's start and end are its own, wherever the box is scrolled to.
  const px = x === 'start' ? -Infinity : x === 'end' ? Infinity : x === undefined ? undefined : b.left + x * b.width
  let found
  if (line !== undefined) {
    found = lineFrom(box, ref, line, px)
  } else {
    const style = getComputedStyle(scroller)
    const length = pixels(style.getPropertyValue(unit))
    if (length === null) return {}
    const top = b.top + (parseFloat(style.scrollPaddingTop) || 0)
    const bottom = b.top + b.height - (parseFloat(style.scrollPaddingBottom) || 0)
    const inward = ((off ?? 0) + 0.5) * length
    const y = at === 'end' ? bottom - inward : at === 'center' ? (top + bottom) / 2 + (off ?? 0) * length : top + inward
    found = lineNear(box, Math.min(Math.max(px ?? b.left, b.left), b.left + b.width), y)
  }
  if (found === null) return {}
  const used = px ?? (ref.getClientRects()[0] ?? ref.getBoundingClientRect()).left
  const count = countAt(found.el, used, middle(found))
  return { at: marksFrom(found.el), ...(count === undefined ? {} : { count }), x: x ?? share((used - b.left) / b.width) }
}

// The spot is read in the frame after its screen, when the screen's
// other instructions have been carried out.
action({
  name: 'tunaProbe',
  apply(ctx, args) {
    requestAnimationFrame(() => report({ type: 'probe', q: args.q, ...probe(args) }))
  },
})
