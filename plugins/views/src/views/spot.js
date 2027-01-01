import { action } from 'datastar'
import { event } from 'tuna'
import { MARKS, namesOf, marksFrom, boxOf } from 'views-marks'
import { caretName, editable, focusText } from 'views-layer'

// The marked elements from EL outwards, each once for every mark it is
// named by, so they stand in the order of the marks.
function markedFrom(el) {
  const els = []
  for (let e = el.closest(MARKS); e !== null; e = e.parentElement?.closest(MARKS) ?? null) els.push(...namesOf(e).map(() => e))
  return els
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

// The lines of the part of VIEW that X, Y is in. Rows scrolled out of one
// part lie under the other, so where rows are laid does not tell.
function linesUnder(view, x, y) {
  const foot = view.children[3]
  return foot?.slot === 'foot' && view.shadowRoot.elementFromPoint(x, y)?.closest('#foot') != null ? foot : view.children[1]
}

// A browser gives a point outside text it edits no place in that text, so
// one in the view beside the rows is asked about at their edge, and one
// past them is their end or start.
function caretUnder(target, x, y) {
  if (target !== editable()?.parentElement) return caretAt(x, y)
  const lines = linesUnder(target, x, y)
  const r = lines.getBoundingClientRect()
  if (y < r.top) return { node: lines.firstElementChild ?? lines, offset: 0 }
  const last = lines.lastElementChild ?? lines
  if (y >= r.bottom) return { node: last, offset: last.childNodes.length }
  return caretAt(Math.min(Math.max(x, r.left), r.right - 1), y)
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

// The row of the view beside Y, where a press on the strip beside the
// text is: what is under the strip is hidden, so nothing of it is named.
function rowBeside(view, lines, y) {
  let best = null
  let least = Infinity
  for (const row of lines.querySelectorAll('[data-tuna-row]')) {
    if (row.parentElement.closest(view.localName) !== view) continue
    const r = boxOf(row)
    const d = Math.max(r.top - y, y - r.bottom, 0)
    if (d <= least) [best, least] = [row, d]
  }
  return best
}

// The spot under the pointer, and its innermost marked element. A spot
// is two facts: the marks of what the pointer is over, from the innermost
// out, with the point's share of the innermost; and where the caret
// would go, the mark of the text it is in and the code points from that
// mark's start, which need not be among the first, as past the end of a
// name in a row.
export function spotUnder(target, x, y) {
  const mark = target.closest(MARKS)
  if (mark === null) return null
  const r = boxOf(mark)
  const spot = { at: marksFrom(mark), in: [share((x - r.left) / r.width), share((y - r.top) / r.height)], window: [Math.round(x), Math.round(y)] }
  if (target.shadowRoot?.elementFromPoint(x, y)?.classList.contains('strip')) {
    const row = rowBeside(target, linesUnder(target, x, y), y)
    if (row !== null) spot.caret = caretName(row, 0) ?? [row.getAttribute('data-tuna-at'), 0]
    spot.strip = true
    return { mark, spot }
  }
  // An event's place is told in whole pixels and its target is found in
  // finer ones, so the place may lie just before the target's box.
  const found = caretUnder(target, Math.min(Math.max(x, r.left), x + 1), Math.min(Math.max(y, r.top), y + 1))
  const caret = found !== null && mark.contains(found.node) ? inText(found, mark) ?? found : null
  const at = caret === null ? null : caretName(caret.node, caret.offset)
  if (at !== null) spot.caret = at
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
    const r = boxOf(el)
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

// The cell of a grid that SPOT's point is in, so a move across a grid with no
// text under it is told: neither its marks nor its caret change.
function cellOf(spot) {
  const size = /(?:^| )cells-(\d+)x(\d+)(?: |$)/.exec(spot.at[0])
  return size && [Math.floor(spot.in[0] * size[1]), Math.floor(spot.in[1] * size[2])]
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

// A touch on text the page edits natively is the browser's to place the
// caret, show the handles and open the keyboard: the selection it makes
// is told as an input of its own.
let touching = false
let held = false
window.addEventListener('pointerdown', (e) => {
  touching = e.pointerType === 'touch'
  held = false
}, { capture: true })

function acts(target, host) {
  for (let e = target; e !== null && e !== host; e = e.parentElement) {
    if (e.hasAttribute('data-click') || /(^| )k\d/.test(e.getAttribute('data-tuna-at') ?? '')) return true
  }
  return false
}

// Elsewhere a finger scrolls, and its tap comes as a mouse's press.
const fingerDrags = '[data-finger-drags]'

function natively(target) {
  if (!touching) return false
  const host = target.closest('[contenteditable]')
  if (host === null || host.contentEditable !== 'true') return false
  return !acts(target, host)
}

// The page cannot tell what no one types in, so a plugin marks it.
function typeable(target, view) {
  return !acts(target, view) && target.closest('[data-read-only]') === null
}

// WebKit gives each tap of a finger as a first click, so a tap near the
// last one and soon after it is counted here.
const tapWithin = 500
const tapApart = 24
let tapped = null

function clicksOf(e) {
  if (!touching) return e.detail
  const again = tapped !== null && e.timeStamp - tapped.at < tapWithin && Math.hypot(e.clientX - tapped.x, e.clientY - tapped.y) < tapApart
  const clicks = again ? Math.max(e.detail, tapped.clicks + 1) : e.detail
  tapped = { at: e.timeStamp, x: e.clientX, y: e.clientY, clicks }
  return clicks
}

// A finger held still is a right press. Android raises contextmenu for one and
// iOS nothing, so it is timed here for both.
const holdFor = 500
const holdApart = 8
let hold = null

function unhold() {
  if (hold !== null) clearTimeout(hold.timer)
  hold = null
}

function holdStart(e) {
  unhold()
  if (e.pointerType !== 'touch' || !e.isPrimary || !(e.target instanceof Element)) return
  if (e.target.closest('[data-finger-holds]') === null || e.target.closest(fingerDrags) !== null) return
  const { target, pointerId, clientX: x, clientY: y } = e
  hold = { pointerId, x, y, timer: setTimeout(() => {
    hold = null
    if (!target.isConnected) return
    held = true
    target.dispatchEvent(new MouseEvent('contextmenu', { bubbles: true, cancelable: true, composed: true, view: window, button: 2, clientX: x, clientY: y }))
  }, holdFor) }
}

for (const type of ['pointermove', 'pointerup', 'pointercancel'])
  window.addEventListener(type, (e) => {
    if (hold === null || e.pointerId !== hold.pointerId) return
    if (type !== 'pointermove' || Math.hypot(e.clientX - hold.x, e.clientY - hold.y) > holdApart) unhold()
  }, { capture: true, passive: true })

// A browser may make a click of a held finger's release, which would be a
// second press.
for (const type of ['mousedown', 'mouseup', 'click'])
  window.addEventListener(type, (e) => {
    if (!held || !e.isTrusted) return
    e.preventDefault()
    e.stopImmediatePropagation()
  }, { capture: true })

action({
  name: 'tunaPointer',
  apply(ctx, e) {
    if (e.type === 'pointerdown') holdStart(e)
    switch (e.type) {
      // A press being Tuna's, the browser's menu for it is not shown. A mouse's
      // right press comes as mousedown, so only a held finger's event is one here.
      case 'contextmenu': {
        e.preventDefault()
        if (e.isTrusted || !(e.target instanceof Element)) return
        const found = spotUnder(e.target, e.clientX, e.clientY)
        if (found === null) return
        const pressed = { type: 'pointer', button: 3, clicks: 1, mods: mods(e), ...found.spot }
        event({ ...pressed, action: 'down' })
        return event({ ...pressed, action: 'up' })
      }
      case 'pointerdown': {
        if (e.pointerType !== 'touch' || !e.isPrimary || press !== null || !(e.target instanceof Element) || e.target.closest(fingerDrags) === null) return
        const found = spotUnder(e.target, e.clientX, e.clientY)
        if (found === null) return
        // The browser makes no mouse press of a tap after this.
        e.preventDefault()
        press = { finger: e.pointerId, x: e.clientX, y: e.clientY, at: e.timeStamp, button: 1, mask: 1, clicks: 1, drag: false, marked: markedFrom(found.mark), told: '' }
        return event({ type: 'pointer', action: 'down', button: 1, clicks: 1, mods: mods(e), ...found.spot })
      }
      case 'pointerup':
      case 'pointercancel':
        if (press !== null && press.finger === e.pointerId) return release(e)
        return
      case 'mousedown': {
        const button = buttons[e.button]
        if (press !== null || button === undefined || !(e.target instanceof Element) || onBar(e) || natively(e.target)) return
        const found = spotUnder(e.target, e.clientX, e.clientY)
        if (found === null) return
        const { mark, spot } = found
        // iOS opens the keyboard only for a focus made while a touch is
        // handled, which the next screen's is not.
        const view = editable()?.parentElement
        if (touching && view?.contains(e.target) && !editable().contains(e.target) && typeable(e.target, view)) focusText()
        // Taking the press keeps the browser from selecting text.
        e.preventDefault()
        const clicks = clicksOf(e)
        press = { x: e.clientX, y: e.clientY, at: e.timeStamp, button, mask: masks[e.button], clicks, drag: false, marked: markedFrom(mark), told: '' }
        return event({ type: 'pointer', action: 'down', button, clicks, mods: mods(e), ...spot })
      }
      case 'mousemove': {
        const p = press
        // A throttled move arrives late, and one made before the press
        // has no button down.
        if (p === null || p.finger !== undefined || e.timeStamp <= p.at) return
        // A release outside the window sends no mouseup, so a move with
        // the button up ends the press.
        if ((e.buttons & p.mask) === 0) return release(e)
        if (!p.drag && Math.hypot(e.clientX - p.x, e.clientY - p.y) <= dragThreshold) return
        p.drag = true
        const spot = e.target instanceof Element ? spotUnder(e.target, e.clientX, e.clientY)?.spot : null
        const out = beyond(p.marked, e)
        const now = JSON.stringify([spot?.at, spot && cellOf(spot), spot?.caret, out])
        if (now === p.told) return
        p.told = now
        return event({ type: 'pointer', action: 'move', mods: mods(e), ...spot, ...out })
      }
      case 'mouseup':
        if (press !== null && press.finger === undefined && buttons[e.button] === press.button) return release(e)
        return
      case 'wheel':
        return wheel(ctx, e)
    }
  },
})
