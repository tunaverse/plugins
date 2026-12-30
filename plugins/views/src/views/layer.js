import { caretOf, codePoints } from 'views-marks'
import { landing, placeOf, read, unitsBefore } from 'views-rows'
import { previews } from 'views-previews'

let host = null
let confirmedState = null
// The inputs posted and not yet ended, oldest first: each its number N,
// its ITEM, its NAMES as Tuna will read them, SPAN where the two are the
// ends of an edit's range, HIDDEN once a screen no longer says how its
// names moved, and its STEP.
let pending = []
// What the page shows that no screen has confirmed, one step per input
// shown: its EDIT, or null, in positions as shown before it, the CURSOR
// shown after it, and the RECORDS of the changes to the rows that made
// it.
let steps = []
let written = []
// The elements an edit's text broke off keep the marks of what they were
// copied from, so where each starts is kept here: as shown once the edit
// at AFTER - 1 is written.
let made = new WeakMap()
// An end a screen placed also keeps its position, which names it where
// the page's text cannot, as at the edge of the rows held.
let shown = null
let composing = null
let reverted = false
// Undefined, as the screen a page comes with has no count and is taken too.
let count
let browserWrite = null
let preview = null
let drag = null
let lastPosted = 0
// Each pending key is shown again at each screen. A drag's moves before
// the last to name a place, which are PASSED, show nothing, and a drag
// over a slow connection has many.
const mostPending = 64
const counts = (entry) => entry.passed !== true
// A change the browser makes is told to the observer before the event
// that ends its write, so the observer keeps what it is told.
const changes = []
const observer = new MutationObserver((records) => { changes.push(...records) })
const taken = () => changes.splice(0).concat(observer.takeRecords())
const observed = { characterData: true, characterDataOldValue: true, childList: true, subtree: true }
// Every live range is moved on each change to the page until it is
// collected, so the layer keeps one.
const scratch = document.createRange()
const highlightName = 'views-provisional'

const viewMark = () => host?.parentElement.getAttribute('data-tuna-at') ?? null
const foreign = (el) => el.localName === 'tuna-scroller'
const same = (a, b) => a.node === b.node && a.offset === b.offset
const markOf = (node) => (node.nodeType === Node.TEXT_NODE ? node.parentElement : node)?.closest('[data-tuna-at]') ?? null

export const editable = () => host
export const isMade = (el) => made.has(el)

// Text put in where MARK starts goes at the end of the text before it, so
// the mark starts after that text unless the text went inside it.
function forward(pos, k, mark) {
  for (let i = k; i < written.length; i++) {
    const e = written[i]
    if (e.to < pos) pos += e.length - (e.to - e.from)
    else if (e.from < pos) pos = e.from + e.length
    else if (e.from === pos && e.length > 0 && mark !== undefined && !mark.contains(e.node)) pos += e.length
  }
  return pos
}

function shownStart(mark, at) {
  const m = made.get(mark)
  return m === undefined ? forward(at, 0, mark) : forward(m.at, m.after, mark)
}

// Where the mark of an element names a position, as shown: the tie at
// an insertion is for where an element starts, not where it ends.
const shownAt = (at, el) => (at === placeOf(el).at ? shownStart(el, at) : forward(at, 0))

function shownPosition(point) {
  const p = inText(point.node, point.offset)
  if (p === null) return null
  const el = p.node.nodeType === Node.TEXT_NODE ? p.node.parentElement : p.node
  if (!host.contains(el) || el.closest('[contenteditable="false"]') !== null) return null
  const mark = markOf(el)
  const place = mark === null ? null : placeOf(mark)
  if (place === null || place.token || place.per !== 1) return null
  const counted = caretOf(p.node, p.offset)
  return counted === null ? null : shownStart(mark, place.at) + counted[1]
}

function inText(node, offset) {
  if (node.nodeType === Node.TEXT_NODE) return { node, offset }
  const after = node.childNodes[offset]
  const before = node.childNodes[offset - 1]
  if (after?.nodeType === Node.TEXT_NODE) return { node: after, offset: 0 }
  if (before?.nodeType === Node.TEXT_NODE) return { node: before, offset: before.data.length }
  if (node.closest('[data-tuna-at]') !== null && host.contains(node) && node !== host) return { node, offset }
  const first = after instanceof Element ? (after.matches('[data-tuna-at]') ? after : after.querySelector('[data-tuna-at]')) : null
  return first === null ? null : { node: first, offset: 0 }
}

// Where the page took text out for a pending input are two places to
// Tuna, and the one named leaves that text out of a range, were Tuna not
// to take it out after all: the far one for a place that starts a range
// or stands alone, the near one for the END of a range. The place after
// text it put in is likewise the far one, which Tuna moves past whatever
// it puts in there itself.
function named(pos, end) {
  for (let k = written.length - 1; k >= 0; k--) {
    const e = written[k]
    const removed = e.to - e.from
    if (pos < e.from) continue
    const after = pos === e.from + e.length
    if (e.length > 0 && (end ? pos <= e.from + e.length : pos < e.from + e.length)) return [e.n, pos - e.from, e.text]
    pos = after ? (end ? e.from : e.from + removed) : pos - e.length + removed
  }
  return [`t${pos}`, 0]
}

// A range that holds text the page took out for a pending input would
// take that text in too, were Tuna not to take it out.
const holdsTakenOut = (from, to) =>
  written.some((e, k) => e.to > e.from && from < forward(e.from, k + 1) && forward(e.from + e.length, k + 1) < to)

function placedName(point) {
  const end = shown?.find((e) => e.pos !== undefined && same(point, e))
  return end === undefined ? undefined : [`t${end.pos}`, 0]
}

export function rangeNames(a, z) {
  const [from, to] = [shownPosition(a), shownPosition(z)]
  const [p, q] = [placedName(a), placedName(z)]
  if ((from !== null && from === to) || same(a, z)) {
    const one = p ?? (from === null ? null : named(from, false))
    return { names: [one, one], from, to: from }
  }
  if (from !== null && to !== null && holdsTakenOut(from, to)) return { names: [null, null], from, to }
  return { names: [p ?? (from === null ? null : named(from, false)), q ?? (to === null ? null : named(to, true))], from, to }
}

export const pointName = (point) => rangeNames(point, point).names[0]

export function caretName(node, offset) {
  if (written.length === 0 || host === null || !host.contains(node)) return caretOf(node, offset)
  const pos = shownPosition({ node, offset })
  return pos === null ? null : named(pos, false)
}

// A node drawn in a line is not closed: the text marked inside it is text
// like any, and what it holds unmarked has no positions to count.
function closed(el) {
  const place = placeOf(el)
  return el.getAttribute('contenteditable') === 'false' || el.matches('.datum') || (place !== null && !place.token && place.per !== 1)
}

// An empty place for text, such as a prompt's field before anything is
// typed: the caret goes in it, though it holds no text node. What a popup
// is placed by may stand there and takes no room.
function vacant(el) {
  const place = [...el.childNodes].every((n) => n.className === 'view-anchor') ? placeOf(el) : null
  return place !== null && !place.token && place.per === 1
}

function leavesOf(el, into = []) {
  for (const n of el.childNodes) {
    if (n.nodeType === Node.TEXT_NODE) {
      const mark = markOf(n)
      if (mark !== null && placeOf(mark)?.token === false) into.push(n)
    } else if (n.nodeType === Node.ELEMENT_NODE && n.localName !== 'br') (closed(n) || vacant(n) ? into.push(n) : leavesOf(n, into))
  }
  return into
}

// A stand-in in the line leaves out what is drawn past it, and a view
// drawn inside this one holds lines of its own.
function lineAt(pos) {
  let found = null
  for (const el of host.querySelectorAll('.line')) {
    const place = el.parentElement.closest('tuna-scroller') === host.parentElement ? placeOf(el) : null
    if (place === null) continue
    const start = shownStart(el, place.at)
    if (start > pos) break
    found = { line: el, place, start, parts: [] }
  }
  if (found === null || found.place.per !== 1 || found.place.token) return null
  for (const node of leavesOf(found.line)) {
    const last = found.parts[found.parts.length - 1]?.end ?? found.start
    if (node.nodeType === Node.TEXT_NODE) {
      const mark = markOf(node)
      const start = shownStart(mark, placeOf(mark).at) + caretOf(node, 0)[1]
      found.parts.push({ node, start, end: start + codePoints(node.data) })
    } else if (vacant(node)) {
      const start = shownStart(node, placeOf(node).at)
      found.parts.push({ node, start, end: start })
    } else if (node.hasAttribute('data-tuna-count')) {
      return null
    } else {
      const place = placeOf(node)
      const start = place === null ? last : shownStart(node, place.at)
      const width = place !== null && node.hasAttribute('data-to') ? +node.getAttribute('data-to') - place.at : 0
      found.parts.push({ node, start, end: start + width, closed: true })
    }
  }
  found.end = found.parts.reduce((end, p) => Math.max(end, p.end), found.start)
  return pos <= found.end ? found : null
}

function blockOf(node, line) {
  let el = node.nodeType === Node.TEXT_NODE ? node.parentElement : node
  while (el !== line && /^(inline|contents|ruby)/.test(getComputedStyle(el).display)) el = el.parentElement
  return el
}

// Inside an element closed to editing, a browser would put typed text at
// the rows' start. Of two texts that meet at POS the place is in the
// first, as a browser has it, but where they lie in boxes of their own,
// as the cells of a table do: there the caret shows in the second.
function pointAt(pos) {
  const at = lineAt(pos)
  if (at === null) return null
  const texts = at.parts.filter((p) => !p.closed && p.start <= pos && pos <= p.end)
  const text = texts.length < 2 ? texts[0] : texts.find((p) => blockOf(p.node, at.line) === blockOf(texts[texts.length - 1].node, at.line))
  if (text !== undefined) return { node: text.node, offset: text.start === text.end ? 0 : unitsBefore(text.node.data, pos - text.start), line: at.line }
  if (at.parts.some((p) => p.start < pos && pos < p.end)) return null
  const before = at.parts.findLast((p) => p.end === pos)
  if (before !== undefined) return { node: before.node.parentElement, offset: [...before.node.parentElement.childNodes].indexOf(before.node) + 1, line: at.line }
  return pos === at.start ? { node: at.line, offset: 0, line: at.line } : null
}

// A line with no text is drawn with a break in it, as the server draws
// an empty line, or it would have no height.
function filled(line) {
  if (line.querySelector('br') !== null) return
  if (leavesOf(line).every((n) => (n.nodeType === Node.TEXT_NODE ? n.data === '' : !n.hasAttribute('data-to')))) line.append(document.createElement('br'))
}

function replace(n, e) {
  const a = pointAt(e.from)
  const z = e.to === e.from ? a : pointAt(e.to)
  if (a === null || z === null) return false
  scratch.setStart(a.node, a.offset)
  scratch.setEnd(z.node, z.offset)
  scratch.deleteContents()
  if (z.line !== a.line) {
    a.line.append(...z.line.childNodes)
    z.line.remove()
  }
  written.push({ n, from: e.from, to: e.to, text: e.text, length: codePoints(e.text), node: a.node })
  const copies = []
  // A range across lines collapses between them, so the text goes where
  // its start was.
  let [line, node, offset] = [a.line, a.node, a.offset]
  let pos = e.from
  e.text.split('\n').forEach((part, i) => {
    if (i > 0) {
      scratch.setStart(node, offset)
      scratch.setEnd(line, line.childNodes.length)
      // Taking out the rest of the line copies each element around its
      // start; a copy starts where the text put in ends.
      let depth = 0
      for (let el = node.nodeType === Node.TEXT_NODE ? node.parentElement : node; el !== line; el = el.parentElement) depth++
      const next = line.cloneNode(false)
      next.removeAttribute('id')
      next.append(scratch.extractContents())
      for (let el = next.firstChild, d = 0; d < depth; el = el.firstChild, d++) {
        el.removeAttribute('id')
        copies.push(el)
      }
      line.after(next)
      filled(line)
      made.set(next, { at: ++pos, after: written.length })
      ;[line, node, offset] = [next, next, 0]
    }
    if (part === '') return
    if (node.nodeType === Node.TEXT_NODE) {
      node.insertData(offset, part)
    } else {
      const t = document.createTextNode(part)
      node.insertBefore(t, node.childNodes[offset] ?? null)
      ;[node, offset] = [t, 0]
    }
    offset += part.length
    pos += codePoints(part)
  })
  for (const el of copies) made.set(el, { at: pos, after: written.length })
  filled(line)
  return true
}

function invert(records) {
  for (let i = records.length - 1; i >= 0; i--) {
    const r = records[i]
    if (r.type === 'characterData') {
      r.target.data = r.oldValue
    } else {
      for (const node of r.addedNodes) node.remove()
      for (const node of r.removedNodes) r.target.insertBefore(node, r.nextSibling)
    }
  }
}

function apply(step) {
  taken()
  const ok = step.edit === null || replace(step.n, step.edit)
  step.records = taken()
  return ok
}

function undo() {
  taken()
  for (let i = steps.length - 1; i >= 0; i--) invert(steps[i].records)
  taken()
  written = []
}

function redo() {
  for (const step of steps) apply(step)
}

function quietly(fn) {
  const run = (el) => (el === null ? fn() : el.quietly(() => run(el.parentElement?.closest('tuna-scroller') ?? null)))
  return run(host?.parentElement ?? null)
}

function highlight() {
  if (globalThis.CSS?.highlights === undefined) return
  const ranges = []
  written.forEach((e, k) => {
    if (e.length === 0) return
    const a = pointAt(forward(e.from, k + 1))
    const z = pointAt(forward(e.from + e.length, k + 1))
    if (a === null || z === null || same(a, z)) return
    ranges.push(new StaticRange({ startContainer: a.node, startOffset: a.offset, endContainer: z.node, endOffset: z.offset }))
  })
  // The region's highlight may take back the colour of one it ties with.
  if (ranges.length > 0) CSS.highlights.set(highlightName, Object.assign(new Highlight(...ranges), { priority: 1 }))
  else CSS.highlights.delete(highlightName)
}

// With previews off, what keys and presses move is followed for what
// later ones tell, and not drawn.
const drawnCursor = () => steps.findLast((step) => step.unseen !== true)?.cursor ?? null

function selectCursor() {
  const s = document.getSelection()
  const c = drawnCursor()
  if (s === null || document.activeElement !== host || c === null) return
  const at = pointAt(c.point)
  if (at === null) return
  const tail = c.mark === null ? at : pointAt(c.mark) ?? at
  s.setBaseAndExtent(tail.node, tail.offset, at.node, at.offset)
  shown = [{ node: tail.node, offset: tail.offset }, { node: at.node, offset: at.offset }]
}

function shownSteps() {
  highlight()
  selectCursor()
  host.parentElement.paint()
}

// Not while an input method composes: undoing what it wrote would end it.
export function confirmed(fn) {
  if (reverted || written.length === 0 || composing !== null) return fn()
  quietly(undo)
  reverted = true
  try {
    return fn()
  } finally {
    quietly(redo)
    reverted = false
    // The region's ranges over the text taken out have collapsed.
    shownSteps()
  }
}

export function displayed(element) {
  const cursor = drawnCursor()
  if (reverted || cursor === null || element !== host?.parentElement) return null
  return { cursor, shift: written.length === 0 ? undefined : shownAt }
}

export const selectionShown = (ends) => ends !== null && shown !== null && same(ends[0], shown[0]) && same(ends[1], shown[1])
export const selectionTold = (ends) => {
  shown = ends.map((end) => shown?.find((was) => was.pos !== undefined && same(was, end)) ?? end)
}
// Where the text shows no selection, the browser gives a focused one a
// caret at its start, which is no place the user chose.
export function focusText() {
  host.focus({ preventScroll: true })
  const s = document.getSelection()
  if (shown === null && s !== null && s.rangeCount > 0) {
    selectionTold([{ node: s.anchorNode, offset: s.anchorOffset }, { node: s.focusNode, offset: s.focusOffset }])
  }
}
// iOS opens a keyboard the user has closed at the next focus of text,
// whoever makes it, so a screen gives none until the user has.
let left = false
export function leaveText() {
  left = true
  document.activeElement?.blur()
}
window.addEventListener('focusin', () => { left = false })

export const quiet = () => reverted || count === null || composing !== null

// A view closed while an input method composes in it tells of no end.
function composes() {
  if (composing?.isConnected === false) composing = null
  return composing !== null
}

export function compose(scroller) {
  composing = scroller
}

export function readWrite(from, caret) {
  const records = taken()
  const a = pointAt(from)
  const before = caret.node.childNodes[caret.offset - 1]
  const c = caret.node.nodeType === Node.TEXT_NODE ? caret : before?.nodeType === Node.TEXT_NODE ? { node: before, offset: before.data.length } : null
  if (a === null || c === null) return { records, text: null }
  scratch.setStart(a.node, a.offset)
  scratch.setEnd(c.node, c.offset)
  const text = scratch.toString()
  scratch.collapse(true)
  return { records, text, node: c.node }
}

export const startWrite = () => taken()

export function undoWrite(records) {
  quietly(() => invert(records))
  taken()
}

export function wrote(w, fn) {
  browserWrite = w
  try {
    fn()
  } finally {
    browserWrite = null
  }
}

// As Tuna follows it: the END of an edit's range keeps to the text before
// it, any other place, a selection's ends among them, to the text after
// it. EDITS are [start, removed, inserted].
function follow(p, edits, end) {
  for (const [s, removed, inserted] of edits) {
    if (end ? p <= s : p < s) continue
    if (end ? p <= s + removed : p < s + removed) return null
    p += inserted - removed
  }
  return p
}

const writtenEdits = (k) => written.slice(k).map((e) => [e.from, e.to - e.from, e.length])

function shownEnd(name, end) {
  if (name === null) return null
  if (name.pos !== undefined) return follow(name.pos, writtenEdits(0), end)
  const k = written.findIndex((e) => e.n === name.n)
  if (k < 0 || written.findIndex((e, i) => i > k && e.n === name.n) >= 0 || written[k].text !== name.text) return null
  return follow(written[k].from + name.off, writtenEdits(k + 1), end)
}

function heldName(name) {
  if (!Array.isArray(name)) return null
  if (typeof name[0] === 'string' && /^t\d+$/.test(name[0])) return { pos: Number(name[0].slice(1)) + name[1], version: confirmedState.version }
  // Tuna reads a place on what a node draws beside its text as the start
  // of that text, and one on a node with no text as before the node.
  // A token's mark may go on with words naming its keymaps.
  const token = typeof name[0] === 'string' ? /^n(\d+)(?= |$)/.exec(name[0]) : null
  const node = token === null ? null : host.querySelector(`[data-tuna-at="${name[0]}"][data-to]`)
  if (node !== null) {
    const { at } = placeOf(node)
    return { pos: +node.getAttribute('data-to') > at + 1 ? at + 1 : at, version: confirmedState.version }
  }
  if (token !== null) return { pos: Number(token[1]), version: confirmedState.version }
  if (Number.isInteger(name[0])) return { n: name[0], off: name[1], text: name[2] }
  return null
}

function moveNames(moved, told, version) {
  const follows = (from, end, after) => follow(from, moved.filter((e) => e[0] > after).map((e) => [e[1], e[2], e[3]]), end)
  for (const entry of pending) {
    if (entry.names === undefined || entry.hidden) continue
    if (moved === null) {
      entry.hidden = true
      continue
    }
    const one = (name, end) => {
      if (name === null) return null
      if (name.pos !== undefined) {
        const p = follows(name.pos, end, name.version)
        return p === null ? null : { pos: p, version }
      }
      if (!ended(told, name.n)) return name
      const tagged = moved.filter((e) => e[4] === name.n)
      if (tagged.length !== 1 || tagged[0][5] !== name.text) return null
      const p = follows(tagged[0][1] + name.off, end, tagged[0][0])
      return p === null ? null : { pos: p, version }
    }
    entry.names = [one(entry.names[0], false), one(entry.names[1], entry.span)]
  }
}

function stepOf(entry) {
  const item = entry.item
  if (entry.hidden || entry.names === undefined) return null
  // Tuna puts text typed at a place that has gone where point is.
  if (entry.typed && entry.names[0] === null) {
    const at = cursorNow()?.point
    return at === undefined ? null : edited(entry.n, { from: at, to: at, text: item.text })
  }
  const from = shownEnd(entry.names[0], false)
  const to = shownEnd(entry.names[1], entry.span)
  if (from === null || to === null) return null
  if (item.type === 'select') {
    return { n: entry.n, edit: null, cursor: { ...typed(to), mark: from === to ? null : from, temporary: from !== to } }
  }
  if (from > to || typeof item.text !== 'string') return null
  return edited(entry.n, { from, to, text: item.text })
}

const typed = (point) => ({ point, side: 1, mark: null, goal: null, temporary: false, kept: null })

const edited = (n, edit) => ({ n, edit, cursor: typed(edit.from + codePoints(edit.text)) })

const cursorNow = () => (steps.length > 0 ? steps[steps.length - 1].cursor : screenCursor())

function screenCursor() {
  if (confirmedState === null || !Number.isInteger(confirmedState.point)) return null
  const c = preview?.cursor ?? { ...confirmedState, mark: confirmedState.mark === confirmedState.point ? null : confirmedState.mark }
  return { point: c.point, side: c.side === -1 ? -1 : 1, mark: Number.isInteger(c.mark) ? c.mark : null,
           goal: Number.isFinite(c.goal) ? c.goal : null, temporary: c.temporary === true, kept: Number.isInteger(c.kept) ? c.kept : null }
}

function keyName(item, without) {
  const mods = item.modifiers ?? item.mods ?? []
  const key = item.type === 'pointer' ? `<down-mouse-${item.button}>` : item.key
  if (mods.includes('alt-graph')) return key
  return (mods.includes('control') ? 'C-' : '')
    + (mods.some((m) => m === 'alt' || m === 'left-option' || m === 'right-option') ? 'M-' : '')
    + (mods.includes('shift') && codePoints(key) !== 1 && !without ? 'S-' : '')
    + (mods.includes('super') ? 's-' : '')
    + key
}

// As in Emacs, a key bound to nothing with Shift is the key without it,
// and moves the region's end.
function callOf(name, without) {
  const keys = preview.keys ?? {}
  const kindOf = (k) => (Object.hasOwn(keys, k) ? keys[k]
    : codePoints(k) === 1 && k !== ' ' && !/\p{Cc}/u.test(k) ? keys['<printing-char>'] ?? null : undefined)
  const kind = kindOf(name)
  if (kind !== undefined || !name.includes('S-')) return kind == null ? null : { kind, extend: false }
  const other = kindOf(without)
  return other == null ? null : { kind: other, extend: true }
}

function textIn(at, from, to) {
  let text = ''
  for (const p of at.parts) {
    if (p.end <= from || p.start >= to) continue
    if (p.closed) return null
    if (p.start === p.end) continue
    text += p.node.data.slice(unitsBefore(p.node.data, Math.max(from, p.start) - p.start), unitsBefore(p.node.data, Math.min(to, p.end) - p.start))
  }
  return text
}

function textAsShown(from, to) {
  let text = ''
  for (let pos = from; ; ) {
    const at = lineAt(pos)
    if (at === null) return null
    const part = textIn(at, pos, Math.min(to, at.end))
    if (part === null) return null
    text += part
    if (to <= at.end) return text
    text += '\n'
    pos = at.end + 1
    if (lineAt(pos)?.start !== pos) return null
  }
}

const graphemes = new Intl.Segmenter(undefined, { granularity: 'grapheme' })

function rowsAsShown() {
  let reader = null
  const r = () => (reader ??= read([host], host.getBoundingClientRect().left, foreign, written.length === 0 ? undefined : shownAt))
  const position = (pos) => Number.isInteger(pos)
  // Past the rows edited lie the foot's, or before the foot's the others.
  const beside = (way) => (host.slot === 'foot' ? way < 0 : way > 0 && host.parentElement.children[3]?.slot === 'foot')
  const more = (way) => beside(way) || Number((way > 0 ? host.nextElementSibling : host.previousElementSibling)?.getAttribute('data-tuna-count')) > 0
  return {
    more,
    text: (from, to) => (position(from) && position(to) && from <= to ? textAsShown(from, to) : null),
    cluster(pos, way) {
      const at = position(pos) ? lineAt(pos) : null
      if (at === null) return null
      const edges = at.parts.filter((p) => p.closed && p.end > p.start)
      const text = way < 0 ? textIn(at, Math.max(at.start, ...edges.filter((p) => p.end <= pos).map((p) => p.end)), pos)
        : textIn(at, pos, Math.min(at.end, ...edges.filter((p) => p.start >= pos).map((p) => p.start)))
      if (text === null) return null
      const parts = [...graphemes.segment(text)]
      return (way < 0 ? parts[parts.length - 1] : parts[0])?.segment ?? textAsShown(way < 0 ? pos - 1 : pos, way < 0 ? pos : pos + 1)
    },
    word: (pos, way, words) => (position(pos) && (way === 1 || way === -1) ? r().word(pos, way, typeof words === 'string' ? words : '', beside(way)) : null),
    landing(pos, side, goal, count) {
      const part = { el: host, reader: r(), before: more(-1), after: more(1) }
      const found = position(pos) && position(count) && count !== 0 ? landing([part], [pos, side, goal], count, foreign) : null
      return found?.state === 'ok' ? { point: found.pos, side: found.side, goal: Math.round(found.x * 64) / 64, count } : null
    },
    adjacent: (pos, way) => (position(pos) ? r().adjacent(pos, way) : null),
    line: (pos) => (position(pos) ? r().line(pos) : null),
    beside: (pos, way) => (position(pos) ? r().beside(pos, way, more(way)) : null),
    element: (pos) => (position(pos) ? r().caret(pos, 1)?.el ?? null : null),
    start: (el) => (el instanceof Element && host.contains(el) ? r().start(el) : null),
    stop: (pos) => (position(pos) ? r().stop(pos) : null),
    laid: (pos, side) => position(pos) && r().caret(pos, side) !== null,
  }
}

const isEdit = (r) => Number.isInteger(r?.from) && Number.isInteger(r.to) && r.from <= r.to && typeof r.text === 'string'
const isMove = (r) => Number.isInteger(r?.point) && (r.side === 1 || r.side === -1) && (r.goal == null || Number.isFinite(r.goal)) && (r.mark ?? null) === null

const lists = '[role="list"], [role="tree"], ul, ol'
const isCurrent = (r) => r?.current instanceof Element && r.current.parentElement?.closest(lists) != null

const marksOf = (item) => (Array.isArray(item.at) ? item.at.flatMap((m) => String(m).split(' ')) : [])

function inView(item) {
  const view = (mark) => mark?.replace(/\d+$/, '')
  return view(marksOf(item).find((w) => /^v\d/.test(w))) === view(viewMark())
}

// A press on what a keymap or a click claims runs their binding, not what
// the screen's map says a press runs.
function hitOf(entry) {
  if (entry.names?.[0] == null || !inView(entry.item) || marksOf(entry.item).some((w) => /^k\d/.test(w))) return null
  const hit = shownEnd(entry.names[0], false)
  const claim = host.querySelector(`[data-tuna-at="${CSS.escape(String(entry.item.at[0]))}"]`)?.closest('[data-click]')
  return hit === null || pointAt(hit) === null || host.contains(claim) ? null : hit
}

// With no caret, as over a gutter's cell, Tuna takes the place the marks
// name.
function markedPlace(item) {
  const marks = marksOf(item)
  const word = marks.slice(0, Math.max(0, marks.findIndex((w) => /^v\d/.test(w)))).find((w) => /^[tn]\d/.test(w))
  return word === undefined ? undefined : [word, 0]
}

function dragStep(entry, from) {
  const [item, anchor] = [entry.item, drag]
  if (anchor === null || (item.action !== 'move' && item.action !== 'up')) return null
  // Tuna leaves the region as it is for a place in no text of the view.
  const unplaced = entry.names === undefined || !inView(item)
  entry.passed ||= item.action === 'move' && unplaced
  if (entry.passed || unplaced || (item.action === 'up' && item.drag !== true)) return { n: entry.n, edit: null, cursor: from }
  const rows = rowsAsShown()
  const hit = rows.stop(shownEnd(entry.names[0], false))
  const selecting = hit !== anchor || (item.action === 'move' && from.mark !== null)
  if (hit === null || !rows.laid(hit, 1)) return null
  for (let i = pending.indexOf(entry) - 1; pending[i]?.item.action === 'move'; i--) pending[i].passed = true
  return { n: entry.n, edit: null, cursor: { ...typed(hit), mark: selecting ? anchor : null, temporary: selecting } }
}

function kindStep(entry) {
  const [item, from] = [entry.item, cursorNow()]
  if (host === null || composing !== null || preview === null || from === null) return null
  const pointer = item.type === 'pointer'
  if (pointer && item.action !== 'down') return dragStep(entry, from)
  if (pointer) drag = null
  const call = (pointer && item.clicks === 1) || (item.type === 'key' && typeof item.key === 'string') ? callOf(keyName(item), keyName(item, true)) : null
  if (call === null || !Object.hasOwn(previews, call.kind)) return null
  const [rows, hit] = [rowsAsShown(), pointer ? hitOf(entry) : null]
  let r
  try {
    r = previews[call.kind]({ ...from, view: host.parentElement, text: pointer ? null : item.key, hit, data: preview.data ?? {}, rows })
  } catch (e) {
    reportError(e)
    return null
  }
  if (isCurrent(r) && !isMove(r)) return call.extend ? null : { n: entry.n, edit: null, cursor: from, current: r.current }
  if (isEdit(r)) return preview.show !== true ? null : edited(entry.n, r)
  if (!isMove(r)) return null
  const point = rows.stop(r.point)
  if (!rows.laid(point, r.side)) return null
  const [mark, temporary] = call.extend ? [from.mark ?? from.point, from.mark === null || from.temporary]
    : r.mark === null || from.temporary ? [null, false] : [from.mark, false]
  const cursor = { point, side: r.side, mark, goal: r.goal ?? null, temporary, kept: r.kept ?? null }
  if (pointer) drag = mark ?? point
  // Rows that hold text Tuna has not confirmed may break elsewhere in
  // the end, so a move over them is left for Tuna to ask about.
  const place = (c) => [c.point, c.side, c.goal]
  const landing = r.count === undefined || written.length > 0 ? undefined
    : { view: viewMark(), rows: prop('edits').version, count: r.count, from: place(from), to: place(cursor) }
  return { n: entry.n, edit: null, cursor, landing, current: isCurrent(r) ? r.current : undefined }
}

// A screen's morph must find the rows a kind made current as the last
// screen drew them.
let marked = []
const current = (el, was) => (was === null ? el.removeAttribute('aria-current') : el.setAttribute('aria-current', was))
const unmark = () => marked.splice(0).reverse().forEach(([el, was]) => current(el, was))

function markCurrent(row) {
  for (const el of [...row.parentElement.closest(lists).querySelectorAll('[aria-current="true"]'), row]) {
    marked.push([el, el.getAttribute('aria-current')])
    current(el, null)
  }
  current(row, 'true')
}

function show(entry, step) {
  if (step === null || host === null) return false
  let ok = true
  if (step.edit === null) apply(step)
  else quietly(() => { ok = apply(step) })
  if (!ok) return false
  step.unseen = preview?.show !== true && !native(entry.item) && step.edit === null
  if (step.current !== undefined && !step.unseen) markCurrent(step.current)
  steps.push(step)
  entry.step = step
  return true
}

function adopt(entry, w) {
  const step = { ...edited(entry.n, { from: w.from, to: w.to, text: w.text }), records: w.records }
  written.push({ n: entry.n, from: w.from, to: w.to, text: w.text, length: codePoints(w.text), node: w.node })
  steps.push(step)
  entry.step = step
}

// An edit or a select is shown at once, whatever is pending before it:
// the platform's next event names its range in the rows as they now are.
export function note(detail) {
  const item = detail?.event ?? detail?.report
  if (item === undefined) return
  const seen = viewMark()
  if (seen !== null) item.seen = seen
  if (detail.event === undefined || typeof item.n !== 'number') return
  if (item.type !== 'pointer' || item.action !== 'wheel') lastPosted = item.n
  const entry = { n: item.n, item }
  if (item.type === 'pointer' && item.action === 'down') drag = null
  const caret = item.type !== 'pointer' ? undefined : item.caret ?? (item.action === 'down' ? undefined : markedPlace(item))
  const ends = item.type === 'edit' ? item.range : item.type === 'select' ? [item.anchor, item.head]
    : caret !== undefined ? [caret, caret] : undefined
  if (ends !== undefined) {
    entry.names = Array.isArray(ends) && confirmedState !== null ? ends.map(heldName) : undefined
    entry.span = item.type === 'edit' && JSON.stringify(ends?.[0]) !== JSON.stringify(ends?.[1])
    entry.typed = item.type === 'edit' && !entry.span && typeof item.text === 'string' && entry.names?.[0] != null
  }
  pending.push(entry)
  if (browserWrite !== null) {
    adopt(entry, browserWrite)
    shownSteps()
    return
  }
  if (reverted) return
  const step = native(item) ? stepOf(entry)
    : pending.filter(counts).length <= mostPending && pending.every((e) => e === entry || e.step !== undefined) ? kindStep(entry) : null
  if (!show(entry, step)) return
  if (step.landing !== undefined) item.landing = step.landing
  if (step.unseen) return
  shownSteps()
  host.parentElement.reveal()
}

function outcomes() {
  try {
    const told = JSON.parse(document.querySelector('main#screen')?.getAttribute('data-inputs'))
    return Array.isArray(told) && Number.isInteger(told[0]) && Array.isArray(told[1]) ? told : null
  } catch (e) {
    return null
  }
}

const native = (item) => item.type === 'edit' || item.type === 'select'

// A wheel's turn is the hand's own, so it is no input posted before the
// hand.
export const postedInput = () => lastPosted
// The newest, since one that waits holds back the first of the outcomes.
export const endedInput = () => {
  const told = outcomes()
  return told === null ? 0 : Math.max(told[0], ...told[1].map(([, last]) => last))
}

const ended = (told, n) => n <= told[0] || told[1].some(([first, last]) => first <= n && n <= last)

function prop(name) {
  try {
    return JSON.parse(host.parentElement.getAttribute(name))
  } catch (e) {
    return null
  }
}

// A step after those ended holds only where the screen drew what the
// layer predicted.
function correction(was, gone) {
  if (was === null || was.view !== confirmedState.view || gone.some((e) => e.step === undefined)) return true
  const differs = (a, b) => a.point !== b.point || a.side !== b.side || (a.mark ?? null) !== (b.mark ?? null)
  if (gone.length === 0) return confirmedState.version !== was.version || differs(was, confirmedState)
  const now = screenCursor()
  return gone.reduce((v, e) => v + (e.step.edit === null ? 0 : 1), was.version) !== confirmedState.version
    || now === null || differs(gone[gone.length - 1].step.cursor, now)
}

// A drag goes on in Tuna while the mark is the one it set, or while point
// has not left the press. A press the page could not show, as one in a
// view not selected yet, went where the screen that ends it has point; a
// second or third click's drags by words or lines.
function keptAnchor(gone) {
  const c = screenCursor()
  const last = [...gone, ...pending].findLast((e) => e.item.action === 'down' || e.item.action === 'up')
  const pressed = gone.includes(last) && last.item.action === 'down' && last.item.clicks === 1 && last.step === undefined && preview !== null
    && inView(last.item) && !marksOf(last.item).some((w) => /^k\d/.test(w)) && callOf(keyName(last.item), keyName(last.item, true))?.kind === 'press'
  if (c === null || (drag === null && !pressed)) return null
  return c.mark === null ? (pressed || c.point === drag ? c.point : null) : c.temporary ? c.mark : null
}

function replay() {
  const told = outcomes()
  if (host === null || told === null) return
  const scroller = host.parentElement
  const was = confirmedState
  const selection = prop('selection')
  const carets = prop('carets')
  const primary = Array.isArray(carets) ? carets.find((c) => Array.isArray(c) && c[2]) : undefined
  const version = Number(scroller.getAttribute('data-version'))
  const view = `${scroller.getAttribute('data-view')}.${scroller.getAttribute('data-showing')}`
  confirmedState = { point: selection?.[1], mark: selection?.[0], side: primary?.[1] === -1 ? -1 : 1, version, view }
  preview = prop('preview')
  const gone = pending.filter((entry) => ended(told, entry.n))
  const corrected = correction(was, gone)
  pending = pending.filter((entry) => !ended(told, entry.n))
  const moved = scroller.hasAttribute('moved') ? prop('moved') : []
  const since = Array.isArray(moved) ? moved.filter((e) => e[0] > (was?.version ?? version)) : null
  moveNames(was !== null && was.view === view && since !== null && since.length === version - was.version ? since : null, told, version)
  let showing = true
  if (corrected) drag = keptAnchor(gone)
  let counted = 0
  pending.forEach((entry) => {
    if (counts(entry)) counted++
    const kept = entry.step
    entry.step = undefined
    if (native(entry.item)) showing = show(entry, stepOf(entry)) && showing
    else showing = showing && counted <= mostPending && show(entry, corrected || kept?.current !== undefined ? kindStep(entry) : kept ?? null)
  })
  if (steps.length > 0) shownSteps()
}

function focusable() {
  if (left) return false
  const a = document.activeElement
  return a === null || a === document.body || a === host || a.closest('.view-lines') !== null
}

// Where point is not held the rows lose focus: Chromium puts a caret back
// in focused rows at the next key, which would be told as a move, and a
// key typed to the page goes to point.
function setSelection() {
  const selection = prop('selection')
  const s = document.getSelection()
  const [anchor, point] = Array.isArray(selection) ? selection : [null, null]
  const head = Number.isInteger(point) ? pointAt(point) : null
  if (head === null || s === null) {
    if (s !== null && s.rangeCount > 0 && host.contains(s.anchorNode)) s.removeAllRanges()
    if (document.activeElement === host) host.blur()
    shown = null
    return
  }
  if (document.activeElement !== host) host.focus({ preventScroll: true })
  const tail = anchor === point ? head : (Number.isInteger(anchor) ? pointAt(anchor) : null)
    ?? (anchor < point ? { node: host, offset: 0 } : { node: host, offset: host.childNodes.length })
  s.setBaseAndExtent(tail.node, tail.offset, head.node, head.offset)
  shown = [{ node: tail.node, offset: tail.offset, pos: anchor }, { node: head.node, offset: head.offset, pos: point }]
}

function screen() {
  for (const el of document.querySelectorAll('tuna-scroller[data-ignore-morph]')) {
    if (el !== composing) el.removeAttribute('data-ignore-morph')
  }
  if (composes()) return
  const now = document.querySelector('main#screen')?.getAttribute('data-count') ?? null
  if (now === count) return
  count = now
  taken()
  const was = host
  host = document.querySelector('.view-lines[contenteditable="true"]')
  if (host !== was) {
    observer.disconnect()
    if (host !== null) observer.observe(host, observed)
    confirmedState = null
  }
  if (host !== null && focusable()) setSelection()
  replay()
}

// A screen meets what the last one drew; a patch that brings no screen
// gets the page's text back.
export function patching() {
  unmark()
  if (composes()) return
  if (steps.length > 0) quietly(undo)
  steps = []
  written = []
  made = new WeakMap()
  globalThis.CSS?.highlights?.delete(highlightName)
  count = null
  queueMicrotask(screen)
}

new MutationObserver(screen).observe(document.body, { subtree: true, attributes: true, attributeFilter: ['data-count'] })
screen()
