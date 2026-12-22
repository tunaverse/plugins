import { caretOf, codePoints } from 'views-marks'
import { landing, placeOf, read, unitsBefore } from 'views-rows'

// The selected view's rows, which the page edits, and the screen they
// were last drawn by: the primary cursor's point, side and mark, the
// buffer's version, and the view and its showing.
let host = null
let confirmedState = null
// The inputs posted and not yet ended, oldest first: each its number N,
// its ITEM, and for an edit or a select its NAMES as Tuna will read
// them, ONE where both ends are one name, HIDDEN once a screen no longer
// says how its names moved, and the STEP it showed.
let pending = []
// The layer: what the page shows that no screen has confirmed, one step
// per input shown, in order. A step's EDITS replace positions as shown
// before it, apart and in order, each FROM, TO and TEXT, which may break
// lines; CURSORS are the cursors shown after it, primary first, each its
// POINT, SIDE, MARK, GOAL, whether the mark is TEMPORARY, and what a kind
// KEPT through a run; RECORDS are the changes its last apply made to
// the rows, which undo inverts newest first.
let steps = []
// The edits now in the rows, as apply wrote them: a step's last first,
// so each edit's positions are those as shown when it was written.
let written = []
// The elements an edit's text broke off: the position as shown where
// each starts once the edit at AFTER - 1 is written.
let made = new WeakMap()
// The selection the page last set or told Tuna of, as two points in the
// page; an end a screen placed also keeps its position, which names it
// where the page's text cannot, as at the edge of the rows held.
let shown = null
let composing = null
let reverted = false
let count = null
let browserWrite = null
let preview = null
let drag = null
let lastPosted = 0
const kinds = new Map()
// Keys are shown only while fewer inputs than this are pending, which
// bounds what a screen replays.
const mostPending = 64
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

// A position moved on through the edits written from K: by every edit
// that ends before it. A line whose start an edit takes out is joined
// to the line before, so no line starts within an edit. Text put in
// where MARK starts goes at the end of the text before it, so the mark
// starts after that text unless the text went inside it.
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

// A point between elements stands for the text beside it, or for the
// start of the next line's.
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

// A place the page shows, named as Tuna can find it: in text the screen
// drew, by its position there; in text the page wrote for a pending
// input, by that input and where in its text. Where the page took text
// out for a pending input are two places to Tuna, and the one named
// leaves that text out of a range, were Tuna not to take it out after
// all: the far one for a place that starts a range or stands alone,
// the near one for the END of a range.
function named(pos, end) {
  for (let k = written.length - 1; k >= 0; k--) {
    const e = written[k]
    const removed = e.to - e.from
    if (pos < e.from) continue
    if (e.length > 0 && pos <= e.from + e.length) return [e.n, pos - e.from, e.text]
    pos = e.length === 0 && pos === e.from ? (end ? e.from : e.from + removed) : pos - e.length + removed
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

// A place the page cannot name is sent as null, and Tuna refuses the
// input that names it.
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

// A press's caret, named as an edit's start is where the page shows
// text Tuna has not confirmed.
export function caretName(node, offset) {
  if (written.length === 0 || host === null || !host.contains(node)) return caretOf(node, offset)
  const pos = shownPosition({ node, offset })
  return pos === null ? null : named(pos, false)
}

// An element the page never writes in or counts into: one closed to
// editing, or marked with other than a position a code point. A node
// drawn in a line is not closed: the text marked inside it is text like
// any, and what it holds unmarked has no positions to count.
function closed(el) {
  const place = placeOf(el)
  return el.getAttribute('contenteditable') === 'false' || (place !== null && !place.token && place.per !== 1)
}

function leavesOf(el, into = []) {
  for (const n of el.childNodes) {
    if (n.nodeType === Node.TEXT_NODE) {
      const mark = markOf(n)
      if (mark !== null && placeOf(mark)?.token === false) into.push(n)
    } else if (n.nodeType === Node.ELEMENT_NODE && n.localName !== 'br') (closed(n) ? into.push(n) : leavesOf(n, into))
  }
  return into
}

// The line a position as shown is in, with where it starts and ends and
// its parts: each text and closed element, where it starts by its mark
// and ends; a closed element is as wide as its marks say. Null in a line
// with a stand-in, which leaves out what is drawn past it. A position
// between two lines is the second's. A view drawn inside this one holds
// lines of its own.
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

// The point in the rows at a position as shown: in text, at the end of
// the text before it where there is any; else just after the closed
// element before it, or at the start of its line. None inside a closed
// element, where a browser would put typed text at the rows' start.
function pointAt(pos) {
  const at = lineAt(pos)
  if (at === null) return null
  const text = at.parts.find((p) => !p.closed && p.start <= pos && pos <= p.end)
  if (text !== undefined) return { node: text.node, offset: unitsBefore(text.node.data, pos - text.start), line: at.line }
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

// A step's edits are written last first, so the positions of the others
// hold; where one cannot be written, none is.
function apply(step) {
  taken()
  const before = written.length
  let ok = true
  for (let i = step.edits.length - 1; i >= 0 && ok; i--) ok = replace(step.n, step.edits[i])
  step.records = taken()
  if (!ok) {
    invert(step.records)
    taken()
    step.records = []
    written.length = before
  }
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

// The page's own edits are no screen to the views around the text.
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

// The cursors the page draws: with previews off, what keys and presses
// move is followed for what later ones tell, and not drawn.
const drawnCursors = () => steps.findLast((step) => step.unseen !== true)?.cursors ?? null

function selectCursor() {
  const s = document.getSelection()
  const c = drawnCursors()?.[0]
  if (s === null || document.activeElement !== host || c === undefined) return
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

// Runs FN on the rows as the last screen drew them: what the page tells
// Tuna is of what Tuna drew, never of text Tuna has not confirmed. Not
// while an input method composes: undoing what it wrote would end it.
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
  const cursors = drawnCursors()
  if (reverted || cursors === null || element !== host?.parentElement) return null
  return { cursors, shift: written.length === 0 ? undefined : shownAt }
}

export const selectionShown = (ends) => ends !== null && shown !== null && same(ends[0], shown[0]) && same(ends[1], shown[1])
export const selectionTold = (ends) => {
  shown = ends.map((end) => shown?.find((was) => was.pos !== undefined && same(was, end)) ?? end)
}
export const quiet = () => reverted || count === null || composing !== null

// An input method composes in the view's rows: until it ends no screen
// changes them and the layer is neither taken out nor put back there.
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

// Where a place goes through edits made after it was named, as Tuna
// follows it: a place that starts a range or stands alone keeps to the
// text after it, one that ends a range to the text before it, and one
// inside text taken out is gone. EDITS are [start, removed, inserted].
function follow(p, edits, end) {
  for (const [s, removed, inserted] of edits) {
    if (end ? p <= s : p < s) continue
    if (end ? p <= s + removed : p < s + removed) return null
    p += inserted - removed
  }
  return p
}

const writtenEdits = (k) => written.slice(k).map((e) => [e.from, e.to - e.from, e.length])

// An end of a pending edit as a position as shown: a confirmed place
// moved through what the page wrote before it, or a place in what a
// pending input wrote, moved through what was written after that.
function shownEnd(name, end) {
  if (name === null) return null
  if (name.pos !== undefined) return follow(name.pos, writtenEdits(0), end)
  const k = written.findIndex((e) => e.n === name.n)
  if (k < 0 || written.findIndex((e, i) => i > k && e.n === name.n) >= 0 || written[k].text !== name.text) return null
  return follow(written[k].from + name.off, writtenEdits(k + 1), end)
}

// A name as posted, held as Tuna reads it: a confirmed place at the
// version of the screen it was named on, or a place in what input N
// inserted.
function heldName(name) {
  if (!Array.isArray(name)) return null
  if (typeof name[0] === 'string' && /^t\d+$/.test(name[0])) return { pos: Number(name[0].slice(1)) + name[1], version: confirmedState.version }
  // Tuna reads a place on what a node draws beside its text as the start
  // of that text, and one on a node with no text as before the node.
  const node = typeof name[0] === 'string' && /^n\d+$/.test(name[0]) ? host.querySelector(`[data-tuna-at="${name[0]}"][data-to]`) : null
  if (node !== null) {
    const { at } = placeOf(node)
    return { pos: +node.getAttribute('data-to') > at + 1 ? at + 1 : at, version: confirmedState.version }
  }
  if (Number.isInteger(name[0])) return { n: name[0], off: name[1], text: name[2] }
  return null
}

// After a screen, the names of every pending edit and select move as
// Tuna will move them, through how the screen says positions moved
// since the last: MOVED, each [version, start, removed, inserted, n,
// text], or null where it does not reach back that far, which hides
// them until they end.
function moveNames(moved, told, version) {
  const follows = (from, end, after) => follow(from, moved.filter((e) => e[0] > after).map((e) => [e[1], e[2], e[3]]), end)
  for (const entry of pending) {
    if (entry.names === undefined || entry.names === null || entry.hidden) continue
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
    const a = one(entry.names[0], false)
    entry.names = [a, entry.one ? a : one(entry.names[1], true)]
  }
}

// The step an edit or a select of ENTRY makes, from where its names now
// stand among the positions as shown; null where they do not resolve or
// cross. An edit with no range goes at the cursor, where no mark is set.
function stepOf(entry) {
  const item = entry.item
  if (entry.hidden || entry.names === undefined) return null
  let from
  let to
  if (entry.names === null) {
    const c = cursorsNow()[0]
    if (c === undefined || c.mark !== null) return null
    from = to = c.point
  } else {
    from = shownEnd(entry.names[0], false)
    to = entry.one ? from : shownEnd(entry.names[1], item.type === 'edit')
  }
  if (from === null || to === null) return null
  if (item.type === 'select') {
    return { n: entry.n, edits: [], cursors: [{ ...typed(to), mark: from === to ? null : from, temporary: from !== to }] }
  }
  if (from > to || typeof item.text !== 'string') return null
  return edited(entry.n, { from, to, text: item.text })
}

const typed = (point) => ({ point, side: 1, mark: null, goal: null, temporary: false, kept: null })

// An edit the platform makes is the primary cursor's; the others keep
// to the text around them.
function edited(n, e) {
  const length = codePoints(e.text)
  const past = (c) => ({ ...c, point: c.point <= e.from ? c.point : c.point >= e.to ? c.point + length - (e.to - e.from) : e.from + length })
  return { n, edits: [e], cursors: [typed(e.from + length), ...cursorsNow().slice(1).map(past)] }
}

const cursorsNow = () => (steps.length > 0 ? steps[steps.length - 1].cursors : screenCursors())

function screenCursors() {
  if (confirmedState === null || !Number.isInteger(confirmedState.point)) return []
  const given = Array.isArray(preview?.cursors) && preview.cursors.length > 0 ? preview.cursors
    : [{ point: confirmedState.point, side: confirmedState.side, mark: confirmedState.mark === confirmedState.point ? null : confirmedState.mark }]
  return given.map((c) => ({ point: c.point, side: c.side === -1 ? -1 : 1, mark: Number.isInteger(c.mark) ? c.mark : null,
                             goal: Number.isFinite(c.goal) ? c.goal : null, temporary: c.temporary === true, kept: Number.isInteger(c.kept) ? c.kept : null }))
}

export function definePreview(name, fn) {
  if (typeof name !== 'string' || !/^[a-z0-9-]{1,64}$/.test(name)) throw new TypeError(`not a preview kind's name: ${name}`)
  if (typeof fn !== 'function') throw new TypeError(`not a function: ${fn}`)
  kinds.set(name, fn)
}

// As keys:page-key-name names the keys of the screen's map.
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

// A character the map does not list types, as <printing-char> binds
// it. As in Emacs, a key bound to nothing with Shift is the key without
// it, and moves the region's end.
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

// A kind reads the rows the page holds, as shown, and nothing past them.
function rowsAsShown() {
  let reader = null
  const r = () => (reader ??= read([host], host.getBoundingClientRect().left, foreign, written.length === 0 ? undefined : shownAt))
  const position = (pos) => Number.isInteger(pos)
  return {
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
    word: (pos, way, words) => (position(pos) && (way === 1 || way === -1) ? r().word(pos, way, typeof words === 'string' ? words : '') : null),
    landing(pos, side, goal, count) {
      const leftOut = (el) => Number(el?.getAttribute('data-tuna-count')) > 0
      const part = { el: host, reader: r(), before: leftOut(host.previousElementSibling), after: leftOut(host.nextElementSibling) }
      const found = position(pos) && position(count) && count !== 0 ? landing([part], [pos, side, goal], count, foreign) : null
      if (found?.state !== 'ok') return null
      const point = r().stop(found.pos)
      return { point, side: point === found.pos ? found.side : found.others, goal: Math.round(found.x * 64) / 64, count }
    },
    adjacent: (pos, way) => (position(pos) ? r().adjacent(pos, way) : null),
    line: (pos) => (position(pos) ? r().line(pos) : null),
    beside: (pos, way) => (position(pos) ? r().beside(pos, way) : null),
    element: (pos) => (position(pos) ? r().caret(pos, 1)?.el ?? null : null),
    start: (el) => (el instanceof Element && host.contains(el) ? r().start(el) : null),
    end: (el) => (el instanceof Element && host.contains(el) ? r().end(el) : null),
    stop: (pos) => (position(pos) ? r().stop(pos) : null),
    laid: (pos, side) => position(pos) && r().caret(pos, side) !== null,
  }
}

const isEdit = (r) => Number.isInteger(r?.from) && Number.isInteger(r.to) && r.from <= r.to && typeof r.text === 'string'
const isMove = (r) => Number.isInteger(r?.point) && (r.side === 1 || r.side === -1) && (r.goal == null || Number.isFinite(r.goal)) && (r.mark ?? null) === null

const isCurrent = (r) => r?.current instanceof Element && r.current.parentElement?.closest('[role="list"], ul, ol') != null

// Where a press or a drag hit, as shown: on text of the selected view
// that no keymap or click claims, where a press runs what the screen's
// map says a press in the view runs.
function hitOf(entry) {
  const at = Array.isArray(entry.item.at) ? entry.item.at.flatMap((m) => String(m).split(' ')) : []
  const view = (mark) => mark?.replace(/\d+$/, '')
  if (entry.names?.[0] == null || view(at.find((w) => /^v\d/.test(w))) !== view(viewMark()) || at.some((w) => /^k\d/.test(w))) return null
  const hit = shownEnd(entry.names[0], false)
  const claim = host.querySelector(`[data-tuna-at="${CSS.escape(String(entry.item.at[0]))}"]`)?.closest('[data-click]')
  return hit === null || pointAt(hit) === null || host.contains(claim) ? null : hit
}

// A move or the release of a press shown selects from where the press
// anchored, as editing's mouse commands do.
function dragStep(entry, from) {
  const [item, anchor] = [entry.item, drag]
  if (item.action === 'up') drag = null
  if (anchor === null || (item.action !== 'move' && item.action !== 'up')) return null
  if (item.action === 'up' && item.drag !== true) return { n: entry.n, edits: [], cursors: from }
  const rows = rowsAsShown()
  const hit = rows.stop(hitOf(entry))
  const selecting = hit !== anchor || (item.action === 'move' && from[0].mark !== null)
  return hit === null || !rows.laid(hit, 1) ? null
    : { n: entry.n, edits: [], cursors: [{ ...typed(hit), mark: selecting ? anchor : null, temporary: selecting }] }
}

// An edit where a region is set shows nothing: what typing does to a
// region is Tuna's options' to say.
function kindStep(entry) {
  const [item, from] = [entry.item, cursorsNow()]
  if (host === null || composing !== null || preview === null || from.length === 0) return null
  const pointer = item.type === 'pointer'
  if (pointer && item.action !== 'down') return dragStep(entry, from)
  if (pointer) drag = null
  const call = (pointer && item.clicks === 1) || (item.type === 'key' && typeof item.key === 'string') ? callOf(keyName(item), keyName(item, true)) : null
  const fn = call === null ? undefined : kinds.get(call.kind)
  if (fn === undefined) return null
  const [rows, hit] = [rowsAsShown(), pointer ? hitOf(entry) : null]
  const results = from.map((c, index) => {
    try {
      return fn({ ...c, index, view: host.parentElement, key: pointer ? null : keyName(item), text: pointer ? null : item.key, hit, data: preview.data ?? {}, rows })
    } catch (e) {
      reportError(e)
      return null
    }
  })
  if (results.length === 1 && isCurrent(results[0])) return call.extend ? null : { n: entry.n, edits: [], cursors: from, current: results[0].current }
  if (results.every(isEdit)) {
    if (preview.show !== true || call.extend || from.some((c) => c.mark !== null)) return null
    const order = results.map((e, i) => ({ ...e, i })).sort((a, b) => a.from - b.from)
    if (order.some((e, k) => k > 0 && (e.from < order[k - 1].to || e.from === order[k - 1].from))) return null
    const cursors = []
    order.reduce((delta, e) => {
      cursors[e.i] = typed(e.from + delta + codePoints(e.text))
      return delta + codePoints(e.text) - (e.to - e.from)
    }, 0)
    return { n: entry.n, edits: order.map(({ from, to, text }) => ({ from, to, text })), cursors }
  }
  if (!results.every((r) => isMove(r) && rows.laid(rows.stop(r.point), r.side))) return null
  // A move with Shift sets the mark where the cursor was, or keeps the
  // one set; one without takes a mark Shift set away, and keeps any
  // other; a kind that says the mark goes takes it away.
  const step = { n: entry.n, edits: [], cursors: results.map((r, i) => {
    const c = from[i]
    const [mark, temporary] = call.extend ? [c.mark ?? c.point, c.mark === null || c.temporary]
      : r.mark === null || c.temporary ? [null, false] : [c.mark, false]
    return { point: rows.stop(r.point), side: r.side, mark, goal: r.goal ?? null, temporary, kept: r.kept ?? null }
  }) }
  if (pointer) drag = step.cursors[0].mark ?? step.cursors[0].point
  // Rows that hold text Tuna has not confirmed may break elsewhere in
  // the end, so a move over them is left for Tuna to ask about.
  const count = results[0].count
  if (count !== undefined && results.every((r) => r.count === count) && written.length === 0) {
    const place = (c) => [c.point, c.side, c.goal]
    step.landing = { view: viewMark(), rows: prop('edits').version, count, moves: from.map((c, i) => [place(c), place(step.cursors[i])]) }
  }
  return step
}

// The rows a kind made current, each with what it was: a screen's
// morph finds them as the screen drew them.
let marked = []
const current = (el, was) => (was === null ? el.removeAttribute('aria-current') : el.setAttribute('aria-current', was))
const unmark = () => marked.splice(0).reverse().forEach(([el, was]) => current(el, was))

function markCurrent(row) {
  for (const el of [...row.parentElement.closest('[role="list"], ul, ol').querySelectorAll('[aria-current="true"]'), row]) {
    marked.push([el, el.getAttribute('aria-current')])
    current(el, null)
  }
  current(row, 'true')
}

function show(entry, step) {
  if (step === null || host === null) return false
  let ok
  quietly(() => { ok = apply(step) })
  if (!ok) return false
  step.unseen = preview?.show !== true && !native(entry.item) && step.edits.length === 0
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

// Every item the page posts passes the document on its way to the
// element that posts it, so each is told which screen of the selected
// view the page has, and each input is kept until a screen ends it. An
// edit or a select is shown at once, whatever is pending before it: the
// platform's next event names its range in the rows as they now are.
function note(detail) {
  const item = detail?.event ?? detail?.report
  if (item === undefined) return
  const seen = viewMark()
  if (seen !== null) item.seen = seen
  if (detail.event === undefined || typeof item.n !== 'number') return
  if (item.type !== 'pointer' || item.action !== 'wheel') lastPosted = item.n
  const entry = { n: item.n, item }
  const ends = item.type === 'edit' ? item.range : item.type === 'select' ? [item.anchor, item.head]
    : item.type === 'pointer' && item.caret !== undefined ? [item.caret, item.caret] : undefined
  if (ends !== undefined) {
    entry.names = Array.isArray(ends) && confirmedState !== null ? ends.map(heldName) : undefined
    entry.one = Array.isArray(ends) && JSON.stringify(ends[0]) === JSON.stringify(ends[1])
  } else if (item.type === 'edit') {
    entry.names = null
  }
  pending.push(entry)
  if (browserWrite !== null) {
    adopt(entry, browserWrite)
    shownSteps()
    return
  }
  if (reverted) return
  const step = native(item) ? stepOf(entry)
    : pending.length <= mostPending && pending.every((e) => e === entry || e.step !== undefined) ? kindStep(entry) : null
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

// The inputs posted, but for a wheel's turn, which is the hand's own,
// and those ended, by number.
export const postedInput = () => lastPosted
export const endedInput = () => outcomes()?.[0] ?? 0

const ended = (told, n) => n <= told[0] || told[1].some(([first, last]) => first <= n && n <= last)

function prop(name) {
  try {
    return JSON.parse(host.parentElement.getAttribute(name))
  } catch (e) {
    return null
  }
}

// A screen bears the layer out where every input it ended showed, and
// it drew what the layer showed after the newest of them, or, ending
// none, what the screen before drew: the steps after them then hold.
function correction(was, gone) {
  if (was === null || was.view !== confirmedState.view || gone.some((e) => e.step === undefined)) return true
  const differs = (a, b) => a.point !== b.point || a.side !== b.side || (a.mark ?? null) !== (b.mark ?? null)
  if (gone.length === 0) return confirmedState.version !== was.version || differs(was, confirmedState)
  const [now, predicted] = [screenCursors(), gone[gone.length - 1].step.cursors]
  return gone.reduce((v, e) => v + e.step.edits.length, was.version) !== confirmedState.version
    || now.length !== predicted.length || predicted.some((c, i) => differs(c, now[i]))
}

// After each screen the page shows its pending inputs again, from what
// the screen drew: each edit and select where its names now stand, and
// each key, while every key before it showed, as it showed before; or,
// where the screen is not what the layer showed, as its kind now says.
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
  const corrected = correction(was, pending.filter((entry) => ended(told, entry.n)))
  pending = pending.filter((entry) => !ended(told, entry.n))
  const moved = scroller.hasAttribute('moved') ? prop('moved') : []
  const since = Array.isArray(moved) ? moved.filter((e) => e[0] > (was?.version ?? version)) : null
  moveNames(was !== null && was.view === view && since !== null && since.length === version - was.version ? since : null, told, version)
  let showing = true
  if (corrected) drag = null
  pending.forEach((entry, i) => {
    const kept = entry.step
    entry.step = undefined
    if (native(entry.item)) showing = show(entry, stepOf(entry)) && showing
    else showing = showing && i < mostPending && show(entry, corrected || kept?.current !== undefined ? kindStep(entry) : kept ?? null)
  })
  if (steps.length > 0) shownSteps()
}

// Focus goes to the rows unless the user is typing into some other
// field of the page.
function focusable() {
  const a = document.activeElement
  return a === null || a === document.body || a === host || a.closest('.view-lines') !== null
}

// The selection a screen draws: the primary cursor and its region, on
// the rows the page holds. An end in rows not held stands at the edge
// of those held. Where point is not held there is none, and the rows
// lose focus: Chromium puts a caret back in focused rows at the next
// key, which would be told as a move, and a key typed to the page goes
// to point.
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
  if (composing !== null) return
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

// The text the page wrote is taken out before a screen is laid, so the
// screen meets what the last one drew; a patch that brings no screen
// gets it back.
export function patching() {
  unmark()
  if (composing !== null) return
  if (steps.length > 0) quietly(undo)
  steps = []
  written = []
  made = new WeakMap()
  globalThis.CSS?.highlights?.delete(highlightName)
  count = null
  queueMicrotask(screen)
}

document.addEventListener('tuna-post', (e) => note(e.detail), { capture: true })
new MutationObserver(screen).observe(document.body, { subtree: true, attributes: true, attributeFilter: ['data-count'] })
screen()
