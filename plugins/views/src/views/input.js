import { event } from 'tuna'
import { codePoints } from 'views-marks'
import { editable, rangeNames, pointName, selectionShown, selectionTold, quiet, compose, startWrite, readWrite, undoWrite, wrote, patching } from 'views-layer'

// While an input method composes, the element of the view composed in
// and the range it started from, named before the browser wrote
// anything.
let composing = null
// A dictated word or space, a swipe and an autocorrection come as the
// same beforeinput as a typed character, but with no keydown: only the
// character its own keydown typed is a key.
let press = null
// The range of a write left to the browser, named before it wrote.
let writing = null

const viewMark = () => editable().parentElement.getAttribute('data-tuna-at')

function nativeEnds() {
  const host = editable()
  const s = document.getSelection()
  if (host === null || s === null || s.rangeCount === 0 || !host.contains(s.anchorNode) || !host.contains(s.focusNode)) return null
  return [{ node: s.anchorNode, offset: s.anchorOffset }, { node: s.focusNode, offset: s.focusOffset }]
}

const same = (a, b) => a.node === b.node && a.offset === b.offset

function ordered([a, b]) {
  const r = document.createRange()
  r.setStart(a.node, a.offset)
  return r.comparePoint(b.node, b.offset) < 0 ? [b, a] : [a, b]
}

function post(item) {
  event({ ...item, view: viewMark() })
}

// The selection moved with no key: a tap, a handle, the space bar's
// cursor. A key typed after it acts where it went, so it is told first.
function told() {
  const host = editable()
  if (host === null || composing !== null || quiet() || document.activeElement !== host) return
  const ends = nativeEnds()
  if (ends === null || selectionShown(ends)) return
  selectionTold(ends)
  post({ type: 'select', anchor: pointName(ends[0]), head: pointName(ends[1]) })
}

const keyOf = (c) => (c === '\n' || c === '\r' ? 'Enter' : c === '\t' ? 'Tab' : c)

function key(name) {
  event({ type: 'key', key: name, code: '', modifiers: [] })
}

// The text an insertion puts in; null where the event does not carry it,
// as an iPhone's dictation sends some words.
function inserted(e, type) {
  if (type === 'insertParagraph' || type === 'insertLineBreak') return '\n'
  const text = e.data ?? e.dataTransfer?.getData('text/plain') ?? ''
  return text === '' ? null : text
}

// The browser writes nothing in the rows but a composition's text and
// text an event does not let the page read: the page names the range
// before the write and reads what was written after it.
function beforeInput(e) {
  const host = editable()
  if (host === null || !host.contains(e.target) || composing !== null || e.isComposing) return
  const type = e.inputType
  const ends = nativeEnds()
  const deletion = type.startsWith('delete')
  const text = deletion ? '' : inserted(e, type)
  const target = e.getTargetRanges()[0]
  const range = target === undefined ? null : [{ node: target.startContainer, offset: target.startOffset }, { node: target.endContainer, offset: target.endOffset }]
  const keys = host.getAttribute('data-input') === 'keys'
  if (text === null && !keys && /^insert(Text|ReplacementText)$/.test(type) && (range ?? ends) !== null) {
    const named = rangeNames(...ordered(range ?? ends))
    if (named.from !== null && named.to !== null) {
      writing = named
      startWrite()
      return
    }
  }
  e.preventDefault()
  if (text === null || /^(insertFromPaste|insertFromDrop|deleteByDrag|history|format|insertCompositionText|deleteCompositionText|insertFromComposition)/.test(type)) return
  const backward = /Backward$/.test(type) || type === 'deleteContent' || type === 'deleteByCut'
  const pressed = type === 'insertText' && press?.item.key === text ? press.item : null
  if (pressed !== null) press = null
  if (ends !== null) selectionTold(ends)
  if (pressed !== null) {
    event(pressed)
  } else if (keys) {
    if (deletion) key(backward ? 'Backspace' : 'Delete')
    else for (const c of text) key(keyOf(c))
  } else if (range !== null || ends !== null) {
    post({ type: 'edit', text, range: rangeNames(...ordered(range ?? ends)).names })
  }
}

// The text the browser wrote is taken in as the step of what it adds up
// to; where the page cannot read it, it is taken out again, and nothing
// is posted.
function written(w) {
  const caret = nativeEnds()?.[1] ?? null
  const read = caret === null ? { records: startWrite(), text: null } : readWrite(w.from, caret)
  if (read.text === null || read.text === '') {
    undoWrite(read.records)
    return null
  }
  return { from: w.from, to: w.to, text: read.text, records: read.records, node: read.node }
}

function input() {
  const w = writing
  if (w === null) return
  writing = null
  const step = written(w)
  if (step !== null) wrote(step, () => post({ type: 'edit', text: step.text, range: w.names }))
}

function compositionStart(e) {
  const host = editable()
  if (host === null || !host.contains(e.target)) return
  const ends = nativeEnds()
  const scroller = host.parentElement
  composing = { scroller, collapsed: ends === null || same(ends[0], ends[1]), range: ends === null ? null : rangeNames(...ordered(ends)) }
  scroller.setAttribute('data-ignore-morph', '')
  compose(scroller)
  startWrite()
}

// The browser owns the composing text until the composition ends; then
// it goes as the key or the edit it adds up to. In a view that takes
// keys, what a key does is its binding's, so the browser's text goes and
// the keys are posted.
function compositionEnd(e) {
  const c = composing
  if (c === null) return
  composing = null
  c.scroller.removeAttribute('data-ignore-morph')
  compose(null)
  const host = editable()
  const text = e.data ?? ''
  if (!c.scroller.isConnected || c.scroller !== host?.parentElement) return
  const range = c.range !== null && c.range.from !== null && c.range.to !== null ? c.range : null
  const keys = host.getAttribute('data-input') === 'keys'
  const step = text !== '' && range !== null && !keys ? written(range) : null
  if (step !== null) {
    wrote(step, () => {
      if (c.collapsed && codePoints(step.text) === 1) key(keyOf(step.text))
      else post({ type: 'edit', text: step.text, range: range.names })
    })
    return
  }
  undoWrite(startWrite())
  if (keys || (c.collapsed && codePoints(text) === 1)) for (const ch of text) key(keyOf(ch))
  else if (text !== '') post({ type: 'edit', text, range: range?.names ?? [null, null] })
}

// iOS draws a selection's handles in the caret's colour, so the caret
// has one while the selection is a range, when no caret shows. The mark
// is the page's root's, which no screen draws.
function markRange() {
  const ends = nativeEnds()
  document.documentElement.toggleAttribute('data-views-range', ends !== null && !same(...ends))
}

document.addEventListener('selectionchange', () => {
  markRange()
  told()
})
// A selection moved just before a screen is told before the screen
// moves it back: a screen comes as Datastar's event to the document, so
// the window hears it first.
window.addEventListener('datastar-fetch', (e) => {
  if (e.detail?.type !== 'datastar-patch-elements') return
  told()
  patching()
}, { capture: true })
document.addEventListener('keydown', (e) => {
  if (e.target !== editable()) return
  told()
  if (!e.isComposing && !e.ctrlKey && !e.altKey && !e.metaKey && [...e.key].length === 1) {
    press = { code: e.code, item: { type: 'key', key: e.key, code: e.code, modifiers: e.shiftKey ? ['shift'] : [] } }
  }
}, { capture: true })
document.addEventListener('keyup', (e) => { if (press?.code === e.code) press = null }, { capture: true })
document.addEventListener('beforeinput', beforeInput)
document.addEventListener('input', input)
document.addEventListener('compositionstart', compositionStart)
document.addEventListener('compositionend', compositionEnd)
