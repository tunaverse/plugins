import { event } from 'tuna'
import { caretOf, codePoints } from 'views-marks'
import { read, placeOf } from 'views-rows'

const foreign = (el) => el.localName === 'tuna-scroller'

// The selection the page last set or told Tuna of, as two points in the
// page; an end a screen placed also keeps its position, which names it
// where the page's text cannot, as at the edge of the rows held.
let host = null
let shown = null
// While an input method composes, the element of the view composed in
// and the ends of the selection it started from, named before the
// browser wrote anything.
let composing = null
// The browser wrote in the rows, as a composition does, so the text no
// longer is what the screen drew and no end in it can be named, until
// the next screen.
let dirty = false
// The character key held down whose typing has not yet come as a
// beforeinput. A dictated word or space, a swipe and an autocorrection
// come with no keydown, so only the character a keydown typed is a key.
let press = null

const viewMark = () => host.parentElement.getAttribute('data-tuna-at')

function nativeEnds() {
  const s = document.getSelection()
  if (s === null || s.rangeCount === 0 || !host.contains(s.anchorNode) || !host.contains(s.focusNode)) return null
  return [{ node: s.anchorNode, offset: s.anchorOffset }, { node: s.focusNode, offset: s.focusOffset }]
}

const same = (a, b) => a.node === b.node && a.offset === b.offset

const asShown = (ends) => ends !== null && shown !== null && same(ends[0], shown[0]) && same(ends[1], shown[1])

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

// An end is named as Tuna reads a click's caret. One inside what cannot
// be edited, or inside a character drawn as several, has no name, and
// Tuna refuses the input that names it.
function endOf(point) {
  const placedEnd = shown?.find((end) => end.pos !== undefined && same(point, end))
  if (placedEnd !== undefined) return [`t${placedEnd.pos}`, 0]
  if (dirty) return null
  const p = inText(point.node, point.offset)
  if (p === null) return null
  const el = p.node.nodeType === Node.TEXT_NODE ? p.node.parentElement : p.node
  if (!host.contains(el) || el.closest('[contenteditable="false"]') !== null) return null
  const place = placeOf(el.closest('[data-tuna-at]'))
  if (place === null || place.token) return null
  const caret = caretOf(p.node, p.offset)
  return caret === null || caret[1] % place.per !== 0 ? null : caret
}

function post(item) {
  event({ ...item, view: viewMark() })
}

function select(ends) {
  post({ type: 'select', anchor: endOf(ends[0]), head: endOf(ends[1]) })
  shown = keepPlaced(ends)
}

const keepPlaced = (ends) => ends.map((end) => shown?.find((was) => was.pos !== undefined && same(was, end)) ?? end)

// The selection moved with no key: a tap, a handle, the space bar's
// cursor. A key typed after it acts where it went, so it is told first.
function told() {
  if (host === null || composing !== null || dirty || document.activeElement !== host) return
  const ends = nativeEnds()
  if (ends !== null && !asShown(ends)) select(ends)
}

const keyOf = (c) => (c === '\n' || c === '\r' ? 'Enter' : c === '\t' ? 'Tab' : c)

function key(name) {
  event({ type: 'key', key: name, code: '', modifiers: [] })
}

function inserted(e, type) {
  if (type === 'insertParagraph' || type === 'insertLineBreak') return '\n'
  return e.data ?? e.dataTransfer?.getData('text/plain') ?? ''
}

// The browser writes nothing in the rows but a composition's text.
function beforeInput(e) {
  if (host === null || !host.contains(e.target) || composing !== null || e.isComposing) return
  e.preventDefault()
  const type = e.inputType
  if (/^(insertFromPaste|insertFromDrop|deleteByDrag|history|format|insertCompositionText|deleteCompositionText|insertFromComposition)/.test(type)) return
  const ends = nativeEnds()
  const deletion = type.startsWith('delete')
  const backward = /Backward$/.test(type) || type === 'deleteContent' || type === 'deleteByCut'
  const text = deletion ? '' : inserted(e, type)
  const pressed = type === 'insertText' && press?.item.key === text ? press.item : null
  if (pressed !== null) press = null
  const target = e.getTargetRanges()[0]
  const range = target === undefined ? null : [{ node: target.startContainer, offset: target.startOffset }, { node: target.endContainer, offset: target.endOffset }]
  if (pressed !== null) {
    event(pressed)
  } else if (host.getAttribute('data-input') === 'keys') {
    if (deletion) key(backward ? 'Backspace' : 'Delete')
    else for (const c of text) key(keyOf(c))
  } else if (range !== null || ends !== null) {
    const [from, to] = range ?? ends
    post({ type: 'edit', text, range: [endOf(from), endOf(to)] })
  }
  if (ends !== null) shown = keepPlaced(ends)
}

function compositionStart(e) {
  if (host === null || !host.contains(e.target)) return
  const ends = nativeEnds()
  const scroller = host.parentElement
  composing = { scroller, collapsed: ends === null || same(ends[0], ends[1]), range: ends && [endOf(ends[0]), endOf(ends[1])] }
  scroller.setAttribute('data-ignore-morph', '')
}

// The browser owns the composing text until the composition ends; then
// it goes as the key or the edit it adds up to. Tuna's cursor ends up
// where the browser's caret is, so a character typed there before the
// next screen is a key at the cursor.
function compositionEnd(e) {
  const c = composing
  if (c === null) return
  composing = null
  c.scroller.removeAttribute('data-ignore-morph')
  dirty = true
  const text = e.data ?? ''
  if (text === '' || !c.scroller.isConnected || c.scroller !== host?.parentElement) return
  if (host.getAttribute('data-input') === 'keys') for (const ch of text) key(keyOf(ch))
  else if (c.collapsed && codePoints(text) === 1) key(keyOf(text))
  else if (c.collapsed) post({ type: 'edit', text })
  else post({ type: 'edit', text, range: c.range })
  shown = nativeEnds()
}

function placed(pos) {
  return Number.isInteger(pos) ? read([host], 0, foreign).boundary(pos) : null
}

// The selection a screen draws: the primary cursor and its region, on
// the rows the page holds. An end in rows not held stands at the edge
// of those held. Where point is not held there is none, and the rows
// lose focus: Chromium puts a caret back in focused rows at the next
// key, which would be told as a move, and a key typed to the page goes
// to point.
function setSelection() {
  let selection = null
  try {
    selection = JSON.parse(host.parentElement.getAttribute('selection'))
  } catch (e) {}
  const s = document.getSelection()
  const [anchor, point] = Array.isArray(selection) ? selection : [null, null]
  const head = placed(point)
  if (head === null || s === null) {
    if (s !== null && s.rangeCount > 0 && host.contains(s.anchorNode)) s.removeAllRanges()
    if (document.activeElement === host) host.blur()
    shown = null
    return
  }
  if (document.activeElement !== host) host.focus({ preventScroll: true })
  const tail = anchor === point ? head : placed(anchor) ?? (anchor < point ? { node: host, offset: 0 } : { node: host, offset: host.childNodes.length })
  s.setBaseAndExtent(tail.node, tail.offset, head.node, head.offset)
  const ends = nativeEnds()
  shown = ends === null ? null : [{ ...ends[0], pos: anchor }, { ...ends[1], pos: point }]
}

// Focus goes to the rows unless the user is typing into some other
// field of the page.
function focusable() {
  const a = document.activeElement
  return a === null || a === document.body || a === host || a.closest('.view-lines') !== null
}

function screen() {
  for (const el of document.querySelectorAll('tuna-scroller[data-ignore-morph]')) {
    if (el !== composing?.scroller) el.removeAttribute('data-ignore-morph')
  }
  if (composing !== null) return
  dirty = false
  host = document.querySelector('.view-lines[contenteditable="true"]')
  if (host !== null && focusable()) setSelection()
}

document.addEventListener('selectionchange', told)
// A selection moved just before a screen is told before the screen
// moves it back: a screen comes as Datastar's event to the document, so
// the window hears it first.
window.addEventListener('datastar-fetch', (e) => { if (e.detail?.type === 'datastar-patch-elements') told() }, { capture: true })
document.addEventListener('keydown', (e) => {
  if (e.target !== host) return
  told()
  if (!e.isComposing && !e.ctrlKey && !e.altKey && !e.metaKey && [...e.key].length === 1) {
    press = { code: e.code, item: { type: 'key', key: e.key, code: e.code, modifiers: e.shiftKey ? ['shift'] : [] } }
  }
}, { capture: true })
document.addEventListener('keyup', (e) => { if (press?.code === e.code) press = null }, { capture: true })
document.addEventListener('beforeinput', beforeInput)
document.addEventListener('compositionstart', compositionStart)
document.addEventListener('compositionend', compositionEnd)
new MutationObserver(screen).observe(document.body, { subtree: true, attributes: true, attributeFilter: ['data-count'] })
screen()
