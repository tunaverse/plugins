import { action } from 'datastar'
import { event } from 'tuna'
import { holding, press as pressKey, release, takesHeld } from 'keys'
import { codePoints } from 'views-marks'
import { editable, rangeNames, pointName, selectionShown, selectionTold, quiet, compose, startWrite, readWrite, undoWrite, wrote, patching, note } from 'views-layer'

let composing = null
// A dictated word or space, a swipe and an autocorrection come as the
// same beforeinput as a typed character, but with no keydown: only the
// character its own keydown typed is a key.
let press = null
let writing = null

function composes() {
  if (composing?.scroller.isConnected === false) composing = null
  return composing !== null
}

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

// A key typed after a selection moved with no key acts where it went, so
// the selection is told first.
function told() {
  const host = editable()
  if (host === null || composes() || quiet() || document.activeElement !== host) return
  const ends = nativeEnds()
  if (ends === null || selectionShown(ends)) return
  const [anchor, head] = ends.map(pointName)
  // The browser may put its caret in text no position names, such as a drawn
  // icon's: Tuna would refuse that selection and drop what is typed after it.
  if (anchor === null || head === null) return
  selectionTold(ends)
  post({ type: 'select', anchor, head })
}

const keyOf = (c) => (c === '\n' || c === '\r' ? 'Enter' : c === '\t' ? 'Tab' : c)

// A held modifier takes one character. Text that is no one character goes
// in as it is, and lets the modifier go. So does a space no key typed,
// which an iPhone puts before a word swiped.
const fitsHeld = (text) => holding() && text !== ' ' && codePoints(text) === 1 && takesHeld(text)

function keys(text) {
  const fits = fitsHeld(text)
  const names = release()
  for (const c of text) event({ type: 'key', key: keyOf(c), code: '', modifiers: fits ? names : [] })
}

// An iPhone's dictation sends some words with no text to read.
function inserted(e, type) {
  if (type === 'insertParagraph' || type === 'insertLineBreak') return '\n'
  const text = e.data ?? e.dataTransfer?.getData('text/plain') ?? ''
  return text === '' ? null : text
}

// The browser writes nothing in the rows but a composition's text and
// text an event does not let the page read: once it has written, the
// place it wrote at has no name, so the page names the range before.
function beforeInput(e) {
  const host = editable()
  if (host === null || !host.contains(e.target) || composes() || e.isComposing) return
  const type = e.inputType
  const ends = nativeEnds()
  const deletion = type.startsWith('delete')
  const text = deletion ? '' : inserted(e, type)
  const target = e.getTargetRanges()[0]
  // A browser names an empty place as the end of the text before it.
  const range = target === undefined || (target.collapsed && ends !== null && same(...ends)) ? null : [{ node: target.startContainer, offset: target.startOffset }, { node: target.endContainer, offset: target.endOffset }]
  const takesKeys = host.getAttribute('data-input') === 'keys'
  if (text === null && !takesKeys && /^insert(Text|ReplacementText)$/.test(type) && (range ?? ends) !== null) {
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
    release()
    event(pressed)
  } else if (takesKeys || fitsHeld(text) || (deletion && holding())) {
    if (deletion) pressKey(backward ? 'Backspace' : 'Delete')
    else keys(text)
  } else if (range !== null || ends !== null) {
    release()
    post({ type: 'edit', text, range: rangeNames(...ordered(range ?? ends)).names })
  }
}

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
  release()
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

// In a view that takes keys, what a key does is its binding's, so the
// browser's text goes and the keys are posted.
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
  const takesKeys = host.getAttribute('data-input') === 'keys'
  const step = text !== '' && range !== null && !takesKeys && !fitsHeld(text) ? written(range) : null
  if (step !== null) {
    wrote(step, () => {
      if (c.collapsed && codePoints(step.text) === 1) return keys(step.text)
      release()
      post({ type: 'edit', text: step.text, range: range.names })
    })
    return
  }
  undoWrite(startWrite())
  if (takesKeys || fitsHeld(text) || (c.collapsed && codePoints(text) === 1)) {
    keys(text)
  } else if (text !== '') {
    release()
    post({ type: 'edit', text, range: range?.names ?? [null, null] })
  }
}

// iOS draws a selection's handles in the caret's colour, so the caret has
// one while the selection is a range, when no caret shows. The mark is
// the root's, since a screen would take it off what it draws.
function markRange() {
  const ends = nativeEnds()
  document.documentElement.toggleAttribute('data-views-range', ends !== null && !same(...ends))
}

// Datastar's documentation does not name this type: it comes just before
// Datastar applies a patch. A selection that moved is told before the
// screen moves it back, and the page's own text has to be out of the rows
// before the screen's morph meets them.
//
// It is no attribute since Datastar raises it before this module has loaded.
document.addEventListener('datastar-fetch', (e) => {
  if (e.detail.type !== 'datastar-patch-elements') return
  told()
  patching()
}, { capture: true })

action({
  name: 'tunaInput',
  apply(ctx, e) {
    switch (e.type) {
      case 'selectionchange':
        markRange()
        return told()
      case 'keydown':
        if (e.target !== editable()) return
        told()
        if (!e.isComposing && !e.ctrlKey && !e.altKey && !e.metaKey && [...e.key].length === 1) {
          press = { code: e.code, item: { type: 'key', key: e.key, code: e.code, modifiers: e.shiftKey ? ['shift'] : [] } }
        }
        return
      case 'keyup':
        if (press?.code === e.code) press = null
        return
      case 'beforeinput':
        return beforeInput(e)
      case 'input':
        return input()
      case 'compositionstart':
        return compositionStart(e)
      case 'compositionend':
        return compositionEnd(e)
      case 'tuna-post':
        return note(e.detail)
    }
  },
})
