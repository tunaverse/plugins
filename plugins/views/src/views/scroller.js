import { marksFrom, namesOf, countAt, lineNear } from 'views-marks'
import { read, placeOf, landing } from 'views-rows'
import { confirmed, displayed, isMade, postedInput, endedInput } from 'views-layer'
// A view tells its facts as soon as it is defined, through an action this
// module defines.
import 'views-input'

// Firefox lays out nothing taller than 17.9M px; past 2^24 Chromium shifts
// a held row a pixel at each correction.
const cap = 15e6
// Both engines lay out in 64ths of a pixel; a smaller shift is rounding.
const unit = 1 / 64

// The step from each measured row to the next, by the row's number, or
// from each measured piece of one line to the next. FIX is what the
// leading stand-in holds beyond its estimate so that what was in view
// stayed still.
class Sizes {
  at = new Map()
  sum = 0
  fix = 0
  scale = 1
  keys = null

  // A line with few pieces measured says little of its others, so its mean
  // starts at the mean of every piece the view has measured, PRIOR.
  constructor(prior) {
    this.prior = prior
  }

  set(i, step) {
    const old = this.at.get(i)
    if (old === undefined) this.keys = null
    else this.sum -= old
    this.at.set(i, step)
    this.sum += step
  }

  // Under a hand the mean is HELD, so every stand-in keeps the size per
  // row that the frozen scroll extents were laid out with, and the thumb
  // names the same row before and after a screen.
  mean() {
    if (this.held !== undefined) return this.held
    const all = this.prior?.() ?? 0
    const weight = all > 0 ? 8 : 0
    return this.at.size + weight > 0 ? (this.sum + weight * all) / (this.at.size + weight) : 0
  }

  sorted() {
    this.keys ??= Int32Array.from(this.at.keys()).sort()
    return this.keys
  }

  // Every size goes under the number TO gives its own, and is dropped
  // where TO gives null.
  renumber(to) {
    const was = this.at
    this.at = new Map()
    this.sum = 0
    this.keys = null
    for (const [i, step] of was) {
      const j = to(i)
      if (j !== null) this.set(j, step)
    }
  }

  first(a) {
    const keys = this.sorted()
    let lo = 0
    let hi = keys.length
    while (lo < hi) {
      const mid = (lo + hi) >> 1
      if (keys[mid] < a) lo = mid + 1
      else hi = mid
    }
    return lo
  }

  // The size of A to B: measured where they were, the mean elsewhere.
  span(a, b) {
    if (b <= a) return 0
    const keys = this.sorted()
    let sum = 0
    let measured = 0
    for (let k = this.first(a); k < keys.length && keys[k] < b; k++) {
      sum += this.at.get(keys[k])
      measured++
    }
    return sum + (b - a - measured) * this.mean()
  }

  // Which of A to B lies PX into them by the same sizes, and how far into
  // it, so a place named in a stand-in is where the stand-in's own size
  // puts it.
  find(a, b, px) {
    const keys = this.sorted()
    const mean = this.mean()
    let pos = 0
    let cur = a
    for (let k = this.first(a); k < keys.length && keys[k] < b; k++) {
      const gap = (keys[k] - cur) * mean
      if (px < pos + gap) break
      pos += gap
      const step = this.at.get(keys[k])
      if (px < pos + step) return { i: keys[k], f: (px - pos) / step }
      pos += step
      cur = keys[k] + 1
    }
    if (cur >= b) return { i: b - 1, f: 1 }
    if (mean <= 0) return { i: cur, f: 0 }
    const i = Math.min(b - 1, cur + Math.floor(Math.max(0, px - pos) / mean))
    return { i, f: Math.min(Math.max((px - pos - (i - cur) * mean) / mean, 0), 1) }
  }
}

// A large CSS length loses its fraction, which shifted a held row by up to
// 1.27 device px, so a stand-in's whole pixels are its size and the rest
// its margin. The style serializes a length past a million pixels to six
// digits, so the size written is kept here.
const written = new WeakMap()

function setStandIn(el, across, px) {
  if (written.get(el) === px) return
  written.set(el, px)
  const whole = Math.max(0, Math.floor(px))
  el.style.setProperty(across ? 'inline-size' : 'block-size', `${whole}px`)
  el.style.setProperty(across ? 'margin-inline-end' : 'margin-block-end', `${px - whole}px`)
}

function setStyle(el, name, value) {
  if (value === null) el.style.removeProperty(name)
  else if (el.style.getPropertyValue(name) !== value) el.style.setProperty(name, value)
}

const round = (share) => Math.round(share * 1e5) / 1e5

// Safari's offsets run past their ranges while it bounces, and a view
// may come to rest so. The server refuses a report with an offset across
// below 0, and the page would not tell that place again.
const within = (at, range) => Math.min(Math.max(at, 0), Math.max(0, range))

const sheet = new CSSStyleSheet()
sheet.replaceSync(`
  #scroller,
  #foot {
    isolation: isolate;
    flex: 1 1 auto;
    min-inline-size: 0;
    min-block-size: 0;
    position: relative;
    overflow: auto;
    /* The browser's own anchoring would hold whatever node it found, and
       the morph reuses nodes without ids for other text. */
    overflow-anchor: none;
    /* None of these is inherited, and the host's are what a theme sets. */
    scroll-padding: inherit;
    scrollbar-width: inherit;
    scrollbar-gutter: inherit;
    /* A wheel or swipe past a view's end does not go on to scroll what
       holds the view, such as the view it is drawn in. */
    overscroll-behavior-block: contain;
    overscroll-behavior-inline: auto;
    /* The gutter stands in the padding at the text's start, so every
       measure of the view's text, which reads the padding as holding
       none, starts after it. */
    padding-inline-start: calc(var(--views-padding-inline, 0px) + var(--views-gutter-size));
    padding-inline-end: var(--views-padding-inline, 0px);
  }

  /* What room there is goes to the foot first, up to its share, and then
     to the part that scrolls; but the part with the cursor keeps a line.
     Items shrink by their size, and the scrolled content's is many times
     the foot's, so the foot would all but vanish were it to shrink as
     fast. */
  #foot {
    flex: 0 1 auto;
    max-block-size: max(var(--views-foot-size, 40%), 1lh);
  }

  #scroller:has(+ #foot) {
    flex-shrink: 1000000000;
  }

  #foot.point,
  #scroller:has(+ #foot:not(.point)) {
    min-block-size: 1lh;
  }

  /* The content covers the scrolling box's padding box, its padding where
     that box's was, so a press anywhere but on the box's own scroll bars
     lands on content, and a press on a bar, overlay bars included, is
     told by its target alone. Its box is pinned under a hand, so no
     margin inside it may fall outside it and count in the scroll height
     on its own. It is the containing block of a line's gutter cells, so
     they scroll with the text both ways. A view drawn inside another's
     content, such as a prompt's list, keeps a gutter of its own. */
  #content,
  #foot-content {
    position: relative;
    display: flow-root;
    --views-scroll-bar-gutter: initial;
    margin-inline: calc(-1 * (var(--views-padding-inline, 0px) + var(--views-gutter-size)))
                   calc(-1 * var(--views-padding-inline, 0px));
    padding-inline: calc(var(--views-padding-inline, 0px) + var(--views-gutter-size))
                    var(--views-padding-inline, 0px);
  }

  #content {
    isolation: isolate;
    min-block-size: 100%;
  }

  /* What floats is in the box that scrolls, so a wheel or a finger over
     it scrolls the text under it, in a box of no height that stays at its
     edge: each floats from there, over the rows however they stack. */
  .float {
    position: sticky;
    z-index: 1;
    block-size: 0;
    inset-inline-start: 0;
    margin-inline: calc(-1 * (var(--views-padding-inline, 0px) + var(--views-gutter-size)))
                   calc(-1 * var(--views-padding-inline, 0px));
  }

  #float-start {
    inset-block-start: 0;
  }

  #float-end {
    inset-block-end: 0;
  }

  /* All of the foot is drawn, so its lines give its width. */
  :host(.nowrap) #foot-content {
    inline-size: max-content;
    min-inline-size: 100%;
  }

  /* The scroll range is at least as wide as the floor, with an empty box
     over the content: a minimum width would be the width text wraps at,
     a box with no height widens no range, and WebKit does not lay the
     content out again when only a padding in percent changes. */
  #content::after {
    content: "";
    position: absolute;
    inset-block: 0;
    inset-inline-start: 0;
    inline-size: var(--views-floor, 0px);
    visibility: hidden;
  }

  #cell {
    display: none;
    inline-size: 1ch;
    block-size: 1lh;
  }

  /* A caret is painted over the text, never laid out in it: an element
     between two characters changes how the text around it is shaped and
     where its rows break. The box covers what the content's floor does,
     so a caret shows as far as the view scrolls sideways, and clips what
     it holds, so no caret widens that range. */
  #carets,
  #ends,
  #foot-carets,
  #foot-ends {
    position: absolute;
    inset-block: 0;
    inset-inline-start: 0;
    inline-size: max(100%, var(--views-floor, 0px));
    overflow: clip;
    pointer-events: none;
  }

  #carets > i,
  #foot-carets > i {
    position: absolute;
    inline-size: var(--tuna-border-width-2, 2px);
    background: var(--views-cursor-other-background, var(--tuna-text-muted));
  }

  #carets > i[part~="primary"],
  #foot-carets > i[part~="primary"] {
    background: var(--tuna-cursor, CanvasText);
  }

  /* Where the region goes on past a line's end, its newline shows as
     a box after the line's last character, so an empty line it starts
     in is not lost. */
  #ends > i,
  #foot-ends > i {
    position: absolute;
    inline-size: var(--views-region-newline-size, 0.6ch);
    background: var(--tuna-region, Highlight);
  }

  /* Where lines do not wrap, text scrolled sideways is cut at one edge,
     where it starts: the strip keeps to the view's edge over everything
     the text holds, beside every row and below the last, in the colour
     the view stands on. */
  .edge {
    display: none;
    position: absolute;
    inset-block: 0;
    inset-inline-start: 0;
    inline-size: max(100%, var(--views-floor, 0px));
    z-index: 2;
    pointer-events: none;
  }

  :host(.nowrap) .edge {
    display: block;
  }

  .strip {
    position: sticky;
    inset-inline-start: calc(-1 * (var(--views-padding-inline, 0px) + var(--views-gutter-size)));
    inline-size: calc(var(--views-padding-inline, 0px) + var(--views-gutter-size));
    block-size: 100%;
    /* A sticky box stops at the end of the box around it, whose width the
       page may write only after a scrolled frame is painted. */
    margin-inline-end: calc(-infinity * 1px);
    background-color: var(--views-background, var(--tuna-surface, Canvas));
    cursor: default;
    pointer-events: auto;
  }

  /* Forced colours drop backgrounds, which are all a caret shows. */
  @media (forced-colors: active) {
    #carets > i,
    #foot-carets > i {
      forced-color-adjust: none;
      background: CanvasText;
    }

    #ends > i,
    #foot-ends > i {
      forced-color-adjust: none;
      background: Highlight;
    }
  }

  /* Rows drawn only to be read are laid out as wide as the view's own,
     under the same elements, where they take no room, show nothing and
     meet no pointer. The box is the containing block of what is placed
     in them, which it would not clip otherwise. */
  #measure {
    position: relative;
    block-size: 0;
    overflow: clip;
    visibility: hidden;
    pointer-events: none;
  }

  /* Text in the view's own font, sized by it alone, so a change of that
     font is seen though no box of the view changes size. */
  #font {
    position: absolute;
    inline-size: 0;
    block-size: 0;
    overflow: hidden;
    visibility: hidden;
  }

  #sample {
    position: absolute;
    white-space: pre;
  }

  #bar {
    inline-size: 4rem;
    block-size: 4rem;
    overflow: scroll;
  }
`)

const propNames = ['showing', 'edits', 'place', 'keep', 'asks', 'reach', 'question', 'carets', 'regions', 'pin', 'foot']

// A reading of the text in view is kept until the server has given back
// a later one: it is given back by a screen that may have been drawn
// before the server took the readings told since. So many told and not
// given back say the server takes none, and the oldest is dropped.
const mostPins = 16

// The region's text is coloured by a highlight the whole document
// shares, to which each view adds the stretches of its own text: a
// highlight colours text where it lies and adds no element to it.
const regionName = 'views-region'
// Text in a span drawn above the region keeps the background of the
// nearest element around it, up to that span, that has one. Where none
// has, it shows the region's and keeps its own colour: it goes to a
// highlight that gives the background alone.
const aboveName = 'views-region-above'
const aboveSelector = '[data-tuna-above]'

const sharedHighlight = (name) => {
  let shared = CSS.highlights.get(name)
  if (shared === undefined) CSS.highlights.set(name, shared = new Highlight())
  return shared
}

// How many frames running the element waits for a listener to post its
// facts, or for what it holds to stop moving.
const patience = 120

// Every ask the server takes changes the host, so an ask the host has
// not changed after is one the server may never have had: its post was
// lost, or came after newer ones. It is raised again after this long,
// twice the second the server waits for a missing input, and this many
// times.
const askWait = 2000
const mostAsks = 3

function readProps(host) {
  const fail = (name) => {
    throw new Error(`tuna-scroller: the attribute ${name} is ${JSON.stringify(host.getAttribute(name))}`)
  }
  const number = (name, ok) => {
    const text = host.getAttribute(name)
    const n = text === null || text.trim() === '' ? NaN : Number(text)
    return ok(n) ? n : fail(name)
  }
  const object = (name, absent) => {
    const text = host.getAttribute(name)
    if (text === null && absent !== undefined) return absent
    let value = null
    try {
      value = JSON.parse(text)
    } catch (e) {}
    return value !== null && typeof value === 'object' && !Array.isArray(value) ? value : fail(name)
  }
  const numbered = (name, absent) => {
    const value = object(name, absent)
    return Number.isInteger(value.n) ? value : fail(name)
  }
  return {
    showing: host.getAttribute('showing') ?? fail('showing'),
    asks: number('asks', (n) => Number.isInteger(n) && n >= 0),
    reach: number('reach', (n) => Number.isFinite(n) && n > 0),
    place: place(),
    keep: keep(),
    edits: object('edits'),
    question: question(),
    carets: carets(),
    regions: regions(),
    pin: pin(),
    foot: foot(),
  }
  function foot() {
    const value = object('foot', { rows: 0, from: 0, point: false })
    return Number.isInteger(value.rows) && value.rows >= 0 && Number.isInteger(value.from) && typeof value.point === 'boolean' ? value : fail('foot')
  }
  function place() {
    const value = numbered('place')
    const across = (x) => x === undefined || Number.isFinite(x)
    return across(value.x) && across(value.home) && across(value.from?.x) ? value : fail('place')
  }
  function keep() {
    const value = numbered('keep', { n: 0 })
    const range = value.range
    return range === undefined || (Array.isArray(range) && range.length === 3 && range.every(Number.isInteger)) ? value : fail('keep')
  }
  function pin() {
    if (host.getAttribute('pin') === null) return null
    const value = object('pin')
    const to = value.to
    return Number.isInteger(value.n) && Array.isArray(to) && Number.isInteger(to[0]) && (to[1] === 1 || to[1] === -1) ? value : fail('pin')
  }
  // The stretches come in order and apart, each from a position up to
  // a later one.
  function regions() {
    if (host.getAttribute('regions') === null) return { text: [], ends: [] }
    const value = object('regions')
    const { text, ends } = value
    let last = 0
    const stretch = (r) => {
      const ok = Array.isArray(r) && r.length === 2 && Number.isInteger(r[0]) && Number.isInteger(r[1]) && last <= r[0] && r[0] < r[1]
      if (ok) last = r[1]
      return ok
    }
    return Array.isArray(text) && text.every(stretch) && Array.isArray(ends) && ends.every((p) => Number.isInteger(p) && p >= 0) ? value : fail('regions')
  }
  function carets() {
    const text = host.getAttribute('carets')
    if (text === null) return []
    let value = null
    try {
      value = JSON.parse(text)
    } catch (e) {}
    const caret = (c) => Array.isArray(c) && Number.isInteger(c[0]) && (c[1] === 1 || c[1] === -1) && typeof c[2] === 'boolean'
    return Array.isArray(value) && value.every(caret) ? value : fail('carets')
  }
  function question() {
    if (host.getAttribute('question') === null) return null
    const value = object('question')
    return Number.isInteger(value.q) && typeof value.kind === 'string' ? value : fail('question')
  }
}

const overlap = (a, b) => Math.min(a.right, b.right) - Math.max(a.left, b.left) > 0 && Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top) > 0

// The element around EL in the tree as it is laid out: a slot's box
// holds what is slotted into it, and a shadow tree lies in its host.
const around = (el) => el.assignedSlot ?? el.parentElement ?? (el.getRootNode() instanceof ShadowRoot ? el.getRootNode().host : null)

// The part of the window in which what EL holds can show: the window,
// cut by every box around EL that clips what leaves it. KNOWN keeps each
// element's part while one question is answered. An inline box clips
// nothing, whatever its overflow, and has a client width of 0.
function opening(el, known) {
  if (el === null || el === document.documentElement || el === document.body) {
    return { left: 0, top: 0, right: window.innerWidth, bottom: window.innerHeight }
  }
  let box = known.get(el)
  if (box !== undefined) return box
  box = opening(around(el), known)
  const c = getComputedStyle(el)
  const r = el.getBoundingClientRect()
  const clips = (overflow) => c.display !== 'inline' && overflow !== 'visible'
  if (clips(c.overflowX)) {
    box = { ...box, left: Math.max(box.left, r.left + el.clientLeft), right: Math.min(box.right, r.left + el.clientLeft + el.clientWidth) }
  }
  if (clips(c.overflowY)) {
    box = { ...box, top: Math.max(box.top, r.top + el.clientTop), bottom: Math.min(box.bottom, r.top + el.clientTop + el.clientHeight) }
  }
  known.set(el, box)
  return box
}

// An element laid out with no box of its own, as display: contents
// gives, shows where an element inside it shows.
function shows(el, known) {
  const boxes = el.getClientRects()
  if (boxes.length === 0) return [...el.children].some((child) => shows(child, known))
  const box = opening(around(el), known)
  return [...boxes].some((r) => overlap(r, box))
}

function start(host, root) {
  const scroller = root.getElementById('scroller')
  const content = root.getElementById('content')
  const text = root.getElementById('text')
  const cellBox = root.getElementById('cell')
  const caretBox = root.getElementById('carets')
  const endBox = root.getElementById('ends')
  const sample = root.getElementById('sample')
  const bar = root.getElementById('bar')
  let props = null
  // View lengths asked for beyond each edge, and the least left drawn there
  // before asking again.
  const ask = () => props.reach
  const near = () => props.reach / 2
  const doc = () => host.children[1]
  // The rows drawn below the part that scrolls, in a box of their own
  // while there are any. The page holds all of them, so none of what
  // sizes, asks for or places rows is told of them but how many they are.
  const footLines = () => (host.children[3]?.slot === 'foot' ? host.children[3] : null)
  const parts = () => (footLines() === null ? [doc()] : [doc(), footLines()])
  let foot = null
  let footKey = ''
  let footHand = false
  // The stand-ins and the lines between them are the host's first three
  // children, in that order; what follows them is not the scroller's.
  const live = () => props !== null && host.children.length >= 3

  let rows = new Sizes()
  let lines = new Map()
  let pieces = { sum: 0, n: 0 }
  let widest = 0
  let basis = null
  let version
  let total = null
  let hand = false
  let pinned = false
  let pressed = false
  let scrolling = false
  let touches = 0
  let guest = null
  let known = { top: 0, left: 0, height: 0, width: 0, boxHeight: 0, boxWidth: 0 }
  let held = null
  // The readings of the text in view told to the server and not yet
  // outdated: each with the position its first row of text starts at
  // and the side of a wrap that is on, the mark of the text the position
  // is counted in, where the row stood below the view's corner, and the
  // offset then. ALONG moves
  // with what the page itself writes to keep things still, so the offset
  // less it is how far the reader has scrolled.
  let pins = []
  let pinCount = 0
  let pinKey = ''
  let holding = false
  let placed = null
  // The offset across at which the view was left: where this page's
  // own rest or step left it, or where the place Tuna drew says it was
  // left. A place gives it apart from the offset to lay, since
  // following may have taken the view elsewhere since, and an element
  // that starts there must still go back as the one before it would.
  let placedAcross = 0
  // The placement a step carried out and the share of it the view went,
  // across and along, kept until the next placement: a question about
  // the step may be asked more than once.
  let stepped = null
  let answered = null
  let again = 0
  let asks = 0
  let askedAtRest = false
  let kept = 0
  let armed = false
  let owed = false
  // Facts cost a measurement of the rows Tuna drew, so only a frame that
  // owes them tells any; the page's own text owes none.
  let due = true
  let cellsTold = ''
  let unseen = true
  let asked = false
  let told = ''
  let frame = 0

  let meanPieceHeld = null
  const meanPiece = () => meanPieceHeld ?? (pieces.n > 0 ? pieces.sum / pieces.n : 0)
  const sizesOf = (line) => {
    let t = lines.get(line.n)
    if (t === undefined) lines.set(line.n, t = new Sizes(meanPiece))
    return t
  }

  const offset = () => scroller.scrollTop
  const offsetAcross = () => scroller.scrollLeft
  const extent = () => scroller.scrollHeight
  const extentAcross = () => scroller.scrollWidth
  const length = () => scroller.clientHeight
  const lengthAcross = () => scroller.clientWidth
  const outer = () => scroller.offsetHeight
  const footSize = () => foot?.box.offsetHeight ?? 0

  // Positions are read against the view's own corner, so they are where
  // the reader sees a thing.
  function corner() {
    const r = scroller.getBoundingClientRect()
    return { x: r.left + scroller.clientLeft, y: r.top + scroller.clientTop }
  }

  // The box's own line and cell are lengths the stylesheet gives an
  // element of its own as its size: a length in lh or ch computes to
  // pixels there though the element has no box.
  function cell() {
    const c = getComputedStyle(cellBox)
    return { ch: parseFloat(c.inlineSize), lh: parseFloat(c.blockSize) }
  }

  // Where text shows from, across: past the box's own padding, in which
  // the gutter stands over what is scrolled under it, and past what the
  // view says covers the text's start.
  const textEdge = () => (parseFloat(getComputedStyle(scroller).paddingLeft) || 0) + (parseFloat(getComputedStyle(host).getPropertyValue('--views-covered-size')) || 0)

  // How far from each edge a followed element is kept: the box's scroll
  // padding, at most a quarter of the box, so that two margins never
  // meet. The room at the text's start shows no text however little is
  // left beside it, so it counts whole.
  function padding(box = scroller) {
    const c = getComputedStyle(box)
    const within = (px, size) => Math.min(parseFloat(px) || 0, size / 4)
    const strip = textEdge()
    const room = Math.max(0, box.clientWidth - strip)
    return {
      top: within(c.scrollPaddingTop, box.clientHeight), bottom: within(c.scrollPaddingBottom, box.clientHeight),
      left: strip + within(parseFloat(c.scrollPaddingLeft) - strip, room), right: within(c.scrollPaddingRight, room),
    }
  }

  // A row laid out by its children alone has no box of its own, so it
  // starts where its first descendant that has one does. One that draws
  // nothing has none: null.
  function boxed(el) {
    if (el.getClientRects().length > 0) return el
    for (const inner of el.querySelectorAll('*')) if (inner.getClientRects().length > 0) return inner
    return null
  }

  // A piece that flows downward starts where its first row of text does.
  function edgeOf(el, across, o) {
    return edgeOfBox(boxed(el) ?? el, across, o)
  }

  function edgeOfBox(box, across, o) {
    return across ? box.getBoundingClientRect().left - o.x : (box.getClientRects()[0] ?? box.getBoundingClientRect()).top - o.y
  }

  // Which way a cut line's pieces run is the browser's to say: the
  // line's own style, which nothing drawn names. Where the view's lines
  // wrap, a cut line has no stand-ins and its pieces are rows, even those of
  // a line whose own style keeps it from wrapping.
  function flows(line) {
    const space = getComputedStyle(line).whiteSpace
    return (space !== 'pre' && space !== 'nowrap') || line.querySelector(':scope > .view-spacer') === null
  }

  // A row that draws nothing takes no room where the row after it starts:
  // its own rect is all zeros, which is the page's corner.
  function startAt(l, k, o) {
    for (; k < l.els.length; k++) {
      const box = boxed(l.els[k])
      if (box !== null) return edgeOfBox(box, l.across, o) - (l.inset?.[k] ?? 0)
    }
    return edgeOf(l.trail, l.across, o)
  }

  function list(l, o) {
    l.starts = new Array(l.els.length + 1)
    for (let k = 0; k <= l.els.length; k++) l.starts[k] = startAt(l, k, o)
    l.hi = l.lo + l.els.length
    l.total = l.hi + +l.trail.dataset.tunaCount
    l.leadStart = edgeOf(l.lead, l.across, o)
    return l
  }

  // Which stand-in is which is its place in the markup: first and third
  // of the host's children, first and last in a line cut across.
  function scan() {
    const o = corner()
    const found = []
    // A row belongs to the nearest scroller around it: what lies in a
    // scroller inside this one is that one's.
    const inner = new Set(host.querySelectorAll(host.localName))
    const own = (el) => {
      for (let e = el.parentElement; e !== host; e = e.parentElement) if (inner.has(e)) return false
      return true
    }
    for (const el of doc().querySelectorAll('[data-tuna-row], [data-tuna-piece]')) {
      if ((inner.size > 0 && !own(el)) || isMade(el)) continue
      if (el.hasAttribute('data-tuna-row')) found.push({ el, n: +el.dataset.tunaRow, pieces: [] })
      else found[found.length - 1].pieces.push(el)
    }
    const els = []
    const inset = []
    const lines = []
    let lo = null
    for (const row of found) {
      const down = row.pieces.length > 0 && flows(row.el)
      lo ??= down ? row.n + +row.pieces[0].dataset.tunaPiece : row.n
      if (down) {
        // A piece's own box is its text's, which begins below the top of
        // the row of text it starts in by half the space between rows.
        // The line's box begins with its first piece's row of text, so
        // the two give that space.
        const half = edgeOf(row.pieces[0], false, o) - edgeOf(row.el, false, o)
        for (const piece of row.pieces) {
          els.push(piece)
          inset.push(half)
        }
        continue
      }
      els.push(row.el)
      inset.push(0)
      if (row.pieces.length === 0) continue
      const r = row.el.getBoundingClientRect()
      lines.push(list({ els: row.pieces, lo: +row.pieces[0].dataset.tunaPiece, lead: row.el.firstElementChild, trail: row.el.lastElementChild,
                        across: true, n: row.n, top: r.top - o.y, bottom: r.bottom - o.y,
                        slid: boxesAround(row.el).reduce((x, box) => x + box.scrollLeft, 0) }, o))
    }
    return list({ els, inset, lo, lead: host.children[0], trail: host.children[2], across: false, lines }, o)
  }

  const inView = (line, from = 0) => line.bottom > from && line.top < from + scroller.clientHeight

  function measureList(l, t, all) {
    for (let k = 0; k < l.els.length; k++) {
      const step = l.starts[k + 1] - l.starts[k]
      if (all !== undefined) {
        const old = t.at.get(l.lo + k)
        all.sum += step - (old ?? 0)
        if (old === undefined) all.n++
      }
      t.set(l.lo + k, step)
    }
  }

  function measure(s) {
    measureList(s, rows)
    for (const line of s.lines) measureList(line, sizesOf(line), pieces)
  }

  function sizeStandIns(s) {
    let lead = rows.span(0, s.lo)
    let trail = rows.span(s.hi, s.total)
    rows.scale = 1
    const drawn = s.starts[s.els.length] - s.starts[0]
    if (lead + trail + drawn > cap) {
      rows.scale = Math.max(0, cap - drawn) / (lead + trail)
      lead *= rows.scale
      trail *= rows.scale
    }
    setStandIn(s.lead, false, lead + rows.fix)
    setStandIn(s.trail, false, trail)
    for (const line of s.lines) {
      const t = sizesOf(line)
      setStandIn(line.lead, true, t.span(0, line.lo) + t.fix)
      setStandIn(line.trail, true, t.span(line.hi, line.total))
    }
  }

  // Which of the drawn things that start at STARTS holds P.
  function under(starts, p) {
    let a = 0
    let b = starts.length - 2
    while (a < b) {
      const mid = (a + b + 1) >> 1
      if (starts[mid] <= p) a = mid
      else b = mid - 1
    }
    return a
  }

  // Which of the list L lies at P along it, and how far into it P lies.
  // In a stand-in it is the one the stand-in's own sizes put there.
  function childAt(l, t, p) {
    const s = l.starts
    const last = s.length - 1
    if (p < s[0] && l.lo > 0) return { ...t.find(0, l.lo, Math.max(0, p - l.leadStart - t.fix) / t.scale), blank: true }
    if (p >= s[last] && l.hi < l.total) return { ...t.find(l.hi, l.total, (p - s[last]) / t.scale), blank: true }
    const a = under(s, p)
    const size = s[a + 1] - s[a]
    return { i: l.lo + a, f: size > 0 ? Math.min(Math.max((p - s[a]) / size, 0), 1) : 0 }
  }

  // Read anew: a stand-in or the offset may have been written since the
  // scan.
  function box(l, i) {
    const k = i - l.lo
    if (k < 0 || k >= l.els.length) return null
    const o = corner()
    const start = startAt(l, k, o)
    return { start, size: startAt(l, k + 1, o) - start }
  }

  // As plain HTML shows, at a point as far along the view as the thumb is
  // along its track, the content at the thumb's share of the whole.
  function keptPoint() {
    const share = (at, max) => (max > 0 ? at / max : 0)
    return { along: share(offset(), extent() - length()) * length(), across: share(offsetAcross(), extentAcross() - lengthAcross()) * lengthAcross() }
  }

  // What the reader sees now: the row at the top edge, and in each line
  // cut across in view the piece at the left edge, with where each
  // stands, so it can be held there. Three cases lay a thing at a point
  // instead. Where an edge lies in a stand-in, the row or piece the
  // stand-in's sizes name at the kept point goes to that point once it
  // is drawn. And a thumb held at either end of its track shows the
  // content's end or start, as plain HTML does, whatever the estimate
  // beside it.
  function capture(s) {
    const kept = keptPoint()
    const range = extent() - length()
    const atEnd = range > 0 && offset() >= range - 1
    const top = childAt(s, rows, 0)
    // A hand on a scroller inside this one holds the row that scroller
    // is in, so the box under the hand stays where it is.
    const holder = guest === null ? -1 : s.els.findIndex((el) => el.contains(guest))
    let lay = null
    if (holder >= 0) lay = { i: s.lo + holder, f: 0, at: s.starts[holder] }
    // Safari's offset runs past the range while it bounces, and the
    // content's end is then above the box's by as much.
    else if (hand && atEnd) lay = { i: s.total - 1, f: 1, at: length() - Math.max(0, offset() - range), edge: 'end' }
    else if (hand && range > 0 && offset() <= 0) lay = { i: 0, f: 0, at: 0, edge: 'start' }
    else if (top.blank) lay = { ...childAt(s, rows, kept.along), at: kept.along }
    const left = new Map()
    for (const line of s.lines) {
      if (!inView(line)) continue
      const t = sizesOf(line)
      const c = childAt(line, t, 0)
      let named = null
      if (hand && offsetAcross() + line.slid <= 0) {
        named = { i: 0, f: 0, at: 0, start: true }
      } else if (c.blank) {
        const k = childAt(line, t, kept.across)
        named = k.blank ? { i: k.i, f: k.f, at: kept.across } : { i: c.i, f: c.f, at: 0 }
      }
      left.set(line.n, { i: c.i, f: c.f, at: c.blank ? 0 : line.starts[c.i - line.lo], named, slid: line.slid })
    }
    held = {
      top, left, lay, basis,
      lo: s.lo, starts: s.starts, edits: [],
      size: outer(),
      foot: footSize(),
      last: offset() >= range - 1,
      at: top.blank ? 0 : s.starts[top.i - s.lo],
      along: offset(), across: offsetAcross(),
      // At the end of its range a view is at its end though the last
      // rows are not drawn yet: their screen may come after the hand
      // has let go. With the last row drawn the end is a place like any
      // other, and only a view kept at its end follows what is added.
      end: atEnd && s.hi < s.total,
      start: offset() <= 0 && s.lo === 0,
    }
  }

  // What the page writes is no scroll of the hand's, so what is held
  // is then held from the offset written. FROM is the offset before the
  // page unpinned: with the pin gone the range may end before it, and
  // the browser's move to that end is the page's doing too.
  function write(along, across, from) {
    const was = { along: from ?? offset(), across: offsetAcross() }
    if (along !== undefined) scroller.scrollTop = along
    if (across !== undefined) scroller.scrollLeft = across
    known = look()
    if (held !== null) {
      held.along += offset() - was.along
      held.across += offsetAcross() - was.across
    }
    if (holding) for (const pin of pins) pin.along += offset() - was.along
  }

  // A scroll to an offset the page did not write is a hand's, unless
  // the browser made it: when the range shrinks under the offset, the
  // browser moves the offset down by no more than the range shrank, and
  // sends no scrollend after it. The range is the extent less the box,
  // and shrinks as either changes; where it ends is the browser's to
  // work out: a gutter kept for scroll bars it hides counts in it.
  const scrolled = (now, was, extent, before, box, boxBefore) =>
    Math.abs(now - was) >= 0.5 && !(now < was && before - extent + box - boxBefore >= was - now - 1)
  const byHand = () => scrolled(scroller.scrollTop, known.top, scroller.scrollHeight, known.height, scroller.clientHeight, known.boxHeight)
    || scrolled(scroller.scrollLeft, known.left, scroller.scrollWidth, known.width, scroller.clientWidth, known.boxWidth)
  const look = () => ({ top: scroller.scrollTop, left: scroller.scrollLeft, height: scroller.scrollHeight, width: scroller.scrollWidth,
                        boxHeight: scroller.clientHeight, boxWidth: scroller.clientWidth })

  // A screen that draws fewer rows above leaves the content shorter
  // until the stand-ins have their sizes again, and the browser moves an
  // offset past the content's end back to it. Its scroll event comes
  // later, when the range is back, and would be taken for a hand's: so
  // the offsets are looked at here, while the range is the short one.
  function clamped() {
    if (hand || byHand()) return
    if (held !== null) {
      held.along += offset() - known.top
      held.across += offsetAcross() - known.left
    }
    for (const pin of pins) pin.along += offset() - known.top
    known = look()
  }

  // Under a hand the view and its content keep their boxes on both axes:
  // Chromium drops a thumb drag's move whenever the scroll length
  // changes, even by a pixel, and never regains it. The content takes
  // the whole scroll extent, which a block that never wraps or the floor
  // may carry past the content's own box, and what lies past the pinned
  // size is clipped. The document keeps its own width, or its text would
  // wrap at the extent.
  const pinNames = ['box-sizing', 'block-size', 'inline-size', 'overflow', 'flex']

  function pin() {
    if (pinned) return
    const outer = scroller.getBoundingClientRect()
    const inner = content.getBoundingClientRect()
    const wrapped = text.getBoundingClientRect()
    pinned = true
    meanPieceHeld = meanPiece()
    rows.held = rows.mean()
    for (const t of lines.values()) t.held = t.mean()
    setStyle(scroller, 'box-sizing', 'border-box')
    setStyle(scroller, 'block-size', `${outer.height}px`)
    setStyle(scroller, 'inline-size', `${outer.width}px`)
    setStyle(scroller, 'flex', 'none')
    setStyle(content, 'box-sizing', 'border-box')
    setStyle(content, 'block-size', `${inner.height}px`)
    // scrollWidth is rounded up to a whole pixel, so with nothing to scroll
    // sideways it can exceed the room by a fraction, which macOS shows as
    // a sideways bar for as long as the hand scrolls.
    const across = scroller.scrollWidth > scroller.clientWidth ? scroller.scrollWidth : inner.width
    setStyle(content, 'inline-size', `${Math.max(inner.width, across)}px`)
    setStyle(content, 'overflow', 'clip')
    setStyle(text, 'box-sizing', 'border-box')
    setStyle(text, 'inline-size', `${wrapped.width}px`)
  }

  function thaw() {
    meanPieceHeld = null
    rows.held = undefined
    for (const t of lines.values()) t.held = undefined
  }

  function unpin() {
    if (!pinned) return
    pinned = false
    for (const name of pinNames) {
      scroller.style.removeProperty(name)
      content.style.removeProperty(name)
      text.style.removeProperty(name)
    }
  }

  // The scroll range is as wide as the widest thing this page has laid
  // out, a line cut across counting what its stand-ins stand for, and
  // never narrower than where the reader is, so the sideways place holds
  // when the widest row is not drawn. The floor is a custom property the
  // stylesheet gives to an empty box, never a size of the box text wraps
  // in.
  function reach(extra) {
    widest = Math.max(widest, doc().scrollWidth)
    // A floor laid past the range would widen it by the bounce for good.
    const left = within(scroller.scrollLeft, scroller.scrollWidth - scroller.clientWidth)
    const size = Math.ceil(Math.max(widest, extra ?? left + scroller.clientWidth))
    setStyle(content, '--views-floor', size > scroller.clientWidth ? `${size}px` : null)
  }

  // The room a scroll bar takes from a box inside the view, none where bars
  // lie over what they scroll, is told to the box's own styles, which
  // cannot measure it.
  function sizeBar() {
    const size = bar.offsetHeight - bar.clientHeight
    for (const el of foot === null ? [content] : [content, foot.content]) setStyle(el, '--views-scroll-bar-size', size > 0 ? `${size}px` : null)
  }

  // Sizes measured under another document, width or wrapping say nothing
  // of what is drawn now.
  function forget() {
    const { ch, lh } = cell()
    const b = `${props.showing} ${host.className} ${lengthAcross()} ${ch} ${lh}`
    if (b === basis) return
    const other = basis !== null && !basis.startsWith(`${props.showing} `)
    basis = b
    rows = new Sizes()
    lines = new Map()
    pieces = { sum: 0, n: 0 }
    widest = 0
    forgetPins()
    // A hand on the old document says nothing of where to show this
    // one, and until this one is placed the view shows nothing.
    if (other) {
      held = null
      hand = false
      pressed = false
      guest = null
      unseen = true
      placedAcross = 0
      footHand = false
      foot?.box.scrollTo(0, 0)
    }
  }

  // Move what is drawn by SHIFT. Along the rows, the offset takes the move, in
  // whole pixels, the only offsets either engine keeps; under a hand the
  // stand-in above takes it instead, since a write to the offset ends a
  // fling in Safari and drops a thumb drag's move in Chromium. Sideways
  // each line cut across has its own content, so its own leading
  // stand-in takes it.
  let moved = false
  function move(s, shift) {
    if (Math.abs(shift) < unit) return
    moved = true
    if (hand) {
      rows.fix -= shift
      setStandIn(s.lead, false, (written.get(s.lead) ?? 0) - shift)
      return
    }
    const from = offset()
    const exact = from + shift
    const whole = Math.max(0, Math.round(exact))
    unpin()
    if (whole > 0) setStandIn(s.lead, false, (written.get(s.lead) ?? 0) - (exact - whole))
    write(whole, undefined, from)
  }

  // Across, the view's padding lies between its corner and where a
  // line's text starts, and no offset takes it up: a line drawn from its
  // first piece is laid by having nothing before it.
  function moveAcross(line, shift) {
    if (line.lo === 0) return start(line, sizesOf(line))
    if (Math.abs(shift) < unit) return
    moved = true
    sizesOf(line).fix -= shift
    setStandIn(line.lead, true, (written.get(line.lead) ?? 0) - shift)
  }

  // A list drawn from its first has nothing before it.
  function start(l, t) {
    if (l.lo > 0) return
    t.fix = 0
    setStandIn(l.lead, l.across, 0)
  }

  // The number that the row seen K after the first drawn has now.
  function renumbered(k) {
    let n = held.lo + k
    for (const to of held.edits) if (n !== null) n = to(n)
    return n
  }

  function numberWhenTaken(k) {
    let n = held.lo + k
    for (const to of held.edits) {
      const next = to(n)
      if (next === null) break
      n = next
    }
    return n
  }

  // Put back what CAPTURE found. What stood at an edge keeps its pixels
  // there; when the sizes were forgotten since, as after a resize, it
  // keeps its share past the edge instead, since it may have another
  // size.
  function hold(s) {
    if (held === null) return
    holding = true
    try {
      holdAll(s)
    } finally {
      holding = false
    }
  }

  const inFoot = (el) => footLines()?.contains(el) === true

  const rowTop = (pos, side) => {
    const c = read(rowsNear(ownMarks(), pos), 0, foreign).caret(pos, side)
    return c === null || inFoot(c.el) ? null : c.top - corner().y
  }

  // The reading the server gave back, where the text has changed since
  // the page made it: where the first row of text it named is now, and
  // where that row should stand, which is where it stood less what the
  // reader has scrolled since. From then the reading names the text as
  // it is now. AGAIN says what is held was laid by it already: a second
  // look in the same screen finds the row where the first one laid it.
  function givenPin(again) {
    const given = props.pin
    if (given === null) return null
    const told = pins.find((pin) => pin.n === given.n)
    const at = host.getAttribute('data-tuna-at')
    if (told === undefined || (told.at === at && !again)) return null
    const [pos, side] = given.to
    const top = rowTop(pos, side)
    if (top === null) return null
    told.at = at
    told.pos = pos
    told.side = side
    return { top, at: told.y - (offset() - told.along) }
  }

  function forgetPins() {
    pins = []
    pinKey = ''
  }

  // A screen may lay the same text out otherwise, as when it draws more
  // of a cut line above, so where a reading's row stands is read again
  // once the screen is settled: of the newest reading, and of the one
  // the server last gave back.
  function refreshPins() {
    const at = host.getAttribute('data-tuna-at')
    const newest = pins[pins.length - 1]
    for (const pin of pins) {
      if (pin.at !== at || (pin !== newest && pin.n !== props.pin?.n)) continue
      const top = rowTop(pin.pos, pin.side)
      if (top === null) continue
      pin.y = top
      pin.along = offset()
    }
  }

  function holdAll(s) {
    const scrolledY = offset() - held.along
    const resized = held.basis !== basis
    const lay = held.lay
    if (tailing() && !hand) {
      const from = offset()
      unpin()
      write(extent(), undefined, from)
    } else if (held.last && !hand && held.foot !== footSize()) {
      // The foot takes its room from the end of what is shown, which is
      // what a reader at the end reads.
      const from = offset()
      unpin()
      write(extent(), undefined, from)
      moved ||= offset() !== from
    } else if (held.start && !hand) {
      // At offset 0 with nothing undrawn above, nothing above can change.
    } else if (held.end && !hand && !resized && held.size === outer()) {
      // A view at the end of its range, with rows still to come below,
      // stays there. When the view's own box changed size plain HTML
      // keeps the offset, so the row at the top edge is held as
      // anywhere else.
      const from = offset()
      unpin()
      write(extent(), undefined, from)
    } else if (lay?.edge === 'start') {
      start(s, rows)
    } else if (lay !== null) {
      const b = box(s, lay.i)
      if (b !== null) move(s, b.start + lay.f * b.size - (lay.at - scrolledY))
    } else if (resized) {
      const b = box(s, held.top.i)
      if (b !== null) move(s, b.start + held.top.f * b.size)
    } else {
      // Once the hand has scrolled, another row is at the top edge than
      // when the rows were last seen, and a row between the two that has
      // changed size since would move it. So what is held is the row
      // the scroll has brought to the edge, by where the rows stood then.
      // An edit since may have taken that row: the next one down is
      // then the first thing the reader still has.
      // Where the row at the edge is itself other text since, as a
      // piece of a cut line is after an edit before it in its line, or
      // the page cannot tell, the text the server gave back is laid
      // where the reader had it: the rows hold nothing of it.
      let k = under(held.starts, scrolledY)
      const pin = held.unknown || renumbered(k) === null ? givenPin(held.pinned === true) : null
      if (pin !== null) {
        held.pinned = true
        move(s, pin.top - pin.at)
      } else {
        const edge = k
        while (k < held.starts.length - 2 && renumbered(k) === null) k++
        // Where an edit took every row from the edge on, as a rewrite
        // of the whole text does, the row that has the edge row's
        // number is held: plain HTML keeps a box's offset when its
        // content is replaced, and a shorter screen drawn meanwhile
        // has let the browser move it.
        if (renumbered(k) === null) k = edge
        const b = box(s, renumbered(k) ?? numberWhenTaken(k))
        if (b !== null) move(s, b.start - (held.starts[k] - scrolledY))
      }
    }
    for (const line of s.lines) {
      const was = held.left.get(line.n)
      if (was === undefined) continue
      const named = was.named
      const scrolledX = offsetAcross() - held.across + line.slid - was.slid
      if (named?.start) {
        start(line, sizesOf(line))
      } else if (named !== null) {
        const b = box(line, named.i)
        if (b !== null) moveAcross(line, b.start + named.f * b.size - (named.at - scrolledX))
      } else {
        const b = box(line, was.i)
        if (b !== null) moveAcross(line, resized ? b.start + was.f * b.size : b.start - (was.at - scrolledX))
      }
    }
  }

  // What a scroller inside this one holds is that one's to read.
  const foreign = (el) => el.localName === host.localName

  // The boxes around EL inside the view that scroll across themselves,
  // as a block of code or a wide table does, from the innermost out. KNOWN
  // keeps each element's while one question is answered.
  function boxesAround(el, known = new Map()) {
    if (el === null || el === host) return []
    let boxes = known.get(el)
    if (boxes === undefined) {
      boxes = boxesAround(el.parentElement, known)
      if (el.clientWidth > 0 && el.scrollWidth > el.clientWidth && /auto|scroll/.test(getComputedStyle(el).overflowX)) boxes = [el, ...boxes]
      known.set(el, boxes)
    }
    return boxes
  }

  function windowOf(box) {
    const left = box.getBoundingClientRect().left + box.clientLeft
    return [left, left + box.clientWidth]
  }

  // The part of A to B, counted from LEFT, that the boxes around EL show:
  // the view never scrolls to what one of them hides, nor to give a margin
  // to what stands at the edge of one that shows whole.
  function shownAcross(el, [a, b], left) {
    for (const box of boxesAround(el)) {
      const [lo, hi] = windowOf(box).map((x) => x - left)
      if (lo >= textEdge() && hi <= scroller.clientWidth) return [-Infinity, Infinity]
      a = Math.min(Math.max(a, lo), hi - 2)
      b = Math.max(Math.min(b, hi), lo + 2)
    }
    return [a, b]
  }

  // Where each box was left by this page. An offset that differs is a
  // hand's, which wins until something else is kept in view.
  const slides = new WeakMap()
  let slidByHand = false

  // The boxes around EL are scrolled so that they show what SPAN reads,
  // by the least move, or at the box's start where it shows there. As in
  // showAcross, what keeps its place while a box scrolls is left there.
  // True where a box was scrolled.
  function showInBoxes(el, span) {
    let moved = false
    for (const box of boxesAround(el)) {
      const c = getComputedStyle(box)
      const pad = (px) => Math.min(parseFloat(px) || 0, box.clientWidth / 4)
      const [lo, hi] = windowOf(box)
      const range = [lo + pad(c.scrollPaddingLeft), hi - pad(c.scrollPaddingRight)]
      const [a, b] = span()
      const by = least(a, b, ...range)
      if (by === 0) continue
      const at = box.scrollLeft
      box.scrollLeft = by < 0 && b + at <= range[1] ? 0 : by > 0 ? Math.ceil(at + by) : Math.floor(at + by)
      if (Math.abs(least(...span(), ...range)) >= Math.abs(by)) box.scrollLeft = at
      slides.set(box, box.scrollLeft)
      moved ||= box.scrollLeft !== at
    }
    return moved
  }

  // The marks the view's own lines hold, in the order of their
  // positions. A node the foot starts inside is drawn around the foot
  // again, and its mark there names a position before rows above.
  function ownMarks() {
    const marks = parts().length === 1 ? doc().querySelectorAll('[data-tuna-at]')
      : [...doc().querySelectorAll('[data-tuna-at]'), ...[...footLines().querySelectorAll('[data-tuna-at]')].filter((el) => !(placeOf(el)?.at < props.foot.from))]
    if (parts().every((lines) => lines.querySelector(host.localName) === null)) return marks
    return [...marks].filter((el) => {
      for (let e = el.parentElement; e !== host; e = e.parentElement) if (foreign(e)) return false
      return true
    })
  }

  // The row that holds a position, and the one after it, where a
  // position no row holds is shown: the last mark at or before the
  // position is found by halving, and a mark that names no position
  // stands where the one before it does. SHIFT reads positions as the
  // page shows them, as rows.js's read does.
  function rowsNear(marks, pos, shift) {
    const at = (i) => {
      for (; i >= 0; i--) {
        const place = placeOf(marks[i])
        if (place !== null) return shift === undefined ? place.at : shift(place.at, marks[i])
      }
      return -Infinity
    }
    let lo = 0
    let hi = marks.length
    while (lo < hi) {
      const mid = (lo + hi) >> 1
      if (at(mid) <= pos) lo = mid + 1
      else hi = mid
    }
    const rowOf = (mark) => {
      const row = mark.closest('[data-tuna-row]')
      return row !== null && parts().some((lines) => row !== lines && lines.contains(row)) ? row : mark
    }
    if (lo === 0) return []
    // A mark that names no position, as a keymap's, holds no row of POS.
    while (lo > 1 && placeOf(marks[lo - 1]) === null) lo--
    const row = rowOf(marks[lo - 1])
    let next = lo
    while (next < marks.length && row.contains(marks[next])) next++
    // Between the last row drawn above the foot and the foot itself lie
    // rows that are not drawn.
    if (next === marks.length || (inFoot(marks[next]) && !inFoot(row) && +host.children[2].dataset.tunaCount > 0)) return [row]
    return [row, rowOf(marks[next])]
  }

  // Where the caret of a cursor is painted, against the window: at the
  // edge of the text its side names, as tall as the line of text there.
  // A row may be a node drawn whole, of thousands of elements, that holds
  // each line's end of a region, so what is read of it answers for every
  // place asked in it. The answers are for one layout.
  function caretsAt(marks, shift) {
    let rows = null
    let reader = null
    return (pos, side) => {
      const near = rowsNear(marks, pos, shift)
      if (rows === null || near.length !== rows.length || near.some((row, i) => row !== rows[i])) {
        rows = near
        reader = read(near, 0, foreign, shift)
      }
      const c = reader.caret(pos, side)
      if (c === null) return null
      const line = parseFloat(getComputedStyle(c.el).lineHeight)
      const tall = line > c.bottom - c.top
      const middle = (c.top + c.bottom) / 2
      return { x: c.x, top: tall ? middle - line / 2 : c.top, bottom: tall ? middle + line / 2 : c.bottom, el: c.el }
    }
  }

  function lay(box, marks) {
    while (box.children.length < marks.length) box.append(document.createElement('i'))
    for (let k = 0; k < box.children.length; k++) {
      const el = box.children[k]
      const m = marks[k]
      if (el.hidden !== (m === undefined)) el.hidden = m === undefined
      if (m === undefined) continue
      if (el.getAttribute('part') !== m.part) el.setAttribute('part', m.part)
      setStyle(el, 'inset-inline-start', `${round(m.x)}px`)
      setStyle(el, 'inset-block-start', `${round(m.y)}px`)
      setStyle(el, 'block-size', `${round(m.size)}px`)
      setStyle(el, 'max-inline-size', Number.isFinite(m.room) ? `${round(m.room)}px` : null)
    }
  }

  // A caret past the edge of what scrolls, as after a space that hangs
  // there, is painted at the edge. What the carets and the region's line
  // ends are is the server's to say; where each lies is read again
  // whenever the layout may have changed.
  function paintCarets() {
    const above = { box: caretBox, carets: [], ends: [] }
    const below = foot === null ? null : { box: foot.carets, carets: [], ends: [] }
    let point = null
    if (live()) {
      for (const part of below === null ? [above] : [above, below]) part.corner = part.box.getBoundingClientRect()
      const partOf = (c) => (below !== null && inFoot(c.el) ? below : above)
      const shown = displayed(host)
      const caretAt = caretsAt(ownMarks(), shown?.shift)
      const region = shown === null ? null : shownRegion(shown)
      const known = new Map()
      // How much of the boxes around it a caret at C has at its right, or
      // null where one of them hides it.
      const roomAt = (c) => {
        let room = Infinity
        for (const box of boxesAround(c.el, known)) {
          const [lo, hi] = windowOf(box)
          if (c.x < lo - 0.5 || c.x > hi + 0.5) return null
          room = Math.min(room, hi - c.x)
        }
        return room
      }
      for (const [pos, side, primary] of shown === null ? props.carets : [[shown.cursor.point, shown.cursor.side, true]]) {
        const c = caretAt(pos, side)
        if (c === null) continue
        const room = roomAt(c)
        if (room === null) continue
        const { box, corner, carets } = partOf(c)
        carets.push({ part: primary ? 'caret primary' : 'caret', x: Math.min(c.x - corner.left - Math.max(0, 2 - room), box.clientWidth - 2), y: c.top - corner.top, size: c.bottom - c.top })
        if (primary && carets === below?.carets) point = { ...carets[carets.length - 1], wide: 2 }
      }
      if (point === null && shown === null && props.foot.point) point = outlinedInFoot()
      for (const pos of region === null ? props.regions.ends : region.ends) {
        const c = caretAt(pos, 1)
        if (c === null) continue
        const room = roomAt(c)
        if (room === null) continue
        const { corner, ends } = partOf(c)
        ends.push({ part: 'region-end', x: c.x - corner.left, y: c.top - corner.top, size: c.bottom - c.top, room })
      }
    }
    lay(caretBox, above.carets)
    lay(endBox, above.ends)
    if (below === null) return
    lay(foot.carets, below.carets)
    lay(foot.ends, below.ends)
    followInFoot(point)
  }

  // A cursor on an item that stands alone is an outline on the item.
  function outlinedInFoot() {
    const el = [...footLines().querySelectorAll('.at-cursor.primary')].find((el) => el.closest(host.localName) === host)
    if (el === undefined) return null
    const o = foot.carets.getBoundingClientRect()
    const { along, across } = spanOf(el, { x: o.left, y: o.top })
    return { x: across[0], y: along[0], size: along[1] - along[0], wide: across[1] - across[0] }
  }

  // The foot shows the cursor in it after every paint, until a hand
  // scrolls it; then again once the cursor or its row has moved, or the
  // foot has another size. C is the cursor's box from the foot's content.
  function followInFoot(c) {
    const { box } = foot
    const key = c === null ? '' : `${c.x} ${c.y} ${c.size} ${box.clientWidth} ${box.clientHeight}`
    if (key === footKey && (footHand || c === null)) return
    footKey = key
    footHand = false
    if (c === null) return
    const pad = padding(box)
    const [y, x] = [c.y - box.scrollTop, c.x - box.scrollLeft]
    const down = least(y, y + c.size, pad.top, box.clientHeight - pad.bottom)
    const over = least(x, x + c.wide, pad.left, box.clientWidth - pad.right)
    if (down !== 0) box.scrollTop += down > 0 ? Math.ceil(down) : Math.floor(down)
    if (over !== 0) box.scrollLeft += over > 0 ? Math.ceil(over) : Math.floor(over)
  }

  function layFoot() {
    const lines = footLines()
    if (lines === null && foot !== null) {
      resized.unobserve(foot.box)
      foot.box.remove()
      foot = null
    } else if (lines !== null && foot === null) {
      const slot = slotOf('foot')
      const [ends, carets] = [boxOf('foot-ends'), boxOf('foot-carets')]
      const content = boxOf('foot-content', edgeBox('foot-edge', 'foot-strip'), slot, ends, carets)
      foot = { box: boxOf('foot', content), content, ends, carets }
      // What a plugin draws there may keep the cursor clear of its edges.
      foot.box.part.add('foot')
      footHand = false
      foot.box.addEventListener('wheel', onFootWheel, { passive: true })
      for (const type of ['pointerdown', 'touchmove']) foot.box.addEventListener(type, onFootHand, { passive: true })
      scroller.after(foot.box)
      resized.observe(foot.box)
    }
    foot?.box.classList.toggle('point', props.foot.point)
  }
  const onFootHand = (e) => {
    if (e.type !== 'pointerdown' || e.target === foot.box) footHand = true
  }
  // A foot with nothing more to scroll the wheel's way passes it to the
  // part above, as a box inside that part would.
  const onFootWheel = (e) => {
    const down = e.deltaY
    if (e.ctrlKey || down === 0) return
    const scrolls = (el) => {
      if (!(el instanceof Element) || el.scrollHeight <= el.clientHeight || !/auto|scroll/.test(getComputedStyle(el).overflowY)) return false
      return down < 0 ? el.scrollTop > 0 : el.scrollTop + el.clientHeight < el.scrollHeight - 1
    }
    const path = e.composedPath()
    if (path.slice(0, path.indexOf(foot.box) + 1).some(scrolls)) footHand = true
    else scroller.scrollTop += down * (e.deltaMode === 1 ? cell().lh : e.deltaMode === 2 ? length() : 1)
  }

  // The stretches this view has in the shared highlights. A morph puts
  // other text in the nodes a range names, so they are made anew after
  // every screen.
  let coloured = []
  let uncoloured = false
  function uncolour() {
    for (const [name, range] of coloured) CSS.highlights.get(name)?.delete(range)
    coloured = []
  }
  function colour(name, range) {
    if (range.collapsed) return
    sharedHighlight(name).add(range)
    coloured.push([name, range])
  }
  // The text of HELD, which lies in the span EL, that no element from
  // it up to EL gives a background: each run of such text is a stretch.
  function colourAbove(el, held, backed) {
    const own = (e) => {
      let has = backed.get(e)
      if (has === undefined) {
        const c = getComputedStyle(e).backgroundColor
        backed.set(e, has = c !== 'rgba(0, 0, 0, 0)' && c !== 'transparent')
      }
      return has
    }
    const bare = (t) => {
      for (let e = t.parentElement; ; e = e.parentElement) {
        if (own(e)) return false
        if (e === el) return true
      }
    }
    const walk = document.createTreeWalker(el, NodeFilter.SHOW_TEXT)
    let run = null
    const close = () => {
      if (run !== null) colour(aboveName, run)
      run = null
    }
    for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) {
      if (!held.intersectsNode(t)) continue
      if (!bare(t)) {
        close()
        continue
      }
      const part = document.createRange()
      part.selectNodeContents(t)
      if (part.compareBoundaryPoints(Range.START_TO_START, held) < 0) part.setStart(held.startContainer, held.startOffset)
      if (part.compareBoundaryPoints(Range.END_TO_END, held) > 0) part.setEnd(held.endContainer, held.endOffset)
      if (run === null) run = part
      else run.setEnd(part.endContainer, part.endOffset)
    }
    close()
  }

  function shownRegion(shown) {
    const { point, mark } = shown.cursor
    if (mark === null || mark === point) return { text: [], ends: [] }
    const held = [Math.min(mark, point), Math.max(mark, point)]
    return { text: [held], ends: read(parts(), 0, foreign, shown.shift).breaks(...held) }
  }

  function colourRegion() {
    const shown = live() ? displayed(host) : null
    const text = shown !== null ? shownRegion(shown).text : live() ? props.regions.text : []
    if (globalThis.CSS?.highlights === undefined) {
      // Told once: the view goes on showing its text, with no region.
      if (text.length > 0 && !uncoloured) reportError(new Error('tuna-scroller: this browser has no CSS highlights, so no region shows'))
      uncoloured ||= text.length > 0
      return
    }
    uncolour()
    if (text.length === 0) return
    const reader = read(parts(), 0, foreign, shown?.shift)
    // Of the spans above the region, the outermost: what one holds is
    // above the region with it.
    const above = parts().flatMap((lines) => [...lines.querySelectorAll(aboveSelector)]).filter((el) => el.parentElement.closest(aboveSelector) === null)
    const backed = new Map()
    for (const [from, to] of text) {
      for (const [[first, start], [last, end]] of reader.stretches(from, to)) {
        const rest = document.createRange()
        rest.setStart(first, start)
        rest.setEnd(last, end)
        for (const el of above) {
          if (!rest.intersectsNode(el)) continue
          const inner = document.createRange()
          inner.selectNodeContents(el)
          if (rest.compareBoundaryPoints(Range.START_TO_START, inner) < 0) {
            const before = rest.cloneRange()
            before.setEnd(inner.startContainer, inner.startOffset)
            colour(regionName, before)
            rest.setStart(inner.startContainer, inner.startOffset)
          }
          const held = rest.cloneRange()
          if (rest.compareBoundaryPoints(Range.END_TO_END, inner) > 0) held.setEnd(inner.endContainer, inner.endOffset)
          colourAbove(el, held, backed)
          rest.setStart(held.endContainer, held.endOffset)
        }
        colour(regionName, rest)
      }
    }
  }

  // What a placement or a keep names: an element by its id, or the
  // primary cursor's caret, which in the foot is nowhere to scroll to.
  function laidOut(to) {
    if (to === true) {
      const primary = props.carets.find((c) => c[2])
      const shown = displayed(host)
      const c = shown !== null ? caretsAt(ownMarks(), shown.shift)(shown.cursor.point, shown.cursor.side)
        : primary === undefined ? null : caretsAt(ownMarks())(primary[0], primary[1])
      return c === null || inFoot(c.el) ? null : { el: c.el, along: [c.top, c.bottom], across: [c.x, c.x + 2] }
    }
    const el = document.getElementById(to)
    return el === null || !host.contains(el) ? null : { el, ...spanOf(el, { x: 0, y: 0 }) }
  }
  function named(to) {
    const at = laidOut(to)
    if (at === null) return null
    const o = corner()
    return { el: at.el, along: at.along.map((y) => y - o.y), across: shownAcross(at.el, at.across.map((x) => x - o.x), o.x) }
  }
  const names = (to) => to === true || typeof to === 'string'
  // AT is what TO names, and what it names once the boxes around it show it
  // is returned.
  const shownInBoxes = (to, at) => (showInBoxes(at.el, () => laidOut(to).across) ? named(to) : at)

  const caretAcross = (pos) => {
    const c = caretsAt(ownMarks())(pos, 1)
    const { x } = corner()
    return c === null ? null : shownAcross(c.el, [c.x - x, c.x - x + 2], x)
  }
  const rangeAcross = ([from, to], left) => read(rowsNear(ownMarks(), from), left, foreign).across(from, to)
  function spanned(range) {
    const { x } = corner()
    const span = rangeAcross(range, x)
    const c = span === null ? null : caretsAt(ownMarks())(range[0], 1)
    return c === null ? span : shownAcross(c.el, span, x)
  }
  function showRange(range) {
    const caret = (pos) => caretsAt(ownMarks())(pos, 1)
    const [from, point] = [caret(range[0]), caret(range[2])]
    if (from !== null && rangeAcross(range, 0) !== null) showInBoxes(from.el, () => rangeAcross(range, 0))
    if (point !== null) showInBoxes(point.el, () => [caret(range[2]).x, caret(range[2]).x + 2])
  }

  // The least move along one axis that brings A to B inside LO to HI,
  // as the browser's own "nearest": nothing when it is inside or covers
  // the range, else the nearer edges meet.
  const least = (a, b, lo, hi) => ((a >= lo && b <= hi) || (a <= lo && b >= hi) ? 0 : (a < lo) === (b - a <= hi - lo) ? a - lo : b - hi)

  // An element's box along the rows and across them, from the view's
  // corner; and the box's own range inside its scroll padding. One laid
  // out by its children alone spans theirs. By CSS's line layout an
  // inline box is its line-height tall, centred on the content area its
  // client rect gives, so an inline element shorter than its line spans
  // the line.
  function rectOf(el) {
    if (el.getClientRects().length > 0) return el.getBoundingClientRect()
    let r = null
    for (const child of el.children) {
      const c = rectOf(child)
      if (c.width === 0 && c.height === 0) continue
      r = r === null ? DOMRect.fromRect(c)
        : DOMRect.fromRect({ x: Math.min(r.left, c.left), y: Math.min(r.top, c.top), width: Math.max(r.right, c.right) - Math.min(r.left, c.left), height: Math.max(r.bottom, c.bottom) - Math.min(r.top, c.top) })
    }
    return r ?? el.getBoundingClientRect()
  }
  function spanOf(el, o) {
    const r = rectOf(el)
    const c = getComputedStyle(el)
    const line = c.display === 'inline' ? parseFloat(c.lineHeight) : NaN
    const [top, bottom] = line > r.height ? [(r.top + r.bottom - line) / 2, (r.top + r.bottom + line) / 2] : [r.top, r.bottom]
    const [h, v] = [[r.left - o.x, r.right - o.x], [top - o.y, bottom - o.y]]
    return { along: v, across: h }
  }
  function inside() {
    const pad = padding()
    const [h, v] = [[pad.left, scroller.clientWidth - pad.right], [pad.top, scroller.clientHeight - pad.bottom]]
    return { along: v, across: h }
  }

  // Show what spans A to B across the rows by the least move, and at
  // the offset the view was left at when it shows there: a view goes
  // back to where it was left as soon as it can. That is its start
  // until a hand, a step or a placement leaves it elsewhere, and from
  // then on it is not taken to its start for showing there: a list
  // rewritten under a reader puts its cursor back, and would take the
  // reader's place at every rewrite. An offset is kept in whole pixels:
  // the one past the least move leaves the element inside the padding,
  // the nearer one may not.
  // What stays in its place while the view scrolls, as a table's first
  // column does, is no nearer after a move, which would be made again at
  // every layout: LAID reads where it is then, and the move is taken back.
  function showAcross([a, b], [lo, hi], laid) {
    const by = least(a, b, lo, hi)
    if (by === 0) return
    const at = offsetAcross()
    const near = by > 0 ? Math.ceil(at + by) : Math.floor(at + by)
    const edge = textEdge()
    const back = by < 0 && at >= placedAcross && a + at - placedAcross >= edge && b + at - placedAcross <= hi
    // The start is as near as a margin past the box's own edge comes.
    const to = back ? placedAcross : Math.max(0, near)
    if (to === at) return
    reach(to + lengthAcross())
    write(undefined, to)
    const [c, d] = laid()
    if (Math.abs(least(c, d, lo, hi)) >= Math.abs(by)) return write(undefined, at)
    moved = true
  }

  // Until a hand scrolls, what the server named is kept in view after
  // every layout: the content's end at the box's end, or an element
  // inside the box's scroll padding by the least move. A number not
  // seen before arms it; under a hand it is not armed, since the hand's
  // place wins.
  function arm() {
    if (props.keep.n === kept) return
    kept = props.keep.n
    armed = !hand && !before()
    slidByHand = false
  }
  // What the inputs posted before a hand took the view move or lay comes
  // after the hand's place, which wins, so until an input after them has
  // ended their keeps and places are passed over, and Tuna takes the
  // hand's rest after them.
  let grabbed = null
  function before() {
    if (grabbed !== null && endedInput() > grabbed) grabbed = null
    return grabbed !== null
  }
  const tailing = () => armed && props.keep.to === 'end'
  function follow(s) {
    if (!armed || hand || tailing()) return false
    const to = displayed(host) !== null ? true : props.keep.to
    const at = names(to) ? named(to) : null
    if (at === null) return false
    const box = inside()
    const range = displayed(host) === null ? props.keep.range : undefined
    moved = false
    move(s, least(at.along[0], at.along[1], box.along[0], box.along[1]))
    // The cursor too, since a range may be wider than the box. What names
    // a cursor that is not drawn is its row, which lies the whole way
    // across.
    if (range === undefined) {
      showAcross((slidByHand ? at : shownInBoxes(to, at)).across, box.across, () => named(to).across)
    } else {
      if (!slidByHand) showRange(range)
      const span = spanned(range)
      if (span !== null) showAcross(span, box.across, () => spanned(range))
      const caret = caretAcross(range[2])
      if (caret !== null) showAcross(caret, box.across, () => caretAcross(range[2]))
    }
    if (moved) {
      owed = true
      // The page moved the view itself: where the reader had the text
      // is where the view was.
      forgetPins()
    }
    return moved
  }

  // Where along the box the edge AT lies, OFF of the box's cells inward.
  function edge(at, off, cell, from, to) {
    const by = (off ?? 0) * cell
    return at === 'end' ? to - by : at === 'center' ? (from + to) / 2 + by : from + by
  }

  // A placement is carried out once, when its number first arrives; one
  // this page's own report made is already where the reader is. Under a
  // hand it is not carried out, since at rest this page's place wins.
  // It is a step by lengths of the box, or a point of a row laid on an
  // edge of the box, or an element laid at an edge inside the scroll
  // padding.
  function place(s) {
    const p = props.place
    if (p.n === placed) return true
    if (hand || (p.mine && placed !== null) || before()) {
      placed = p.n
      stepped = null
      owed ||= hand
      return true
    }
    // With every row in the foot there is none to lay a place by.
    if (s.total === 0) {
      placed = p.n
      stepped = p.by || p.cells ? { n: p.n, went: [0, 0] } : null
      owed = true
      return true
    }
    const { ch, lh } = cell()
    if (names(p.to) && named(p.to) === null) return false
    if (Array.isArray(p.to) && box(s, p.to[0]) === null) return false
    const stepping = p.by || p.cells
    // An element that has laid no place steps from the one the server
    // names, where the element before it stood.
    const start = stepping && placed === null ? p.from : undefined
    if (start !== undefined && box(s, start.to[0]) === null) return false
    // What this page last told answered the screen before this placement.
    told = ''
    stepped = null
    const laid = (to) => {
      // A box millions of pixels from the view is read to the nearest
      // half pixel, so it is read again once the offset has brought it
      // to the edge.
      for (let pass = 0; pass < 2; pass++) {
        const b = box(s, to.to[0])
        move(s, b.start + to.to[1] * b.size - edge(to.at, to.off, lh, 0, length()))
      }
    }
    const laidAcross = (to) => {
      const x = Math.round((to.x ?? 0) * ch)
      reach(x + lengthAcross())
      if (offsetAcross() !== x) write(undefined, x)
      for (const [n, i, f] of to.left ?? []) {
        const line = s.lines.find((x) => x.n === n)
        const b = line && box(line, i)
        if (b) moveAcross(line, b.start + f * b.size)
      }
    }
    if (stepping) {
      if (start !== undefined) {
        laid(start)
        laidAcross(start)
      }
      const from = [offset(), offsetAcross()]
      const step = p.cells ? (n, size, cell) => n * cell : (by, size, cell) => by * size - Math.sign(by) * (p.off ?? 0) * cell
      const by = p.cells ?? p.by
      const [along, across] = [step(by[1], length(), lh), step(by[0], lengthAcross(), ch)]
      move(s, along)
      if (across !== 0) write(undefined, offsetAcross() + across)
      placedAcross = offsetAcross()
      stepped = { n: p.n, went: [across === 0 ? 0 : round((offsetAcross() - from[1]) / across), along === 0 ? 0 : round((offset() - from[0]) / along)] }
    } else if (names(p.to)) {
      // A place that names an element says nothing of the offset
      // across to lay: the view stays where it is, but for an element
      // that starts, or has another buffer to show, which has yet to come
      // to where the view was left.
      placedAcross = Math.round((p.home ?? 0) * ch)
      if (placed === null || unseen) laidAcross({ x: p.home })
      const at = named(p.to)
      const box = inside()
      const point = p.at === 'end' ? at.along[1] : p.at === 'center' ? (at.along[0] + at.along[1]) / 2 : at.along[0]
      move(s, point - edge(p.at, p.off, lh, box.along[0], box.along[1]))
      showAcross(shownInBoxes(p.to, at).across, box.across, () => named(p.to).across)
    } else if (p.to) {
      laid(p)
    } else if (offset() !== 0) {
      write(0)
    }
    if (!names(p.to) && !stepping) {
      laidAcross(p)
      placedAcross = p.home === undefined ? offsetAcross() : Math.round(p.home * ch)
    }
    placed = p.n
    owed = true
    forgetPins()
    // The offsets are the page's even where it found them already
    // there: Firefox puts back a reloaded view's offsets itself, and its
    // scroll event comes later.
    known = look()
    // What was placed is what is held from here on: a row above it may
    // change size before the next frame.
    capture(scan())
    return true
  }

  // A view that is new or shows another document is unseen until its
  // placement is carried out and what is drawn covers the view: a guess
  // that fell short costs a round trip of an empty view, never a view
  // shown cut. A later placement moves a view that stays seen.
  // Under opacity 0 both engines lay out and keep a written offset as
  // when shown. The stand-ins above and below stand for whole rows, so
  // they show wherever the view is sideways, though their own boxes are
  // only as wide as the view.
  function covered(s) {
    const o = corner()
    const shows = (r, across) => (across ? r.width > 0 && r.right - o.x > 0.5 && r.left - o.x < scroller.clientWidth - 0.5
      : r.height > 0 && r.bottom - o.y > 0.5 && r.top - o.y < scroller.clientHeight - 0.5)
    for (const l of [s, ...s.lines]) {
      for (const si of [l.lead, l.trail]) {
        if (+si.dataset.tunaCount === 0) continue
        const r = si.getBoundingClientRect()
        if (l === s ? shows(r, false) : shows(r, false) && shows(r, true)) return false
      }
    }
    return true
  }

  // Rows that no edit has touched since this page's last screen keep
  // their sizes, those after the edits under their new numbers, and the
  // rows between are forgotten. The counts hold only from the version
  // this page has: the server knows the version it last drew for this
  // page, not whether that screen arrived.
  function keep(s) {
    const e = props.edits
    const all = s.total + props.foot.rows
    if (version !== undefined && e.version !== version) {
      // The widest row may be among those an edit took.
      widest = 0
      if (e.kept && e.since === version && total !== null) {
        const [before, after] = e.kept
        const from = total - after
        const shift = all - total
        const to = (n) => (n < before ? n : n >= from ? n + shift : null)
        rows.renumber(to)
        const cut = lines
        lines = new Map()
        for (const [n, t] of cut) if (to(n) !== null) lines.set(to(n), t)
        if (held !== null) {
          held.edits.push(to)
          held.top.i = to(held.top.i) ?? held.top.i
          if (held.lay !== null) held.lay.i = to(held.lay.i) ?? held.lay.i
        }
      } else {
        rows = new Sizes()
        lines = new Map()
        pieces = { sum: 0, n: 0 }
        if (held !== null) held.unknown = true
      }
    }
    version = e.version
    total = all
  }

  // After a screen, a resize or a font: measure, size the stand-ins, and
  // put back what the reader was looking at.
  function settle() {
    due = true
    changed()
    if (props !== null) layFoot()
    if (!live()) {
      if (!hand) unpin()
      colourRegion()
      paintCarets()
      return
    }
    forget()
    clamped()
    sizeBar()
    const s = scan()
    keep(s)
    measure(s)
    if (!hand) {
      thaw()
      rows.fix = 0
      // A line in view keeps what its leading stand-in took to hold its
      // pieces still; out of view, and at its own start, it takes its
      // estimate again.
      const keep = new Set()
      for (const line of s.lines) if (line.lo > 0 && inView(line)) keep.add(line.n)
      for (const [n, t] of lines) if (!keep.has(n)) t.fix = 0
    }
    sizeStandIns(s)
    // A stand-in above that shrank may leave the offset past the
    // content's end, and the browser has then moved it back.
    clamped()
    arm()
    if (place(s)) {
      hold(s)
      if (follow(s)) capture(scan())
    }
    if (!hand) {
      unpin()
      reach()
      refreshPins()
    }
    watch()
    colourRegion()
    paintCarets()
    // What a placement or a keep moved is told in this task: a frame
    // asked for now may start a display's whole interval later. So is
    // where a move lands, which a command and the keys behind it wait on.
    const moving = props.question !== null && props.question.kind === 'move' && props.question.q !== answered
    if ((owed && !hand) || moving) tellNow()
    else onFrame()
  }

  // Which of the list L the view needs along LENGTH of it: ASK view
  // lengths beyond each edge, asked for when less than NEAR is drawn
  // there.
  function wanted(l, t, length) {
    const lo = childAt(l, t, -ask() * length).i
    const hi = childAt(l, t, length + ask() * length).i + 1
    const short = (l.lo > 0 && childAt(l, t, -near() * length).i < l.lo) || (l.hi < l.total && childAt(l, t, length + near() * length).i >= l.hi)
    // A thing drawn wholly beyond twice what is asked for past an edge
    // would ride on every later screen: a view that follows a reply at
    // its end leaves all it has passed drawn above it.
    const last = l.starts.length - 1
    const over = last > 0 && (l.starts[1] < -2 * ask() * length || l.starts[last - 1] > (1 + 2 * ask()) * length)
    return { lo, hi, short, over }
  }

  // Events up: where the reader is, at rest and after the page carried
  // out a placement or moved to keep something in view; which rows and
  // pieces the page wants drawn, once for each screen that leaves it
  // short or with too much; and how many of its own cells the box
  // holds, when that changes. The element the server drew turns the
  // event into a post.
  // The answer to the question the server drew goes up with the facts,
  // once for each question's number.
  function tell(s, rest) {
    const reply = answer(s)
    const height = length()
    const width = lengthAcross()
    const toRange = within(offset(), extent() - height) - offset()
    const x = within(offsetAcross(), extentAcross() - width)
    const toRangeAcross = x - offsetAcross()
    const down = wanted(s, rows, height)
    let short = down.short || down.over
    // At an end of the track the page wants the rows at that end. Until
    // they are drawn, the rows under the view are not the ones that end
    // will show, and asked for as well they can be more than one screen
    // holds, which would leave the end out.
    const edge = held.lay?.edge ?? (held.end || tailing() ? 'end' : undefined)
    if (edge !== undefined) {
      const some = Math.ceil(((1 + ask()) * height) / Math.max(1, rows.mean())) + 1
      if (edge === 'end') {
        const from = Math.max(0, s.total - some)
        down.lo = s.hi < s.total ? from : Math.min(down.lo, from)
        down.hi = s.total
        short ||= s.hi < s.total
      } else {
        const to = Math.min(s.total, some)
        down.hi = s.lo > 0 ? to : Math.max(down.hi, to)
        down.lo = 0
        short ||= s.lo > 0
      }
    }
    const across = []
    for (const line of s.lines) {
      if (line.bottom < -ask() * height || line.top > (1 + ask()) * height) continue
      const want = wanted(line, sizesOf(line), width)
      short ||= want.short || want.over
      across.push([line.n, want.lo, want.hi])
    }
    const asking = short && !asked
    const { ch, lh } = cell()
    // The view's padding holds no text: its cells are its content box's.
    const c = getComputedStyle(scroller)
    const room = (size, a, b) => size - (parseFloat(a) || 0) - (parseFloat(b) || 0)
    // A box too small for one cell still holds the text a command lays
    // in it, so it counts one.
    const cells = [Math.max(1, Math.floor(room(scroller.clientWidth, c.paddingLeft, c.paddingRight) / ch)),
      Math.max(1, Math.floor(room(scroller.clientHeight, c.paddingTop, c.paddingBottom) / lh))]
    const sized = String(cells) !== cellsTold
    if (!asking && !rest && !owed && !sized && reply === null) return true
    const left = []
    for (const line of s.lines) {
      if (!inView(line, toRange)) continue
      const piece = childAt(line, sizesOf(line), toRangeAcross)
      left.push([line.n, piece.i, round(piece.f)])
    }
    // At the end of its range the box is at the content's end, though
    // the last rows are stand-in and the range an estimate. A rest is
    // told as the hand left it: rows may have come in below since.
    const ended = rest ? reached : offset() >= extent() - height - 1
    const top = childAt(s, rows, toRange)
    const bottom = ended ? { i: s.total - 1, f: 1 } : childAt(s, rows, height + toRange)
    const facts = { version, top: [top.i, round(top.f)], bottom: [bottom.i, round(bottom.f)], x: round(x / ch), left }
    const pin = readPin(s)
    if (pin !== null) facts.pin = pin
    if (placed !== null) facts.placed = placed
    if (props.foot.rows > 0) facts.foot = props.foot.rows
    if (sized) facts.cells = cells
    if (asking) {
      facts.ask = { rows: [down.lo, down.hi], pieces: across }
      // Lines the page has not laid out take the pieces the mean piece
      // puts under the view.
      const mean = meanPiece()
      if (mean > 0) {
        facts.ask.other = [Math.max(0, Math.floor((x - ask() * width) / mean)), Math.ceil((x + (1 + ask()) * width) / mean) + 1]
      }
    }
    if (rest) facts.rest = true
    if (rest && grabbed !== null) facts.after = grabbed
    if (reply !== null) Object.assign(facts, reply)
    const wire = JSON.stringify(facts)
    // The listener the server drew on the host cancels the event it
    // posts. Facts nothing posted are not told: what they held stays
    // owed, or the size, the rest or the answer in them would be lost.
    if (wire !== told && host.dispatchEvent(new CustomEvent('tuna-facts', { cancelable: true, detail: facts }))) return false
    owed = false
    cellsTold = String(cells)
    if (wire === told) return true
    told = wire
    if (asking) {
      asked = true
      askedAtRest = rest
      clearTimeout(again)
      again = setTimeout(askAgain, askWait)
    }
    if (reply !== null) answered = reply.q
    return true
  }

  // The rows of text wholly inside the box's scroll padding, as the
  // positions the first starts at and the last starts and ends at, by
  // the mark of the text they are counted in. A row of the view may be
  // many rows of text, more than the box holds, so the rows at its edges
  // do not say what the reader sees. A reading that differs from the
  // last is numbered anew and kept, with where its first row stands.
  function readPin(s) {
    if (s.els.length === 0) return null
    const pad = padding()
    const o = corner()
    const roots = []
    for (let k = under(s.starts, pad.top), end = under(s.starts, length() - pad.bottom); k <= end; k++) {
      const line = s.els[k].closest('[data-tuna-row]') ?? s.els[k]
      if (roots[roots.length - 1] !== line) roots.push(line)
    }
    const reader = read(roots, 0, foreign)
    const shown = reader.shown(o.y + pad.top, o.y + length() - pad.bottom)
    const c = shown === null ? null : reader.caret(shown.first, 1)
    if (c === null) return null
    const at = host.getAttribute('data-tuna-at')
    const rows = [shown.first, shown.last[0], shown.last[1]]
    const y = Math.round((c.top - o.y) / unit) * unit
    const key = `${at} ${rows} ${y}`
    if (key !== pinKey) {
      pinKey = key
      pins.push({ n: ++pinCount, at, pos: shown.first, side: 1, y, along: offset() })
      if (pins.length > mostPins) pins.shift()
    }
    return { n: pinCount, at, rows }
  }

  // The rest told with a lost ask was lost with it.
  function askAgain() {
    again = 0
    if (!asked) return
    if (asks >= mostAsks) return reportError(new Error(`tuna-scroller: the server took no ask of ${host.id}`))
    asks++
    asked = false
    told = ''
    due = true
    resting ||= askedAtRest
    onFrame()
  }

  // Each kind reads the view as it is: until the newest place is laid
  // and what is drawn covers the box, the rows at its edges are
  // stand-ins, and the answer is that not enough is drawn. A placement
  // the page passed over under a hand is taken like one it carried out,
  // since the command that asked waits either way.
  // A move reads rows the server drew for it, wherever the box is, so
  // it is answered at once.
  const kinds = new Map([['settled', settled], ['row', row], ['shown', shown], ['move', landings]])
  function answer(s) {
    const question = props.question
    if (question === null || question.q === answered) return null
    const read = kinds.get(question.kind)
    if (read === undefined) return { q: question.q, state: 'unsupported' }
    if (read !== landings && (placed !== props.place.n || !covered(s))) return { q: question.q, state: 'short' }
    return { q: question.q, ...read(s, question) }
  }

  // A step that went none of its way met the content's end.
  function settled(s, question) {
    if (question.n !== placed) return { state: 'unsupported' }
    return { state: stepped !== null && stepped.n === placed && stepped.went.every((share) => share === 0) ? 'end' : 'ok' }
  }

  // The line of text OFF lines in from an edge of the box, inside its
  // scroll padding, or at its centre, and the caret at the line's start.
  // What is drawn covers the box, so a point with no row at it lies past
  // the content's end, and the row named is then the content's last or
  // first.
  function row(s, question) {
    const { at, off } = question
    if (!['start', 'center', 'end'].includes(at) || !Number.isFinite(off)) return { state: 'unsupported' }
    const { lh } = cell()
    const o = corner()
    const c = getComputedStyle(scroller)
    const [top, bottom] = [parseFloat(c.scrollPaddingTop) || 0, length() - (parseFloat(c.scrollPaddingBottom) || 0)]
    const inward = (off + 0.5) * lh
    const y = at === 'end' ? bottom - inward : at === 'center' ? (top + bottom) / 2 + off * lh : top + inward
    const line = lineNear(doc(), o.x, o.y + y)
    if (line === null) return { state: 'unsupported' }
    const count = countAt(line.el, o.x, (line.top + line.bottom) / 2)
    const last = s.starts.length - 1
    const past = (s.hi === s.total && y >= s.starts[last]) || (s.lo === 0 && y < s.starts[0])
    return {
      state: past ? 'end' : 'ok',
      result: { at: marksFrom(line.el), ...(count === undefined ? {} : { caret: [namesOf(line.el)[0], count] }) },
    }
  }

  // Where each cursor lands so many rows on. A cursor is read where its
  // whole way is drawn: among the rows drawn beside the view's own for
  // this, each named by its rows' numbers, or among the view's own.
  // Rows drawn beside for one cursor may hold another's row and not its
  // way, so where no rows hold the whole way the cursor is read in
  // those that hold the most of it. A way that leaves what is drawn has
  // met the content's end only where the rows drawn end at the view's
  // first or last row; anywhere else more must be drawn to tell.
  function landings(s, question) {
    const { rows, cursors } = question
    const cursor = (c) => Array.isArray(c) && Number.isInteger(c[0]) && (c[1] === 1 || c[1] === -1) && (c[2] === null || Number.isFinite(c[2]))
    if (!Number.isInteger(rows) || rows === 0 || !Array.isArray(cursors) || !cursors.every(cursor)) return { state: 'unsupported' }
    const drawn = []
    for (const el of host.children) {
      if (el.slot !== 'measure') continue
      const [lo, hi] = [el.getAttribute('data-tuna-from'), el.getAttribute('data-tuna-to')]
      if (lo === null || hi === null) return { state: 'unsupported' }
      drawn.push({ el, before: +lo !== 0, after: +hi !== s.total + props.foot.rows })
    }
    const own = { el: doc(), before: (s.lo ?? 0) !== 0, after: s.hi !== s.total }
    drawn.push(own)
    if (footLines() !== null) {
      const below = { el: footLines(), before: s.hi !== s.total, after: false }
      if (!below.before) {
        own.below = below
        below.above = own
      }
      drawn.push(below)
    }
    const to = []
    const short = []
    const ended = []
    const absent = []
    for (let i = 0; i < cursors.length; i++) {
      const found = landing(drawn, cursors[i], rows, foreign)
      if (found.state === 'unsupported') return { state: 'unsupported' }
      // No row of the cursor is here to read: the server says which
      // cursors it drew none for.
      if (found.state === 'absent') {
        absent.push(i)
        continue
      }
      to.push([found.pos, found.side, Math.round(found.x / unit) * unit])
      if (found.state === 'end') ended.push(i)
      else if (found.state === 'short') short.push([i, found.found])
    }
    const at = host.getAttribute('data-tuna-at')
    if (absent.length > 0) return { state: 'unsupported', result: { at, absent } }
    if (short.length > 0) return { state: 'short', result: { at, short } }
    return ended.length > 0 ? { state: 'end', result: { at, to, ended } } : { state: 'ok', result: { at, to } }
  }

  function shown() {
    const known = new Map()
    const seen = new Set()
    for (const mark of parts().flatMap((lines) => [...lines.querySelectorAll('[data-tuna-range]')])) {
      const i = Number(mark.getAttribute('data-tuna-range'))
      if (!seen.has(i) && shows(mark, known)) seen.add(i)
    }
    return { state: 'ok', result: [...seen].sort((a, b) => a - b) }
  }

  let resting = false
  let reached = false
  let unsettled = false
  let unheard = 0
  let silent = false
  let moving = 0
  function onFrame() {
    if (frame) return
    frame = requestAnimationFrame(() => {
      frame = 0
      atFrame()
    })
  }

  function tellNow() {
    cancelAnimationFrame(frame)
    frame = 0
    atFrame(true)
  }

  // A task that must tell before it ends, NOW, cannot wait a frame for
  // what the second hold laid, so it takes that as found; so does a
  // frame after too many in which the hold went on moving, or nothing
  // would be told.
  function atFrame(now) {
    if (unsettled) {
      unsettled = false
      settle()
    }
    if (!live()) return
    // What was held goes back before it is found anew: a row may have
    // changed size since the last frame with no word from the observer
    // yet, and what is found now would take the moved view for the
    // reader's.
    let s = scan()
    moved = false
    hold(s)
    if (moved) s = scan()
    if (follow(s)) s = scan()
    capture(s)
    // A thing to lay may already be drawn, off where an estimate put it.
    moved = false
    hold(s)
    paintCarets()
    if (moved) {
      if (!now && moving < patience) {
        moving++
        return onFrame()
      }
      // Within one task nothing but the element's own hold moves what
      // it has just found, and a hold lands in one frame: so many
      // running say a hold no longer does.
      if (!now) reportError(new Error(`tuna-scroller: what ${host.id} holds moved ${patience} frames running`))
      s = scan()
      capture(s)
    }
    moving = 0
    if (unseen && placed === props.place.n && covered(s)) unseen = false
    for (const el of foot === null ? [content] : [content, foot.content]) setStyle(el, 'opacity', unseen ? '0' : null)
    due ||= !asked && wanted(s, rows, length()).short
    // Facts kept while nothing posts them stay owed, a rest among them.
    // What following the layer's caret owes waits for a screen: a held
    // key would post it a frame.
    if (silent || !(due || (owed && displayed(host) === null) || resting || (props.question !== null && props.question.q !== answered))) return
    // Without the text typed ahead the content may end before the offset,
    // and the browser then moves the view back and leaves it there.
    const [along, across] = [offset(), offsetAcross()]
    const heard = confirmed(tellAsDrawn)
    if (offset() !== along || offsetAcross() !== across) {
      scroller.scrollTop = along
      scroller.scrollLeft = across
      known = look()
    }
    if (heard) {
      due = false
      resting = false
      unheard = 0
    } else if (++unheard < patience) {
      onFrame()
    } else {
      // The view goes on holding what the reader sees; only the telling
      // ends, until the host's attributes change.
      silent = true
      throw new Error(`tuna-scroller: nothing posts the facts of ${host.id}`)
    }
  }

  // The place held on the rows shown is put back after.
  function tellAsDrawn() {
    const shown = held
    const s = scan()
    capture(s)
    try {
      return tell(s, resting)
    } finally {
      held = shown
    }
  }

  // Rest: the scroll has ended and no button or finger is down. The
  // stand-ins take their sizes, one write of the offset keeps the content
  // where it was, and the page tells where the reader is.
  function rest() {
    if (!hand || pressed || touches > 0) return
    hand = false
    // The hand was on a scroller inside this one: this one has no new
    // place to tell.
    if (guest !== null) {
      guest = null
      return settle()
    }
    tellAround(false)
    resting = true
    // The rest makes the view's place once Tuna has it; a screen drawn
    // before then must find the view left here already.
    placedAcross = offsetAcross()
    reached = offset() >= extent() - length() - 1
    // A view left at its end by the hand is kept there again. With no
    // props the rest waits to be told with the next good ones.
    if (props !== null) armed = props.keep.to === 'end' && reached
    // A key that brought the rest is posted after this returns, and
    // runs on the place the rest makes.
    settle()
    if (resting) tellNow()
  }

  // A hand on this scroller is told to the scrollers around it by an
  // event that bubbles, and they pin their own boxes until it rests: a
  // box that changed size or moved under a held thumb would move the
  // thumb.
  const tellAround = (on) => host.dispatchEvent(new CustomEvent('tuna-hand', { bubbles: true, composed: true, detail: { on } }))
  const onGuest = (e) => {
    if (e.target === host) return
    if (e.detail.on) {
      guest = e.target
      if (!hand) {
        hand = true
        pin()
      }
    } else if (guest !== null) {
      guest = null
      if (!pressed && touches === 0 && !scrolling) {
        hand = false
        settle()
      }
    }
  }

  // A hand on the view ends whatever the view was kept on.
  function grab() {
    if (!hand) tellAround(true)
    hand = true
    armed = false
    if (postedInput() > endedInput()) grabbed = postedInput()
    pin()
  }

  const onScroll = () => {
    due ||= offset() !== known.top || offsetAcross() !== known.left
    if (!hand && byHand()) grab()
    scrolling = hand
    known = look()
    // A hand's scroll may come and end within one frame, with no
    // capture between: it has left the end, or come to it, by then.
    if (hand && held !== null) held.end = held.last = offset() >= extent() - length() - 1
    onFrame()
  }
  const onScrollEnd = () => {
    scrolling = false
    rest()
  }
  const onPress = (e) => {
    if (e.target !== scroller) return
    pressed = true
    grab()
  }
  // A thumb's scroll ends a moment after its release, and until then
  // Chromium puts back its own offset over one written.
  const onRelease = () => {
    if (!pressed) return
    pressed = false
    if (!scrolling) rest()
  }
  // A box inside the view was scrolled: its events do not rise, so the
  // host hears them on their way down. What is kept in view goes on being
  // kept along the rows.
  const ownBox = (e) => e.target !== host && e.target.closest?.(host.localName) === host
  const onBoxScroll = (e) => {
    if (!ownBox(e)) return
    if (Math.abs(e.target.scrollLeft - (slides.get(e.target) ?? 0)) >= 1) slidByHand = true
    slides.set(e.target, e.target.scrollLeft)
    due ||= e.target.querySelector('[data-tuna-piece]') !== null
    onFrame()
  }
  // A finger on such a box holds the view as well, whose own scroll never
  // comes to end it.
  const onBoxScrollEnd = (e) => {
    if (ownBox(e) && !scrolling) rest()
  }
  // A touch's later events go to the element it began on and rise from
  // there, so the lift of a finger whose element a screen has taken out
  // of the page since never reaches the box: it is heard on that
  // element, for as long as a finger is down.
  const lifts = new Set()
  const onTouch = (e) => {
    // A finger on what floats holds no text. One that goes on to scroll
    // is known by its scroll, and a tap must leave the view where the
    // command it runs puts it.
    if (e.composedPath().some((el) => el.classList?.contains('float'))) return
    touches++
    if (e.target !== scroller) {
      lifts.add(e.target)
      e.target.addEventListener('touchend', onTouchEnd, { passive: true })
      e.target.addEventListener('touchcancel', onTouchEnd, { passive: true })
    }
    grab()
  }
  const onTouchEnd = (e) => {
    touches = e.touches.length
    if (touches === 0) unlisten()
  }
  function unlisten() {
    for (const target of lifts) {
      target.removeEventListener('touchend', onTouchEnd)
      target.removeEventListener('touchcancel', onTouchEnd)
    }
    lifts.clear()
  }
  // A key, a press off the view's own bars or a resize of the window
  // brings rest before it is handled. A scroll the browser makes of
  // itself is a hand's like any other, and not every one is followed by
  // a scrollend: Chromium moves an offset written after a thumb drag by
  // a pixel at a later frame and sends none.
  const onElsewhere = (e) => {
    if (e.composedPath()[0] !== scroller) rest()
  }

  // The page sizes the stand-ins, so it watches the view and the
  // document's box: an image that loads or a font that swaps changes a
  // row's size with no screen. SEEN holds each size as last measured, so
  // the observer's report of what the page itself laid out says nothing
  // new. Settling writes sizes, and a browser reports as an error a
  // size that changes while its observers are being told, so what the
  // observer saw is settled at the next frame, which also tells it.
  const seen = new WeakMap()
  let watched = null
  let watchedFoot = null
  const resized = new ResizeObserver((entries) => {
    for (const entry of entries) {
      const r = entry.target.getBoundingClientRect()
      const old = seen.get(entry.target)
      if (old === undefined || Math.abs(old.w - r.width) > unit || Math.abs(old.h - r.height) > unit) {
        unsettled = true
        return onFrame()
      }
    }
  })

  function watch() {
    if (doc() !== watched) {
      if (watched !== null) resized.unobserve(watched)
      resized.observe(doc())
      watched = doc()
    }
    if (footLines() !== watchedFoot) {
      if (watchedFoot !== null) resized.unobserve(watchedFoot)
      watchedFoot = footLines()
      if (watchedFoot !== null) resized.observe(watchedFoot)
    }
    for (const el of [scroller, watched, sample, ...(foot === null ? [] : [foot.box, watchedFoot])]) {
      const r = el.getBoundingClientRect()
      seen.set(el, { w: r.width, h: r.height })
    }
  }

  resized.observe(scroller)
  resized.observe(sample)
  const events = new AbortController()
  const listen = (target, type, handler, options) => target.addEventListener(type, handler, { ...options, signal: events.signal })
  listen(scroller, 'scroll', onScroll, { passive: true })
  listen(scroller, 'scrollend', onScrollEnd)
  listen(host, 'scroll', onBoxScroll, { passive: true, capture: true })
  listen(host, 'scrollend', onBoxScrollEnd, { capture: true })
  listen(scroller, 'pointerdown', onPress)
  listen(scroller, 'touchstart', onTouch, { passive: true })
  listen(scroller, 'touchend', onTouchEnd, { passive: true })
  listen(scroller, 'touchcancel', onTouchEnd, { passive: true })
  listen(host, 'tuna-hand', onGuest)
  listen(window, 'pointerup', onRelease, { capture: true })
  listen(window, 'pointercancel', onRelease, { capture: true })
  listen(window, 'pointerdown', onElsewhere, { capture: true })
  listen(window, 'keydown', rest, { capture: true })
  listen(window, 'resize', rest)
  if (document.fonts) listen(document.fonts, 'loadingdone', settle)
  // A screen is known here by what it changes: a prop, or anything of
  // the host and what it holds. A number drawn in every screen to say
  // one came would make every screen differ, and Tuna sends a page no
  // screen that equals its last. A style the morph keeps is one the
  // page wrote; a prop of the host is read as a prop; and an attribute
  // of another custom element is that element's to act on.
  let touched = false
  let redrawn = false
  const counts = (r) => r.type !== 'attributes' || (r.target === host ? !propNames.includes(r.attributeName)
    : !r.target.localName.includes('-')
      && !(r.attributeName === 'style' && r.target.getAttribute('data-preserve-attr')?.split(' ').includes('style')))
  const take = (records) => {
    for (const r of records) {
      touched ||= counts(r)
      redrawn ||= r.type === 'attributes' && r.target === host
    }
  }
  const changes = new MutationObserver((records) => {
    take(records)
    if (touched) arrived()
  })
  changes.observe(host, { subtree: true, childList: true, characterData: true, attributes: true })
  const changed = () => {
    take(changes.takeRecords())
    const was = touched
    touched = false
    return was
  }
  let propsSeen = null
  let pending = false
  let stopped = false
  // The props change before the rest of the screen is morphed. Props
  // that fail their check leave none, so nothing is settled or told on
  // them until the server draws good ones.
  const arrived = () => {
    if (pending) return
    pending = true
    queueMicrotask(() => {
      pending = false
      if (stopped) return
      const now = propNames.map((name) => host.getAttribute(name)).join('\n')
      const fresh = now !== propsSeen
      if (!changed() && !fresh) return
      asked = false
      asks = 0
      // The listener that posts the facts is an attribute of the host,
      // so facts nothing posted are tried again once the host is drawn
      // with other attributes.
      if (redrawn) {
        redrawn = false
        silent = false
        unheard = 0
      }
      if (fresh) {
        propsSeen = now
        props = null
        props = readProps(host)
      }
      settle()
    })
  }
  arrived()
  return {
    arrived,
    // The page's own text is no screen, and the size it gives the rows no
    // resize.
    quietly(fn) {
      take(changes.takeRecords())
      if (touched) arrived()
      try {
        return fn()
      } finally {
        changes.takeRecords()
        watch()
        // Text taken out of the foot gives its room to the part above, for
        // as long as it is out, so an offset near the end is moved back
        // and no later look finds why.
        if (foot !== null) clamped()
      }
    },
    paint() {
      paintCarets()
      colourRegion()
    },
    reveal() {
      if (hand || !live()) return
      // The foot shows its cursor as it is painted, and what a move there
      // brought into view above would be the end a view may be kept at.
      if (!props.foot.point) armed = true
      slidByHand = false
      onFrame()
    },
    stop() {
      stopped = true
      events.abort()
      unlisten()
      resized.disconnect()
      changes.disconnect()
      cancelAnimationFrame(frame)
      clearTimeout(again)
      unpin()
      uncolour()
      foot?.box.remove()
      content.style.removeProperty('opacity')
      content.style.removeProperty('--views-floor')
      content.style.removeProperty('--views-scroll-bar-size')
    },
  }
}

function boxOf(id, ...children) {
  const el = document.createElement('div')
  el.id = id
  el.append(...children)
  return el
}

function floatBox(name) {
  const el = boxOf(name, slotOf(name))
  el.className = 'float'
  return el
}

function slotOf(name) {
  const el = document.createElement('slot')
  el.name = name
  return el
}

function edgeBox(edge, strip) {
  const el = boxOf(edge, boxOf(strip))
  el.className = 'edge'
  el.firstChild.className = 'strip'
  return el
}

// A view's rows are the document's and stay in the page's scope, so the
// element that holds them is no Rocket component: Rocket takes a host's
// children for the component's own, rewrites every data-* value under
// them after each morph, and applies them again.
customElements.define('tuna-scroller', class extends HTMLElement {
  static observedAttributes = propNames
  #running = null

  connectedCallback() {
    if (this.shadowRoot === null) {
      const root = this.attachShadow({ mode: 'open' })
      root.adoptedStyleSheets = [sheet]
      const text = boxOf('sample')
      text.textContent = 'The quick brown fox jumps over the lazy dog 0123456789'
      const scroller = boxOf('scroller', floatBox('float-start'),
                             boxOf('content', edgeBox('edge', 'strip'), boxOf('text', document.createElement('slot')), boxOf('measure', slotOf('measure')), boxOf('ends'), boxOf('carets')),
                             floatBox('float-end'))
      // What a plugin draws beside a view follows its scroll by this name.
      scroller.part.add('scroller')
      root.append(scroller,
                  boxOf('cell'), boxOf('font', text, boxOf('bar')))
    }
    this.#running = start(this, this.shadowRoot)
  }

  // Without this the browser disconnects and connects an element that a
  // morph moves, and the reader's place would be laid anew.
  connectedMoveCallback() {}

  disconnectedCallback() {
    this.#running.stop()
    this.#running = null
  }

  attributeChangedCallback() {
    this.#running?.arrived()
  }

  quietly(fn) {
    return this.#running === null ? fn() : this.#running.quietly(fn)
  }

  paint() {
    this.#running?.paint()
  }

  reveal() {
    this.#running?.reveal()
  }
})
