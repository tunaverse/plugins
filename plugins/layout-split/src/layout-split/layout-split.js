const dragThreshold = 3

// An answer is one post, which may be lost, and the command that asked
// holds its page's keys until it has one: so while the question is still
// drawn the answer is raised again after this long, this many times in
// all. After that only a quit, or the command's own limit, ends the wait.
const answerWait = 2000
const mostAnswers = 4

// The length of the content box, which the sizes Tuna draws set; a part
// after the first has a rule along its edge.
function lengthOf(element, axis) {
  const box = element.getBoundingClientRect()
  const style = getComputedStyle(element)
  return axis === 'row'
    ? box.width - parseFloat(style.borderLeftWidth) - parseFloat(style.borderRightWidth)
    : box.height - parseFloat(style.borderTopWidth) - parseFloat(style.borderBottomWidth)
}

function cellOf(element, axis) {
  return parseFloat(getComputedStyle(element).getPropertyValue(axis === 'row' ? '--layout-cell-width' : '--layout-cell-height'))
}

function room(part) {
  if (part.length <= 0 || part.length <= part.minimum * part.cell) return 0
  return part.counted ? Math.max(0, part.count - part.minimum) * part.cell : part.length - part.minimum * part.cell
}

// A counted part that grows takes whole cells, so a counted part gives
// past what is left only first, where a part sizing by weight can give
// the excess back: giving less would leave the edge up to a cell behind
// the pointer.
function given(part, left, whole) {
  const r = room(part)
  if (r <= 0 || left <= 0) return 0
  if (!part.counted) return Math.min(r, left)
  const cells = left / part.cell
  return Math.min(r, ({ near: Math.round, under: (n) => Math.floor(n + 1e-9), over: (n) => Math.ceil(n - 1e-9) })[whole](cells) * part.cell)
}

// The nearest part on the other side takes all the travel the parts give,
// so the parts changed keep their total length and no other part moves.
// A counted grower that cannot use all it was given asks again for at
// least a cell less, so the passes are no more than the cells it wanted.
function lengths(before, after, travel) {
  const [grower, givers] = travel > 0 ? [before[0], after] : [after[0], before]
  const capacity = givers.reduce((sum, part) => sum + room(part), 0)
  const cell = grower.cell
  let wanted = grower.counted
    ? Math.min(Math.round(Math.abs(travel) / cell), Math.floor(capacity / cell + 1e-9)) * cell
    : Math.min(Math.abs(travel), capacity)
  let whole = grower.counted ? 'over' : 'near'
  const passes = Math.floor(wanted / cell) + 2
  for (let pass = 0; pass < passes; pass++) {
    const gifts = new Map()
    let left = wanted
    for (const part of givers) {
      const g = given(part, left, whole)
      if (g > 0) gifts.set(part, g)
      left -= g
    }
    let total = wanted - left
    if (grower.counted) {
      let excess = total - Math.floor(total / cell + 1e-9) * cell
      for (const part of [...givers].reverse()) {
        if (excess <= 1e-9 || part.counted || !gifts.has(part)) continue
        const back = Math.min(excess, gifts.get(part))
        gifts.set(part, gifts.get(part) - back)
        excess -= back
        total -= back
      }
      if (excess > 1e-9) {
        wanted = Math.min(wanted, Math.floor(total / cell + 1e-9) * cell)
        whole = 'under'
        continue
      }
    }
    const result = new Map()
    for (const [part, g] of gifts) if (g > 0) result.set(part, part.length - g)
    if (total > 0) result.set(grower, grower.length + total)
    return result
  }
  return new Map()
}

function readQuestion(host) {
  const text = host.getAttribute('drag')
  if (text === null) return null
  const fail = () => {
    throw new Error(`tuna-split: the attribute drag is ${JSON.stringify(text)}`)
  }
  let value = null
  try {
    value = JSON.parse(text)
  } catch (e) {}
  const entries = (list) => Array.isArray(list) && list.length > 0 && list.every((entry) =>
    entry !== null && Number.isInteger(entry.index) && entry.index >= 0 && Number.isFinite(entry.minimum) && typeof entry.counted === 'boolean')
  return value !== null && Number.isInteger(value.q) && Number.isInteger(value.index) && Number.isInteger(value.clicks)
    && (value.axis === 'row' || value.axis === 'column') && entries(value.before) && entries(value.after) ? value : fail()
}

// A split's parts are the server's and stay in the page's scope, so the
// element is no Rocket component, which would take them for its own. The
// lengths a hand has reached are rules of a sheet in its shadow root: no
// attribute the server drew is written, so no screen undoes them and
// none has to be told apart from them.
customElements.define('tuna-split', class extends HTMLElement {
  static observedAttributes = ['drag']
  #sheet = new CSSStyleSheet()
  #listening = null
  // One press is kept, the newest: its question comes a round trip after
  // it, when it may be over, and a press that is never asked about, as a
  // double click's second, is forgotten at the next.
  #press = null
  #q = null
  #drag = null
  #again = null

  connectedCallback() {
    if (this.shadowRoot === null) {
      const root = this.attachShadow({ mode: 'open' })
      root.adoptedStyleSheets = [this.#sheet]
      root.append(document.createElement('slot'))
    }
    this.#listening = new AbortController()
    const listen = (target, type, handler) => target.addEventListener(type, handler, { signal: this.#listening.signal })
    listen(this, 'pointerdown', (e) => this.#pressed(e))
    listen(this, 'mousedown', (e) => {
      if (this.#press !== null && this.#press.clicks === null) this.#press.clicks = e.detail
    })
    listen(this.shadowRoot.firstElementChild, 'slotchange', () => this.#check())
    this.#asked()
  }

  // Without this the browser disconnects and connects an element that a
  // morph moves, and a drag under a hand would end.
  connectedMoveCallback() {}

  disconnectedCallback() {
    this.#listening.abort()
    this.#listening = null
    this.#release()
    this.#press = null
    this.#end()
    this.#q = null
  }

  attributeChangedCallback() {
    if (this.#listening !== null) this.#asked()
  }

  // A press is the split's when it is on a divider of one of its own
  // parts: one inside a part is a split's drawn there. A finger's press
  // is one click, since no mousedown comes to count it. The pointer is
  // captured so that the release is told of the divider, whatever lies
  // under it by then.
  #pressed(e) {
    if (e.button !== 0 || !e.isPrimary || !(e.target instanceof Element)) return
    const divider = e.target.closest('.split-divider')
    const child = divider?.parentElement
    if (child == null || child.parentElement !== this) return
    const held = this.#press
    if (held !== null && held.down) {
      // The same pointer cannot press twice, so the release of its last
      // press was never told, as outside the window.
      if (held.pointer !== e.pointerId) return
      this.#up(held, null)
    }
    const press = { divider, index: Array.prototype.indexOf.call(this.children, child) + 1, clicks: e.pointerType === 'touch' ? 1 : null, pointer: e.pointerId,
                    x0: e.clientX, y0: e.clientY, x: e.clientX, y: e.clientY, moved: false, down: true, lost: false,
                    asked: false, listening: new AbortController() }
    this.#press = press
    divider.setPointerCapture(e.pointerId)
    // On the window, for the life of the press: a screen may replace the
    // divider, which ends the capture, and the release then goes to
    // whatever lies under the pointer.
    const listen = (type, handler) => window.addEventListener(type, handler, { signal: press.listening.signal })
    const own = (handler) => (event) => {
      if (event.pointerId === press.pointer) handler(event)
    }
    listen('pointermove', own((event) => {
      if ((event.buttons & 1) === 0) return this.#up(press, event)
      this.#moved(press, event)
      if (this.#following(press) && this.#check()) this.#follow()
    }))
    listen('pointerup', own((event) => this.#up(press, event)))
    listen('pointercancel', own(() => this.#lose(press)))
    listen('blur', () => this.#up(press, null))
    // A move of the press, told as the page's pointer input, would wait
    // behind the command that asks about the press and count as typed
    // after it. It is stopped at the window, before any listener there
    // that is not capturing, wherever it is aimed: the divider's capture
    // ends if a screen replaces the divider. A pointer's move comes
    // before the mouse's, so a move with the button up has ended the
    // press, and this listener with it, and goes on to whatever else
    // keeps the press.
    window.addEventListener('mousemove', (event) => event.stopPropagation(), { capture: true, signal: press.listening.signal })
  }

  #moved(press, e) {
    press.x = e.clientX
    press.y = e.clientY
    // The page's pointer action takes a release within its threshold for
    // a click, so a drag stores nothing below one.
    if (Math.hypot(press.x - press.x0, press.y - press.y0) > dragThreshold) press.moved = true
  }

  #stop(press) {
    press.down = false
    press.listening.abort()
    if (press.divider.hasPointerCapture(press.pointer)) press.divider.releasePointerCapture(press.pointer)
  }

  #release() {
    if (this.#press !== null && this.#press.down) this.#stop(this.#press)
  }

  #up(press, e) {
    if (!press.down) return
    if (e !== null) this.#moved(press, e)
    this.#stop(press)
    if (this.#following(press) && this.#check()) {
      this.#follow()
      this.#finish()
    }
  }

  #lose(press) {
    if (!press.down) return
    press.lost = true
    this.#stop(press)
    if (this.#following(press)) this.#cancel()
  }

  #following(press) {
    return this.#drag !== null && !this.#drag.done && this.#drag.press === press
  }

  // Whether what is followed is still the split's: a screen may have
  // taken the divider or a part of the chain away.
  #check() {
    const drag = this.#drag
    if (drag === null || drag.done) return false
    if (drag.press.divider.parentElement?.parentElement === this && drag.parts.every((part) => part.element.parentElement === this)) return true
    if (drag.press.down) this.#stop(drag.press)
    this.#cancel()
    return false
  }

  // Each question is answered once, and any other question, or none,
  // ends what the last one left: an element that a morph gives to another
  // split keeps nothing of the split it was.
  #asked() {
    const question = readQuestion(this)
    if (question !== null && question.q === this.#q) return
    this.#end()
    this.#q = question === null ? null : question.q
    if (question === null) return
    const press = this.#press
    if (press === null || press.asked || press.lost || press.index !== question.index || press.clicks !== question.clicks) return this.#answer(null)
    press.asked = true
    const part = (entry) => {
      const element = this.children[entry.index]
      if (element === undefined) return null
      const length = lengthOf(element, question.axis)
      const cell = cellOf(element, question.axis)
      return { index: entry.index, element, length, cell, counted: entry.counted, minimum: entry.minimum, count: Math.round(length / cell) }
    }
    const before = question.before.map(part)
    const after = question.after.map(part)
    if ([...before, ...after].includes(null) || press.divider.parentElement !== this.children[question.index - 1]) return this.#answer(null)
    this.#drag = { press, axis: question.axis, before, after, parts: [...before, ...after], lengths: new Map(), done: false }
    this.#follow()
    if (!press.down) this.#finish()
  }

  #follow() {
    const drag = this.#drag
    const { press } = drag
    if (!press.moved) return
    drag.lengths = lengths(drag.before, drag.after, drag.axis === 'row' ? press.x - press.x0 : press.y - press.y0)
    this.#sheet.replaceSync([...drag.lengths].map(([part, length]) =>
      `::slotted(:nth-child(${part.index + 1})) { flex: 0 0 ${length}px !important; }`).join('\n'))
  }

  // The sheet is kept: the screen that takes the question away brings
  // the stored lengths, or the old ones where the answer was refused.
  #finish() {
    const drag = this.#drag
    drag.done = true
    const changes = drag.parts.filter((part) => drag.lengths.has(part) && drag.lengths.get(part) !== part.length)
      .map((part) => ({ index: part.index, old: part.length, new: drag.lengths.get(part) }))
    if (changes.length === 0) this.#sheet.replaceSync('')
    this.#answer(changes)
  }

  #cancel() {
    this.#drag.done = true
    this.#sheet.replaceSync('')
    this.#answer(null)
  }

  #end() {
    clearTimeout(this.#again)
    this.#again = null
    if (this.#drag !== null && this.#drag.press.down) this.#stop(this.#drag.press)
    this.#drag = null
    this.#sheet.replaceSync('')
  }

  // The event does not bubble: a split around this one would post it a
  // second time.
  #answer(changes) {
    const q = this.#q
    let raised = 0
    const raise = () => {
      raised += 1
      this.dispatchEvent(new CustomEvent('tuna-drag', { detail: { q, changes } }))
      this.#again = raised < mostAnswers ? setTimeout(raise, answerWait) : null
    }
    raise()
  }
})
