import { rocket } from 'datastar'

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

rocket('tuna-scroller', {
  mode: 'light',
  props: ({ number, string, json }) => ({
    rev: number,
    showing: string,
    axis: string.default('y'),
    place: json.default(() => ({ n: 0 })),
    keep: json.default(() => ({ n: 0 })),
    edits: json.default(() => ({})),
    asks: number,
    reach: number.default(2),
  }),
  setup({ host, props, observeProps, cleanup }) {
    const view = host.parentElement
    // View lengths asked for beyond each edge, and the least left drawn there
    // before asking again.
    const ask = () => props.reach
    const near = () => props.reach / 2
    let content = null
    const doc = () => content.firstElementChild.nextElementSibling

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
    let placed = null
    let stepped = null
    let answered = null
    let kept = 0
    let armed = false
    let owed = false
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

    // The rows run down the box or across it. What lies along them, and
    // across them, is read and written through these.
    const X = props.axis === 'x'
    const offset = () => (X ? view.scrollLeft : view.scrollTop)
    const offsetAcross = () => (X ? view.scrollTop : view.scrollLeft)
    const extent = () => (X ? view.scrollWidth : view.scrollHeight)
    const extentAcross = () => (X ? view.scrollHeight : view.scrollWidth)
    const length = () => (X ? view.clientWidth : view.clientHeight)
    const lengthAcross = () => (X ? view.clientHeight : view.clientWidth)
    const outer = () => (X ? view.offsetWidth : view.offsetHeight)

    // Positions are read against the view's own corner, so they are where
    // the reader sees a thing.
    function corner() {
      const r = view.getBoundingClientRect()
      return { x: r.left + view.clientLeft, y: r.top + view.clientTop }
    }

    // The box's own line and cell are lengths the stylesheet gives this
    // element as its size: a length in lh or ch computes to pixels there
    // though the element has no box.
    function cell() {
      const c = getComputedStyle(host)
      return { ch: parseFloat(c.inlineSize), lh: parseFloat(c.blockSize) }
    }

    // How far from each edge a followed element is kept: the box's scroll
    // padding, at most a quarter of the box, so that two margins never
    // meet.
    function padding() {
      const c = getComputedStyle(view)
      const within = (px, size) => Math.min(parseFloat(px) || 0, size / 4)
      return {
        top: within(c.scrollPaddingTop, view.clientHeight), bottom: within(c.scrollPaddingBottom, view.clientHeight),
        left: within(c.scrollPaddingLeft, view.clientWidth), right: within(c.scrollPaddingRight, view.clientWidth),
      }
    }

    // A row laid out by its children alone has no box of its own, so it
    // starts where its first descendant that has one does.
    function boxed(el) {
      if (el.getClientRects().length > 0) return el
      for (const inner of el.querySelectorAll('*')) if (inner.getClientRects().length > 0) return inner
      return el
    }

    // A piece that flows downward starts where its first row of text does.
    function edgeOf(el, across, o) {
      const box = boxed(el)
      return across ? box.getBoundingClientRect().left - o.x : (box.getClientRects()[0] ?? box.getBoundingClientRect()).top - o.y
    }

    // Which way a cut line's pieces run is the browser's to say: the
    // line's own style, which nothing drawn names.
    function flows(line) {
      const space = getComputedStyle(line).whiteSpace
      return space !== 'pre' && space !== 'nowrap'
    }

    const startAt = (l, k, o) =>
      k < l.els.length ? edgeOf(l.els[k], l.across, o) - (l.inset?.[k] ?? 0) : edgeOf(l.trail, l.across, o)

    function list(l, o) {
      l.starts = new Array(l.els.length + 1)
      for (let k = 0; k <= l.els.length; k++) l.starts[k] = startAt(l, k, o)
      l.hi = l.lo + l.els.length
      l.total = l.hi + +l.trail.dataset.tunaCount
      l.leadStart = edgeOf(l.lead, l.across, o)
      return l
    }

    // Which stand-in is which is its place in the markup: first and last
    // in the content, first and last in a line cut across.
    function scan() {
      const o = corner()
      const found = []
      // A row belongs to the nearest scroller around it: what lies in a
      // scroller inside this one is that one's.
      const inner = new Set([...content.querySelectorAll(host.localName)].map((other) => other.parentElement))
      const own = (el) => {
        for (let e = el.parentElement; e !== content; e = e.parentElement) if (inner.has(e)) return false
        return true
      }
      for (const el of content.querySelectorAll('[data-tuna-row], [data-tuna-piece]')) {
        if (inner.size > 0 && !own(el)) continue
        if (el.hasAttribute('data-tuna-row')) found.push({ el, n: +el.dataset.tunaRow, pieces: [] })
        else found[found.length - 1].pieces.push(el)
      }
      const els = []
      const inset = []
      const lines = []
      let lo = null
      for (const row of found) {
        // Pieces lie across the rows or flow along them: where the rows
        // themselves run across, a row is drawn whole.
        const down = !X && row.pieces.length > 0 && flows(row.el)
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
        if (X || row.pieces.length === 0) continue
        const r = row.el.getBoundingClientRect()
        lines.push(list({ els: row.pieces, lo: +row.pieces[0].dataset.tunaPiece, lead: row.el.firstElementChild, trail: row.el.lastElementChild,
                          across: true, n: row.n, top: r.top - o.y, bottom: r.bottom - o.y }, o))
      }
      return list({ els, inset, lo, lead: content.firstElementChild, trail: content.lastElementChild, across: X, lines }, o)
    }

    const inView = (line) => line.bottom > 0 && line.top < view.clientHeight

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
      setStandIn(s.lead, X, lead + rows.fix)
      setStandIn(s.trail, X, trail)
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
      else if (hand && atEnd) lay = { i: s.total - 1, f: 1, at: length(), edge: 'end' }
      else if (hand && range > 0 && offset() <= 0) lay = { i: 0, f: 0, at: 0, edge: 'start' }
      else if (top.blank) lay = { ...childAt(s, rows, kept.along), at: kept.along }
      const left = new Map()
      for (const line of s.lines) {
        if (!inView(line)) continue
        const t = sizesOf(line)
        const c = childAt(line, t, 0)
        let named = null
        if (hand && offsetAcross() <= 0) {
          named = { i: 0, f: 0, at: 0, start: true }
        } else if (c.blank) {
          const k = childAt(line, t, kept.across)
          named = k.blank ? { i: k.i, f: k.f, at: kept.across } : { i: c.i, f: c.f, at: 0 }
        }
        left.set(line.n, { i: c.i, f: c.f, at: c.blank ? 0 : line.starts[c.i - line.lo], named })
      }
      held = {
        top, left, lay, basis,
        lo: s.lo, starts: s.starts, edits: [],
        size: outer(),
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
      if (along !== undefined) view[X ? 'scrollLeft' : 'scrollTop'] = along
      if (across !== undefined) view[X ? 'scrollTop' : 'scrollLeft'] = across
      known = look()
      if (held !== null) {
        held.along += offset() - was.along
        held.across += offsetAcross() - was.across
      }
    }

    // A scroll to an offset the page did not write is a hand's, unless
    // the browser made it: when the range shrinks under the offset, the
    // browser moves the offset down by no more than the range shrank, and
    // sends no scrollend after it. The range is the extent less the box,
    // and shrinks as either changes; where it ends is the browser's to
    // work out: a gutter kept for scroll bars it hides counts in it.
    const scrolled = (now, was, extent, before, box, boxBefore) =>
      Math.abs(now - was) >= 0.5 && !(now < was && before - extent + box - boxBefore >= was - now - 1)
    const byHand = () => scrolled(view.scrollTop, known.top, view.scrollHeight, known.height, view.clientHeight, known.boxHeight)
      || scrolled(view.scrollLeft, known.left, view.scrollWidth, known.width, view.clientWidth, known.boxWidth)
    const look = () => ({ top: view.scrollTop, left: view.scrollLeft, height: view.scrollHeight, width: view.scrollWidth,
                          boxHeight: view.clientHeight, boxWidth: view.clientWidth })

    // A screen that draws fewer rows above leaves the content shorter
    // until the stand-ins have their sizes again, and the browser moves an
    // offset past the content's end back to it. Its scroll event comes
    // later, when the range is back, and would be taken for a hand's: so
    // the offsets are looked at here, while the range is the short one.
    function clamped() {
      if (hand || byHand()) return
      if (held !== null) {
        held.along += offset() - (X ? known.left : known.top)
        held.across += offsetAcross() - (X ? known.top : known.left)
      }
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
      const outer = view.getBoundingClientRect()
      const inner = content.getBoundingClientRect()
      const wrapped = doc().getBoundingClientRect()
      pinned = true
      meanPieceHeld = meanPiece()
      rows.held = rows.mean()
      for (const t of lines.values()) t.held = t.mean()
      setStyle(view, 'box-sizing', 'border-box')
      setStyle(view, 'block-size', `${outer.height}px`)
      setStyle(view, 'inline-size', `${outer.width}px`)
      setStyle(view, 'flex', 'none')
      setStyle(content, 'box-sizing', 'border-box')
      setStyle(content, 'block-size', `${inner.height}px`)
      setStyle(content, 'inline-size', `${Math.max(inner.width, view.scrollWidth)}px`)
      setStyle(content, 'overflow', 'clip')
      setStyle(doc(), 'box-sizing', 'border-box')
      setStyle(doc(), 'inline-size', `${wrapped.width}px`)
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
        view.style.removeProperty(name)
        content.style.removeProperty(name)
        doc().style.removeProperty(name)
      }
    }

    // The scroll range is as wide as the widest thing this page has laid
    // out, a line cut across counting what its stand-ins stand for, and
    // never narrower than where the reader is, so the sideways place holds
    // when the widest row is not drawn. The floor is a custom property the
    // stylesheet gives to an empty box, never a size of the box text wraps
    // in.
    function reach(extra) {
      if (X) return
      widest = Math.max(widest, doc().scrollWidth)
      const size = Math.ceil(Math.max(widest, extra ?? view.scrollLeft + view.clientWidth))
      setStyle(content, '--views-floor', size > view.clientWidth ? `${size}px` : null)
    }

    // Sizes measured under another document, width or wrapping say nothing
    // of what is drawn now.
    function forget() {
      content = view.querySelector(':scope > .view-content')
      const { ch, lh } = cell()
      const b = `${props.showing} ${view.className} ${lengthAcross()} ${ch} ${lh}`
      if (b === basis) return
      const other = basis !== null && !basis.startsWith(`${props.showing} `)
      basis = b
      rows = new Sizes()
      lines = new Map()
      pieces = { sum: 0, n: 0 }
      widest = 0
      // A hand on the old document says nothing of where to show this
      // one, and until this one is placed the view shows nothing.
      if (other) {
        held = null
        hand = false
        pressed = false
        guest = null
        unseen = true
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
        setStandIn(s.lead, X, (written.get(s.lead) ?? 0) - shift)
        return
      }
      const from = offset()
      const exact = from + shift
      const whole = Math.max(0, Math.round(exact))
      unpin()
      if (whole > 0) setStandIn(s.lead, X, (written.get(s.lead) ?? 0) - (exact - whole))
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

    // Put back what CAPTURE found. What stood at an edge keeps its pixels
    // there; when the sizes were forgotten since, as after a resize, it
    // keeps its share past the edge instead, since it may have another
    // size.
    function hold(s) {
      if (held === null) return
      const scrolledY = offset() - held.along
      const scrolledX = offsetAcross() - held.across
      const resized = held.basis !== basis
      const lay = held.lay
      if (tailing() && !hand) {
        const from = offset()
        unpin()
        write(extent(), undefined, from)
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
        let k = under(held.starts, scrolledY)
        while (k < held.starts.length - 2 && renumbered(k) === null) k++
        const n = renumbered(k)
        const b = n === null ? null : box(s, n)
        if (b !== null) move(s, b.start - (held.starts[k] - scrolledY))
      }
      for (const line of s.lines) {
        const was = held.left.get(line.n)
        if (was === undefined) continue
        const named = was.named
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
      return X ? { along: h, across: v } : { along: v, across: h }
    }
    function inside() {
      const pad = padding()
      const [h, v] = [[pad.left, view.clientWidth - pad.right], [pad.top, view.clientHeight - pad.bottom]]
      return X ? { along: h, across: v } : { along: v, across: h }
    }

    // Show what spans A to B across the rows by the least move, and at
    // offset 0 when it shows there: a view goes back to its start as soon
    // as it can. An offset is kept in whole pixels: the one past the least
    // move leaves the element inside the padding, the nearer one may not.
    function showAcross([a, b], [lo, hi]) {
      const by = least(a, b, lo, hi)
      if (by === 0) return
      const to = b + offsetAcross() <= hi ? 0 : by > 0 ? Math.ceil(offsetAcross() + by) : Math.floor(offsetAcross() + by)
      reach(to + lengthAcross())
      write(undefined, to)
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
      armed = !hand
    }
    const tailing = () => armed && props.keep.to === 'end'
    function follow(s) {
      if (!armed || hand || typeof props.keep.to !== 'string' || tailing()) return false
      const el = document.getElementById(props.keep.to)
      if (el === null || !view.contains(el)) return false
      const at = spanOf(el, corner())
      const box = inside()
      moved = false
      move(s, least(at.along[0], at.along[1], box.along[0], box.along[1]))
      showAcross(at.across, box.across)
      if (moved) owed = true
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
      if (hand || (p.mine && placed !== null)) {
        placed = p.n
        owed ||= hand
        return true
      }
      const { ch, lh } = cell()
      const [unit, unitAcross] = X ? [ch, lh] : [lh, ch]
      const el = typeof p.to === 'string' ? document.getElementById(p.to) : null
      if (typeof p.to === 'string' && (el === null || !view.contains(el))) return false
      if (Array.isArray(p.to) && box(s, p.to[0]) === null) return false
      // What this page last told answered the screen before this placement.
      told = ''
      if (p.by || p.cells) {
        const from = [offset(), offsetAcross()]
        const step = p.cells ? (n, size, cell) => n * cell : (by, size, cell) => by * size - Math.sign(by) * (p.off ?? 0) * cell
        const by = p.cells ?? p.by
        const [along, across] = [step(by[X ? 0 : 1], length(), unit), step(by[X ? 1 : 0], lengthAcross(), unitAcross)]
        move(s, along)
        if (across !== 0) write(undefined, offsetAcross() + across)
        const went = [along === 0 ? 0 : round((offset() - from[0]) / along), across === 0 ? 0 : round((offsetAcross() - from[1]) / across)]
        stepped = X ? went : [went[1], went[0]]
      } else if (el !== null) {
        const at = spanOf(el, corner())
        const box = inside()
        const point = p.at === 'end' ? at.along[1] : p.at === 'center' ? (at.along[0] + at.along[1]) / 2 : at.along[0]
        move(s, point - edge(p.at, p.off, unit, box.along[0], box.along[1]))
        showAcross(at.across, box.across)
      } else if (p.to) {
        // A box millions of pixels from the view is read to the nearest
        // half pixel, so it is read again once the offset has brought it
        // to the edge.
        for (let pass = 0; pass < 2; pass++) {
          const b = box(s, p.to[0])
          move(s, b.start + p.to[1] * b.size - edge(p.at, p.off, unit, 0, length()))
        }
      } else if (offset() !== 0) {
        write(0)
      }
      if (el === null && !p.by && !p.cells) {
        const x = Math.round((p.x ?? 0) * unitAcross)
        reach(x + lengthAcross())
        if (offsetAcross() !== x) write(undefined, x)
        for (const [n, i, f] of p.left ?? []) {
          const line = s.lines.find((x) => x.n === n)
          const b = line && box(line, i)
          if (b) moveAcross(line, b.start + f * b.size)
        }
      }
      placed = p.n
      owed = true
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
      const shows = (r, across) => (across ? r.width > 0 && r.right - o.x > 0.5 && r.left - o.x < view.clientWidth - 0.5
        : r.height > 0 && r.bottom - o.y > 0.5 && r.top - o.y < view.clientHeight - 0.5)
      for (const l of [s, ...s.lines]) {
        for (const si of [l.lead, l.trail]) {
          if (+si.dataset.tunaCount === 0) continue
          const r = si.getBoundingClientRect()
          if (l === s ? shows(r, X) : shows(r, false) && shows(r, true)) return false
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
      if (version !== undefined && e.version !== version) {
        // The widest row may be among those an edit took.
        widest = 0
        if (e.kept && e.since === version && total !== null) {
          const [before, after] = e.kept
          const from = total - after
          const shift = s.total - total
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
        }
      }
      version = e.version
      total = s.total
    }

    // After a screen, a resize or a font: measure, size the stand-ins, and
    // put back what the reader was looking at.
    function settle() {
      changed()
      forget()
      if (content === null || content.children.length < 3) return
      clamped()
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
      }
      watch()
      // What a placement or a keep moved is told in this task: a frame
      // asked for now may start a display's whole interval later.
      if (owed && !hand) tellNow()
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
    // A placement that carries a question is answered once, by the first
    // facts told when the page has taken the placement and what is drawn
    // covers the box: before that the rows at its edges are stand-ins,
    // and the facts name rows the page has not measured. A placement the
    // page passed over under a hand is answered like one it carried out,
    // since the command that asked waits either way.
    function tell(s, rest) {
      const question = props.place.q
      const answering = question !== undefined && question !== answered && placed === props.place.n && covered(s)
      const height = length()
      const width = lengthAcross()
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
      const c = getComputedStyle(view)
      const room = (size, a, b) => size - (parseFloat(a) || 0) - (parseFloat(b) || 0)
      const cells = [Math.floor(room(view.clientWidth, c.paddingLeft, c.paddingRight) / ch),
        Math.floor(room(view.clientHeight, c.paddingTop, c.paddingBottom) / lh)]
      const sized = String(cells) !== cellsTold
      if (!asking && !rest && !owed && !sized && !answering) return
      const left = []
      for (const [n, piece] of held.left) left.push([n, piece.i, round(piece.f)])
      // At the end of its range the box is at the content's end, though
      // the last rows are stand-in and the range an estimate. A rest is
      // told as the hand left it: rows may have come in below since.
      const ended = rest ? reached : offset() >= extent() - height - 1
      const bottom = ended ? { i: s.total - 1, f: 1 } : childAt(s, rows, height)
      const facts = { version, top: [held.top.i, round(held.top.f)], bottom: [bottom.i, round(bottom.f)], x: round(offsetAcross() / (X ? lh : ch)), left }
      if (placed !== null) facts.placed = placed
      if (stepped !== null) facts.moved = stepped
      if (sized) facts.cells = cells
      if (asking) {
        facts.ask = { rows: [down.lo, down.hi], pieces: across }
        // Lines the page has not laid out take the pieces the mean piece
        // puts under the view.
        const mean = meanPiece()
        if (mean > 0) {
          facts.ask.other = [Math.max(0, Math.floor((offsetAcross() - ask() * width) / mean)), Math.ceil((offsetAcross() + (1 + ask()) * width) / mean) + 1]
        }
      }
      if (rest) facts.rest = true
      if (answering) facts.q = question
      owed = false
      // How far a step went is the answer's to tell, and the facts told
      // before the answer are not it.
      if (answering || question === undefined) stepped = null
      cellsTold = String(cells)
      const text = JSON.stringify(facts)
      if (text === told) return
      told = text
      if (asking) asked = true
      if (answering) answered = question
      host.dispatchEvent(new CustomEvent('tuna-facts', { detail: facts }))
    }

    let resting = false
    let reached = false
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
    // what the second hold laid, so it takes that as found.
    function atFrame(now) {
      if (content === null || content.children.length < 3) return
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
      if (moved) {
        if (!now) return onFrame()
        s = scan()
        capture(s)
      }
      if (unseen && placed === props.place.n && covered(s)) unseen = false
      setStyle(content, 'opacity', unseen ? '0' : null)
      tell(s, resting)
      resting = false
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
      reached = offset() >= extent() - length() - 1
      // A view left at its end by the hand is kept there again.
      armed = props.keep.to === 'end' && reached
      // A key that brought the rest is posted after this returns, and
      // runs on the place the rest makes.
      settle()
      if (resting) tellNow()
    }

    // A hand on this scroller is told to the scrollers around it by an
    // event that bubbles, and they pin their own boxes until it rests: a
    // box that changed size or moved under a held thumb would move the
    // thumb.
    const tellAround = (on) => host.dispatchEvent(new CustomEvent('tuna-hand', { bubbles: true, detail: { on } }))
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
      pin()
    }

    const onScroll = () => {
      if (!hand && byHand()) grab()
      scrolling = hand
      known = look()
      // A hand's scroll may come and end within one frame, with no
      // capture between: it has left the end, or come to it, by then.
      if (hand && held !== null) held.end = offset() >= extent() - length() - 1
      onFrame()
    }
    const onScrollEnd = () => {
      scrolling = false
      rest()
    }
    const onPress = (e) => {
      if (e.target !== view) return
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
    const onTouch = () => {
      touches++
      grab()
    }
    const onTouchEnd = (e) => {
      touches = e.touches.length
    }
    // A key, a press off the view's own bars or a resize of the window
    // brings rest before it is handled. A scroll the browser makes of
    // itself is a hand's like any other, and not every one is followed by
    // a scrollend: Chromium moves an offset written after a thumb drag by
    // a pixel at a later frame and sends none.
    const onElsewhere = (e) => {
      if (e.target !== view) rest()
    }

    // The page sizes the stand-ins, so it watches the view and the
    // document's box: an image that loads or a font that swaps changes a
    // row's size with no screen. SEEN holds each size as last measured, so
    // the observer's report of what the page itself laid out says nothing
    // new.
    const seen = new WeakMap()
    let watched = null
    const resized = new ResizeObserver((entries) => {
      for (const entry of entries) {
        const r = entry.target.getBoundingClientRect()
        const old = seen.get(entry.target)
        if (old === undefined || Math.abs(old.w - r.width) > unit || Math.abs(old.h - r.height) > unit) return settle()
      }
    })

    function watch() {
      if (doc() !== watched) {
        if (watched !== null) resized.unobserve(watched)
        resized.observe(doc())
        watched = doc()
      }
      for (const el of [view, watched]) {
        const r = el.getBoundingClientRect()
        seen.set(el, { w: r.width, h: r.height })
      }
    }

    resized.observe(view)
    view.addEventListener('scroll', onScroll, { passive: true })
    view.addEventListener('scrollend', onScrollEnd)
    view.addEventListener('tuna-hand', onGuest)
    view.addEventListener('pointerdown', onPress)
    view.addEventListener('touchstart', onTouch, { passive: true })
    view.addEventListener('touchend', onTouchEnd, { passive: true })
    view.addEventListener('touchcancel', onTouchEnd, { passive: true })
    window.addEventListener('pointerup', onRelease, true)
    window.addEventListener('pointercancel', onRelease, true)
    window.addEventListener('pointerdown', onElsewhere, true)
    window.addEventListener('keydown', rest, true)
    window.addEventListener('resize', rest)
    document.fonts?.addEventListener('loadingdone', settle)
    // Every screen sets REV once it is applied, on every scroller: one
    // whose view it left as it was settles for nothing. The view's margins
    // and tab stops are set on the box around it and change no size the
    // page watches. The browser may hand a screen's records to the
    // observer before REV arrives or after, so what it is handed is kept
    // until then. A style the morph keeps is one the page wrote, and a
    // scroller's host is rewritten by its component at every screen.
    let touched = false
    const counts = (records) =>
      records.some((r) => r.type !== 'attributes' || (r.target.localName !== host.localName
        && !(r.attributeName === 'style' && r.target.getAttribute('data-preserve-attr')?.split(' ').includes('style'))))
    const changes = new MutationObserver((records) => {
      touched ||= counts(records)
    })
    changes.observe(view, { subtree: true, childList: true, characterData: true, attributes: true })
    changes.observe(view.parentElement, { attributes: true })
    const changed = () => {
      const was = touched
      touched = false
      return counts(changes.takeRecords()) || was
    }
    const propNames = Object.keys(props).filter((name) => name !== 'rev')
    let propsSeen = null
    // The props change before the rest of the screen is morphed.
    let pending = false
    const arrived = () => {
      asked = false
      const now = propNames.map((name) => host.getAttribute(name)).join('\n')
      if (now === propsSeen && !changed()) return
      propsSeen = now
      if (pending) return
      pending = true
      queueMicrotask(() => {
        pending = false
        settle()
      })
    }
    observeProps(arrived)
    arrived()
    cleanup(() => {
      view.removeEventListener('scroll', onScroll)
      view.removeEventListener('scrollend', onScrollEnd)
      view.removeEventListener('tuna-hand', onGuest)
      view.removeEventListener('pointerdown', onPress)
      view.removeEventListener('touchstart', onTouch)
      view.removeEventListener('touchend', onTouchEnd)
      view.removeEventListener('touchcancel', onTouchEnd)
      window.removeEventListener('pointerup', onRelease, true)
      window.removeEventListener('pointercancel', onRelease, true)
      window.removeEventListener('pointerdown', onElsewhere, true)
      window.removeEventListener('keydown', rest, true)
      window.removeEventListener('resize', rest)
      document.fonts?.removeEventListener('loadingdone', settle)
      resized.disconnect()
      changes.disconnect()
      cancelAnimationFrame(frame)
      unpin()
    })
  },
})
