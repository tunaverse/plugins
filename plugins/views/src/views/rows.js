// Positions are read from the marks the server drew, as a spot is: text
// counts from its nearest mark with a position, one position a code
// point, or one for every so many where the mark says a token is drawn
// as several characters. An element marked as a token that ends past
// where it starts, and holds no other mark, stands whole for its
// positions. A token with no end, or one that ends where it starts, is
// drawn text that holds no position. A marked text that draws nothing
// still holds its position: a cursor stands in an empty field.
import { codePoints } from 'views-marks'

const graphemes = new Intl.Segmenter(undefined, { granularity: 'grapheme' })
const rightToLeft = /[\p{Script=Hebrew}\p{Script=Arabic}\p{Script=Syriac}\p{Script=Thaana}\p{Script=Nko}]/u
const letter = /\p{L}/u
const word = /^([tn])(\d+)(?:x(\d+))?$/
const inLine = /^(inline|contents|ruby)/

// A walk that finds no new row after this many probes is in a layout
// this reader cannot follow.
const mostProbes = 64
// Boxes are laid in 64ths of a pixel, so edges nearer than this are one.
const near = 1

export class Unreadable extends Error {}

export function placeOf(el) {
  const marks = el.getAttribute('data-tuna-at')
  if (marks === null) return null
  for (const w of marks.split(' ')) {
    const m = word.exec(w)
    if (m !== null) return { token: m[1] === 'n', at: +m[2], per: m[3] === undefined ? 1 : +m[3] }
  }
  return null
}

// From FROM, a step at a time, to the first place PRED holds; it holds
// from there to END.
function firstFrom(from, step, end, pred) {
  let no = from
  let yes = end
  for (let d = 1; ; d *= 2) {
    const i = from + step * d
    if (step > 0 ? i >= end : i <= end) break
    if (pred(i)) {
      yes = i
      break
    }
    no = i
  }
  while (Math.abs(yes - no) > 1) {
    const mid = no + step * (Math.abs(yes - no) >> 1)
    if (pred(mid)) yes = mid
    else no = mid
  }
  return yes
}

const away = (r, x) => (x < r.left ? r.left - x : x > r.right ? x - r.right : 0)

// What ROOTS hold, read as it is laid out now, but for what lies in an
// element FOREIGN says is another's. X is counted from LEFT. Nothing
// read is kept past the task that reads it: a layout changes with no
// word to this code.
export function read(roots, left, foreign) {
  const blocks = []
  const byElement = new Map()
  const blockElements = new Map()
  const range = document.createRange()
  // How many stand-ins for content the page does not hold the walk has
  // passed: two things read with the same count have nothing left out
  // between them.
  let gaps = 0

  function blockElement(el) {
    let found = blockElements.get(el)
    if (found === undefined) {
      found = inLine.test(getComputedStyle(el).display) && el.parentElement !== null ? blockElement(el.parentElement) : el
      blockElements.set(el, found)
    }
    return found
  }

  function blockOf(el) {
    const at = blockElement(el)
    let b = byElement.get(at)
    if (b === undefined) {
      b = { el: at, runs: [], units: null, emptyAt: null, index: blocks.length, gaps }
      byElement.set(at, b)
      blocks.push(b)
    }
    return b
  }

  // A marked text that draws nothing. One that is a block is a row of
  // its own; one laid in a line of other things is a place in that
  // line, as wide as nothing.
  function empty(el, at) {
    const b = blockOf(el)
    if (b.el === el) b.emptyAt ??= at
    else b.runs.push({ el, start: at, end: at, gaps })
  }

  function walk(node, owner) {
    for (const child of node.childNodes) {
      if (child.nodeType === Node.TEXT_NODE) {
        if (owner === null || child.data.length === 0) continue
        blockOf(child.parentElement).runs.push({ node: child, at: owner.at, per: owner.per, from: owner.count, gaps })
        owner.count += codePoints(child.data)
        owner.held = true
      } else if (child.nodeType === Node.ELEMENT_NODE && !foreign(child)) {
        if (child.hasAttribute('data-tuna-count')) {
          if (+child.getAttribute('data-tuna-count') > 0) gaps++
          continue
        }
        const place = placeOf(child)
        if (place === null) {
          walk(child, owner)
        } else if (!place.token) {
          const own = { at: place.at, per: place.per, count: 0, held: false }
          walk(child, own)
          if (!own.held) empty(child, place.at)
          if (owner !== null) owner.held = true
        } else if (child.querySelector('[data-tuna-at]') !== null) {
          walk(child, null)
          if (owner !== null) owner.held = true
        } else {
          const to = child.hasAttribute('data-to') ? +child.getAttribute('data-to') : place.at
          if (to > place.at) {
            blockOf(child.parentElement ?? child).runs.push({ el: child, start: place.at, end: to, gaps })
            if (owner !== null) owner.held = true
          }
        }
      }
    }
  }
  for (const root of roots) {
    const place = placeOf(root)
    if (place !== null && !place.token) {
      const own = { at: place.at, per: place.per, count: 0, held: false }
      walk(root, own)
      if (!own.held) empty(root, place.at)
    } else {
      walk(root, null)
    }
  }

  function unitsOf(b) {
    if (b.units !== null) return b.units
    const units = []
    let mixed = false
    for (const run of b.runs) {
      if (run.el !== undefined) {
        units.push({ el: run.el, start: run.start, end: run.end, way: 1, gaps: run.gaps })
        continue
      }
      const text = run.node.data
      if (run.per > 1) {
        let n = run.from
        let a = 0
        let i = 0
        for (const c of text) {
          i += c.length
          n++
          if (n % run.per === 0) {
            units.push({ node: run.node, a, b: i, start: run.at + n / run.per - 1, end: run.at + n / run.per, way: 1, gaps: run.gaps })
            a = i
          }
        }
        continue
      }
      let n = run.from
      for (const { segment, index } of graphemes.segment(text)) {
        const size = codePoints(segment)
        const way = rightToLeft.test(segment) ? -1 : letter.test(segment) ? 1 : 0
        if (way < 0) mixed = true
        units.push({ node: run.node, a: index, b: index + segment.length, start: run.at + n, end: run.at + n + size, way, gaps: run.gaps })
        n += size
      }
    }
    if (mixed) {
      // What lies between two units that run one way runs that way;
      // anything else runs as the block does.
      const base = getComputedStyle(b.el).direction === 'rtl' ? -1 : 1
      let before = base
      for (let i = 0; i < units.length; i++) {
        if (units[i].way !== 0) {
          before = units[i].way
          continue
        }
        let j = i
        while (j < units.length && units[j].way === 0) j++
        const after = j < units.length ? units[j].way : base
        for (let k = i; k < j; k++) units[k].way = before === after ? before : base
        i = j - 1
      }
    } else {
      for (const u of units) u.way = 1
    }
    b.mixed = mixed
    b.units = units
    return units
  }

  const plain = (r) => ({ left: r.left, right: r.right, top: r.top, bottom: r.bottom })

  // A unit's box, and where one laid over several rows ends: a unit
  // with no box, such as a space a line break took, has none.
  function boxOf(u) {
    if (u.box !== undefined) return u.box
    let rects
    if (u.el !== undefined) {
      rects = [...u.el.getClientRects()]
      if (rects.length === 0) {
        range.selectNodeContents(u.el)
        rects = [...range.getClientRects()]
      }
    } else {
      range.setStart(u.node, u.a)
      range.setEnd(u.node, u.b)
      rects = [...range.getClientRects()]
    }
    rects = rects.filter((r) => r.height > 0)
    u.box = rects.length > 0 ? plain(rects[0]) : null
    u.last = rects.length > 0 ? plain(rects[rects.length - 1]) : null
    return u.box
  }

  const outer = new Map()
  function outerOf(b) {
    let r = outer.get(b)
    if (r === undefined) {
      r = plain(b.el.getBoundingClientRect())
      outer.set(b, r)
    }
    return r
  }

  function emptyRow(b) {
    const r = outerOf(b)
    if (r.bottom - r.top <= 0) return null
    const c = getComputedStyle(b.el)
    const x = c.direction === 'rtl' ? r.right - (parseFloat(c.paddingRight) || 0) - (parseFloat(c.borderRightWidth) || 0)
      : r.left + (parseFloat(c.paddingLeft) || 0) + (parseFloat(c.borderLeftWidth) || 0)
    return { b, lo: 0, hi: 0, top: r.top, bottom: r.bottom, x }
  }

  // The edge of unit I of B where its text starts, LEAD, or ends.
  function edge(b, i, lead) {
    const u = unitsOf(b)[i]
    if (boxOf(u) === null) return null
    const r = lead ? u.box : u.last
    return { b, i, lead, x: lead === u.way > 0 ? r.left : r.right, top: r.top, bottom: r.bottom }
  }

  const rowStart = (b) => {
    const row = emptyRow(b)
    return row === null ? null : { b, i: -1, lead: true, x: row.x, top: row.top, bottom: row.bottom }
  }

  function edgesIn(b, pos) {
    const units = unitsOf(b)
    if (units.length === 0) return { lead: b.emptyAt === pos ? rowStart(b) : null, trail: null }
    let lo = 0
    let hi = units.length
    while (lo < hi) {
      const mid = (lo + hi) >> 1
      if (units[mid].end <= pos) lo = mid + 1
      else hi = mid
    }
    // LO is the first unit that ends after POS: it starts at POS or
    // holds it, and the one before may end there. So may a text that
    // draws nothing, standing at POS after the text that ends there:
    // where a row breaks between the two, an engine lays it on either
    // row, so the end of the text that is drawn is the place, and the
    // empty text's own only where no drawn text ends at POS.
    const starts = lo < units.length && units[lo].start === pos
    const holds = lo < units.length && units[lo].start < pos
    let last = lo - 1
    for (let i = last; i >= 0 && units[i].end === pos; i--) {
      if (units[i].start < pos) {
        last = i
        break
      }
    }
    const ends = last >= 0 && units[last].end === pos
    return {
      lead: starts ? edge(b, lo, true) : null,
      trail: holds ? edge(b, lo, false) : ends ? edge(b, last, false) : null,
    }
  }

  const firstOf = (b) => (unitsOf(b).length > 0 ? b.units[0].start : b.emptyAt)

  // The first thing laid out from unit I of block K on, the WAY given:
  // how many stand-ins the walk had passed when it read it, and for one
  // that follows, where it starts. Null where so many units have no box
  // that the search gives up, or what is read ends first.
  function laid(k, i, way) {
    for (let probes = 0; probes < mostProbes && k >= 0 && k < blocks.length; probes++) {
      const b = blocks[k]
      const units = unitsOf(b)
      if (i >= 0 && i < units.length) {
        if (boxOf(units[i]) !== null) return { gaps: units[i].gaps, edge: way > 0 ? edge(b, i, true) : null }
        i += way
        continue
      }
      if (units.length === 0 && b.emptyAt !== null) {
        const start = rowStart(b)
        if (start !== null) return { gaps: b.gaps, edge: way > 0 ? start : null }
      }
      k += way
      if (k >= 0 && k < blocks.length) i = way > 0 ? 0 : unitsOf(blocks[k]).length - 1
    }
    return null
  }

  // Where a cursor at POS on SIDE is drawn. A position is laid twice
  // where what ends at it and what starts at it lie apart; laid once,
  // either side names its one place.
  function caret(pos, side) {
    let lo = 0
    let hi = blocks.length
    while (lo < hi) {
      const mid = (lo + hi) >> 1
      const first = firstOf(blocks[mid])
      if (first !== null && first <= pos) lo = mid + 1
      else hi = mid
    }
    const found = [lo - 1, lo - 2].filter((k) => k >= 0).map((k) => edgesIn(blocks[k], pos))
    const leads = found.map((f) => f.lead).filter((e) => e !== null)
    const trails = found.map((f) => f.trail).filter((e) => e !== null)
    const order = side < 0 ? [...trails, ...leads] : [...leads, ...trails]
    if (order.length > 0) return order[0]
    // A position that nothing laid out starts or ends at, as before a
    // node that holds rows and draws no box of its own, is shown where
    // what follows it starts: but only where everything between what is
    // laid before it and what is laid after it is in the page. With a
    // stand-in between them the position may lie anywhere in the text
    // left out, and it is not laid out here; nor is one past either end
    // of what is read.
    if (lo < 1) return null
    const within = blocks[lo - 1]
    const units = unitsOf(within)
    let next = 0
    let end = units.length
    while (next < end) {
      const mid = (next + end) >> 1
      if (units[mid].end <= pos) next = mid + 1
      else end = mid
    }
    const before = laid(lo - 1, next - 1, -1)
    const after = next < units.length ? laid(lo - 1, next, 1) : lo < blocks.length ? laid(lo, 0, 1) : null
    return before === null || after === null || before.gaps !== after.gaps ? null : after.edge
  }

  function rowOf(b, i) {
    if (i < 0) return emptyRow(b)
    const units = unitsOf(b)
    const g = boxOf(units[i])
    if (g === null) return null
    const hi = firstFrom(i, 1, units.length, (j) => { const r = boxOf(units[j]); return r !== null && r.top >= g.bottom - near })
    const lo = firstFrom(i, -1, -1, (j) => { const r = boxOf(units[j]); return r !== null && r.bottom <= g.top + near }) + 1
    return { b, lo, hi, top: g.top, bottom: g.bottom }
  }

  // The block nearest the point among those at Y or past it the way
  // the walk goes. Blocks come in the order of their positions, and
  // their bottoms nearly so, so the ones near Y are found by halving.
  function blockAt(y, x, way) {
    let lo = 0
    let hi = blocks.length
    while (lo < hi) {
      const mid = (lo + hi) >> 1
      if (outerOf(blocks[mid]).bottom > y) hi = mid
      else lo = mid + 1
    }
    let best = null
    let least = Infinity
    for (let k = Math.max(0, lo - 16); k < Math.min(blocks.length, lo + 17); k++) {
      const r = outerOf(blocks[k])
      if (r.bottom - r.top <= 0) continue
      if (unitsOf(blocks[k]).length === 0 && blocks[k].emptyAt === null) continue
      let far
      if (r.top <= y && y < r.bottom) far = 0
      else if (way > 0 && r.top > y) far = r.top - y
      else if (way < 0 && r.bottom <= y) far = y - r.bottom
      else continue
      const d = far + away(r, x)
      if (d < least) [best, least] = [blocks[k], d]
    }
    return best
  }

  function rowAt(y, x, way) {
    const b = blockAt(y, x, way)
    if (b === null) return null
    const units = unitsOf(b)
    if (units.length === 0) return emptyRow(b)
    let k
    if (way > 0) {
      k = firstFrom(-1, 1, units.length, (j) => { const r = boxOf(units[j]); return r !== null && r.bottom > y })
      if (k >= units.length) k = units.length - 1
    } else {
      k = firstFrom(units.length, -1, -1, (j) => { const r = boxOf(units[j]); return r !== null && r.top < y })
      if (k < 0) k = 0
    }
    while (k < units.length - 1 && boxOf(units[k]) === null) k++
    while (k > 0 && boxOf(units[k]) === null) k--
    return rowOf(b, k)
  }

  const same = (a, b) => a.b === b.b && a.lo === b.lo

  function rowPast(row, way, x) {
    let y = way > 0 ? row.bottom + 0.5 : row.top - 0.5
    for (let probes = 0; probes < mostProbes; probes++) {
      const next = rowAt(y, x, way)
      if (next === null) return null
      if (!same(next, row)) return next
      y = way > 0 ? Math.max(y, next.bottom) + 0.5 : Math.min(y, next.top) - 0.5
    }
    throw new Unreadable('no row past a row')
  }

  // The place in ROW nearest X. A unit offers the edge its text starts
  // at and the one it ends at.
  function nearest(row, x) {
    const b = row.b
    if (row.hi <= row.lo) return { pos: b.emptyAt, lead: true, x: row.x, top: row.top, span: null }
    const units = unitsOf(b)
    const offers = []
    const offer = (j, lead) => {
      const e = edge(b, j, lead)
      if (e !== null) offers.push({ pos: lead ? units[j].start : units[j].end, lead, x: e.x, top: e.top, bottom: e.bottom })
    }
    if (b.mixed) {
      for (let j = row.lo; j < row.hi; j++) {
        offer(j, true)
        offer(j, false)
      }
    } else {
      const back = (i) => { while (i >= row.lo && boxOf(units[i]) === null) i--; return i }
      const on = (i) => { while (i < row.hi && boxOf(units[i]) === null) i++; return i }
      const j = firstFrom(row.lo - 1, 1, row.hi, (i) => { const r = boxOf(units[i]); return r !== null && r.left >= x })
      const p = back(j - 1)
      const q = on(j)
      const e = back(row.hi - 1)
      if (p >= row.lo) {
        offer(p, true)
        offer(p, false)
      }
      if (q < row.hi) offer(q, true)
      if (e >= row.lo) offer(e, false)
      // A text that draws nothing is as wide as nothing, so what lies
      // past it lies at its point too.
      const nothing = (i) => units[i].start === units[i].end
      for (let i = q; i < row.hi && nothing(i); ) {
        i = on(i + 1)
        if (i < row.hi) offer(i, true)
      }
      for (let i = p; i >= row.lo && nothing(i); ) {
        i = back(i - 1)
        if (i >= row.lo) offer(i, false)
      }
    }
    let best = null
    for (const o of offers) if (best === null || Math.abs(o.x - x) < Math.abs(best.x - x)) best = o
    if (best === null) return null
    // Where one thing ends and the next starts at one point, with only
    // what draws nothing between them, every position from the one to
    // the other is that point, and only the server knows which of them
    // a cursor stands at. An offer is at the point where it is at the
    // same place across on the same row: a unit laid over two rows
    // ends on the row below.
    let [least, greatest] = [best.pos, best.pos]
    for (const o of offers) {
      if (Math.abs(o.x - best.x) > near || o.top >= best.bottom - near || best.top >= o.bottom - near) continue
      least = Math.min(least, o.pos)
      greatest = Math.max(greatest, o.pos)
    }
    return { ...best, span: least < greatest ? [least, greatest] : null }
  }

  // A place that ends a unit is on the upstream side only where the
  // position is laid again elsewhere.
  function sideOf(place) {
    if (place.lead) return 1
    const again = caret(place.pos, 1)
    return again !== null && again.lead && (Math.abs(again.top - place.top) > near || Math.abs(again.x - place.x) > near) ? -1 : 1
  }

  return {
    // The caret's box, or null where the position is not laid out.
    caret(pos, side) {
      const c = caret(pos, side)
      return c === null ? null : { x: c.x - left, top: c.top, bottom: c.bottom, el: c.i < 0 ? c.b.el : unitsOf(c.b)[c.i].el ?? unitsOf(c.b)[c.i].node.parentElement }
    },
    // ROWS rows from the cursor, toward GOAL where one is kept: where
    // the walk ends, the least and the greatest position laid at that
    // point where they differ, and how many rows it went, fewer where
    // what is read ends first. Null where the cursor is not laid out.
    move(pos, side, goal, rows) {
      const c = caret(pos, side)
      if (c === null) return null
      const x = goal === null ? c.x : goal + left
      let row = rowOf(c.b, c.i)
      if (row === null) return null
      const way = Math.sign(rows)
      let found = 0
      while (found < Math.abs(rows)) {
        const next = rowPast(row, way, x)
        if (next === null) break
        row = next
        found++
      }
      const place = nearest(row, x)
      if (place === null) return null
      return { pos: place.pos, side: sideOf(place), x: x - left, found, span: place.span }
    },
  }
}
