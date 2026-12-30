// Positions are read from the marks the server drew, as a spot is: text
// counts from its nearest mark with a position, one position a code
// point, or one for every so many where the mark says a token is drawn
// as several characters. An element marked as a token that ends past
// where it starts, and holds no other mark, a grid's aside, stands
// whole for its positions. A token with no end, or one that ends where
// it starts, is drawn text that holds no position. A marked text that
// draws nothing still holds its position: a cursor stands in an empty
// field.
//
// A node's mark may say that no cursor stands in what the node holds,
// or in none of its own text. Such text is laid out and offers no
// place; the node's own two edges, in text that does offer places,
// still do.
import { codePoints } from 'views-marks'

const graphemes = new Intl.Segmenter(undefined, { granularity: 'grapheme' })
const rightToLeft = /[\p{Script=Hebrew}\p{Script=Arabic}\p{Script=Syriac}\p{Script=Thaana}\p{Script=Nko}]/u
const letter = /\p{L}/u
const word = /^([tn])(\d+)(?:x(\d+))?$/
const bars = /^stops-(none|children)$/
// What a walk has above it: nothing that bars a cursor, a node whose
// own text does, or one that bars all it holds.
const [open, own, all] = [0, 1, 2]
const inLine = /^(inline|contents|ruby)/
// A node's own element: a kind may draw it, so no class tells it from a
// fold or a datum.
const aNode = '[data-tuna-at^="n"][data-to]:not(.fold, .datum)'
// A grid with no position of its own may lie over a node's words, which
// still stand for the node.
const notAGrid = '[data-tuna-at]:not([data-tuna-at^="k"][data-tuna-at*=" grid "])'

// A walk that finds no new row after this many probes is in a layout
// this reader cannot follow.
const mostProbes = 64
// A walk that passes this many rows offering no place is given up: a
// view shows far fewer rows of text that no cursor may stand in.
const mostPassed = 1024
// Positions with only the openings and closings of nodes between them
// are one place; no text nests its nodes this deep.
const mostJoined = 64
// Further than any browser lays a box out.
const beyond = 1e9
// Boxes are laid in 64ths of a pixel, so edges nearer than this are one.
const near = 1

class Unreadable extends Error {}

// The part that holds the most of the walk answers, since each may hold
// only some of the rows. Where a part's last row is followed by another
// part's first, that one is its BELOW, and it the other's ABOVE: a walk
// that comes to its end goes on in the other.
export function landing(parts, [pos, side, goal], rows, foreign, shift) {
  const readerOf = (part) => (part.reader ??= read([part.el], part.el.getBoundingClientRect().left, foreign, shift))
  let best = null
  try {
    for (const part of parts) {
      let here = readerOf(part).move(pos, side, goal, rows)
      if (here === null) continue
      let end = part
      while (here.found < Math.abs(rows)) {
        const next = rows > 0 ? end.below : end.above
        if (next === undefined) break
        const there = readerOf(next).enter(here.x, rows > 0 ? rows - here.found : rows + here.found)
        if (there.found > 0) here = { ...there, found: here.found + there.found }
        end = next
      }
      if (best !== null && here.found <= best.found) continue
      const more = rows > 0 ? end.after : end.before
      best = { ...here, state: here.found === Math.abs(rows) ? 'ok' : more ? 'short' : 'end' }
      if (best.state === 'ok') break
    }
  } catch (e) {
    if (e instanceof Unreadable) return { state: 'unsupported' }
    throw e
  }
  return best ?? { state: 'absent' }
}

export function placeOf(el) {
  const marks = el.getAttribute('data-tuna-at')
  if (marks === null) return null
  let place = null
  let barred = null
  for (const w of marks.split(' ')) {
    const m = word.exec(w)
    if (m !== null) place ??= { token: m[1] === 'n', at: +m[2], per: m[3] === undefined ? 1 : +m[3] }
    else barred ??= bars.exec(w)?.[1] ?? null
  }
  return place === null ? null : { ...place, bars: barred }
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

// A position is a code point, and an offset into a text node counts
// UTF-16 units.
export function unitsBefore(text, k) {
  let i = 0
  for (const c of text) {
    if (k-- <= 0) break
    i += c.length
  }
  return i
}

// What ROOTS hold, read as it is laid out now, but for what lies in an
// element FOREIGN says is another's. X is counted from LEFT. SHIFT, if
// given, says where an element's mark names a position to start, from
// the position the mark names and the element, as where the page shows
// text Tuna has not drawn. Nothing read is kept past the task that
// reads it: a layout changes with no word to this code.
export function read(roots, left, foreign, shift) {
  const placed = (el) => {
    const place = placeOf(el)
    return place === null || shift === undefined ? place : { ...place, at: shift(place.at, el) }
  }
  const blocks = []
  const byElement = new Map()
  const blockElements = new Map()
  const range = document.createRange()
  // How many stand-ins for content the page does not hold the walk has
  // passed: two things read with the same count have nothing left out
  // between them.
  let gaps = 0
  let close = null

  // A line laid out as a flex box makes each thing in it a block, and is
  // one line all the same.
  function inFlexLine(el) {
    const line = el.parentElement?.closest('.line') ?? null
    return line !== null && /flex/.test(getComputedStyle(line).display)
  }

  function blockElement(el) {
    let found = blockElements.get(el)
    if (found === undefined) {
      found = (inLine.test(getComputedStyle(el).display) && el.parentElement !== null) || inFlexLine(el) ? blockElement(el.parentElement) : el
      blockElements.set(el, found)
    }
    return found
  }

  function blockOf(el) {
    const at = blockElement(el)
    let b = byElement.get(at)
    if (b === undefined) {
      b = { el: at, runs: [], units: null, emptyAt: null, emptyOffers: false, joins: new Map(), alone: false, index: blocks.length, gaps, close }
      byElement.set(at, b)
      blocks.push(b)
    }
    return b
  }

  // A token that stands in no text is a row of its own. Its element
  // may lay out no box itself, so the block is sized by what the token
  // shows, never by an ancestor that holds other rows too.
  function aloneBlock(el) {
    const b = { el, runs: [], units: null, emptyAt: null, emptyOffers: false, joins: new Map(), alone: true, index: blocks.length, gaps, close }
    blocks.push(b)
    return b
  }

  // A marked text that draws nothing. One that is a block is a row of
  // its own; one laid in a line of other things is a place in that
  // line, as wide as nothing.
  function empty(el, at, bar) {
    const b = blockOf(el)
    if (b.el !== el) {
      b.runs.push({ el, start: at, end: at, gaps, offers: bar === open ? 2 : 0 })
    } else if (b.emptyAt === null) {
      b.emptyAt = at
      b.emptyOffers = bar === open
    }
  }

  // A unit offers both its edges as places, its start alone, or
  // nothing. BAR is what the nodes above bar; a node's own mark bars
  // what it holds and never its own edges.
  function walk(node, owner, bar) {
    for (const child of node.childNodes) {
      if (child.nodeType === Node.TEXT_NODE) {
        if (owner === null || child.data.length === 0) continue
        blockOf(child.parentElement).runs.push({ node: child, at: owner.at, per: owner.per, from: owner.count, gaps, offers: bar === open ? 2 : 0 })
        owner.count += codePoints(child.data)
        owner.held = true
      } else if (child.nodeType === Node.ELEMENT_NODE && !foreign(child)) {
        if (child.hasAttribute('data-tuna-count')) {
          if (+child.getAttribute('data-tuna-count') > 0) gaps++
          continue
        }
        const place = placed(child)
        if (place === null) {
          walk(child, owner, bar)
        } else if (!place.token) {
          const text = { at: place.at, per: place.per, count: 0, held: false }
          walk(child, text, bar)
          if (!text.held) empty(child, place.at, bar)
          if (owner !== null) owner.held = true
        } else {
          const to = !child.hasAttribute('data-to') ? place.at
            : shift === undefined ? +child.getAttribute('data-to') : shift(+child.getAttribute('data-to'), child)
          if (child.querySelector(notAGrid) !== null) {
            const inside = bar === all || place.bars === 'none' ? all : place.bars === 'children' ? own : open
            // A node in a line's text opens at its position and closes
            // one before its end: the position before each of the two
            // and the one after are one place. Its edges are places
            // where the text around it offers any and its own does not,
            // and then its inside counts as shallower than what is around.
            const line = owner !== null && to > place.at + 1 ? blockOf(child.parentElement) : null
            const edges = line !== null && bar === open && inside !== open
            const deeper = inside === open ? 1 : -1
            if (line !== null) line.joins.set(place.at, deeper)
            if (edges) line.runs.push({ el: child, start: place.at, end: place.at, gaps, offers: 2, edge: 'start' })
            const outer = close
            if (owner === null) close = to - 1
            walk(child, null, inside)
            close = outer
            if (line !== null) line.joins.set(to - 1, -deeper)
            if (edges) line.runs.push({ el: child, start: to, end: to, gaps, offers: 2, edge: 'end' })
            // A token that ends where it starts holds no position, so a
            // line that holds nothing else, as an empty line under a
            // datum drawn before it, still has its empty place.
            if (owner !== null && to > place.at) owner.held = true
          } else if (to > place.at) {
            // The position after a token in text is a position of that
            // text; after one that stands in no text it is whatever
            // comes next, on a row of its own. A token whose own mark
            // bars what it holds is a node drawn without its text, and
            // a cursor stands before a node only in text that offers
            // places.
            const start = place.bars === null ? 1 : 0
            if (owner !== null) {
              const line = blockOf(child.parentElement)
              line.runs.push({ el: child, start: place.at, end: to, gaps, offers: bar === all ? 0 : bar === own ? start : 2 })
              // A node with nothing in it only opens and closes, so where
              // it starts, holds nothing and ends are one place.
              if (child.matches(aNode) && to === place.at + 2) line.joins.set(place.at, 1).set(place.at + 1, -1)
              owner.held = true
            } else {
              aloneBlock(child).runs.push({ el: child, start: place.at, end: to, gaps, offers: bar === all ? 0 : start })
            }
          }
        }
      }
    }
  }
  for (const root of roots) {
    const place = placed(root)
    if (place !== null && !place.token) {
      const text = { at: place.at, per: place.per, count: 0, held: false }
      walk(root, text, open)
      if (!text.held) empty(root, place.at, open)
    } else {
      walk(root, null, open)
    }
  }
  const allGaps = gaps

  function unitsOf(b) {
    if (b.units !== null) return b.units
    const units = []
    let mixed = false
    for (const run of b.runs) {
      if (run.el !== undefined) {
        units.push({ el: run.el, start: run.start, end: run.end, way: 1, gaps: run.gaps, offers: run.offers, edge: run.edge })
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
            units.push({ node: run.node, a, b: i, start: run.at + n / run.per - 1, end: run.at + n / run.per, way: 1, gaps: run.gaps, offers: run.offers })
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
        units.push({ node: run.node, a: index, b: index + segment.length, start: run.at + n, end: run.at + n + size, way, gaps: run.gaps, offers: run.offers })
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

  // An element that lays out no box of its own is as large as what it
  // holds.
  function rectsOf(el) {
    const rects = [...el.getClientRects()]
    if (rects.length > 0) return rects
    range.selectNodeContents(el)
    return [...range.getClientRects()]
  }

  // A unit's box, and where one laid over several rows ends: a unit
  // with no box, such as a space a line break took, has none. A node's
  // edge is as wide as nothing, where the first box of what the node
  // holds starts or the last ends; a browser does not list the boxes
  // in the order they are laid.
  function boxOf(u) {
    if (u.box !== undefined) return u.box
    let rects
    if (u.el !== undefined) {
      rects = rectsOf(u.el)
    } else {
      range.setStart(u.node, u.a)
      range.setEnd(u.node, u.b)
      rects = [...range.getClientRects()]
    }
    rects = rects.filter((r) => r.height > 0)
    if (rects.length === 0) {
      u.box = u.last = null
    } else if (u.edge === undefined) {
      u.box = plain(rects[0])
      u.last = plain(rects[rects.length - 1])
    } else {
      let r = rects[0]
      for (const o of rects) {
        if (u.edge === 'start' ? o.bottom <= r.top + near || (o.top < r.bottom - near && o.left < r.left)
          : o.top >= r.bottom - near || (o.bottom > r.top + near && o.right > r.right)) r = o
      }
      const x = u.edge === 'start' ? r.left : r.right
      u.box = u.last = { left: x, right: x, top: r.top, bottom: r.bottom }
    }
    return u.box
  }

  // A block's own box, for telling which block a point lies in. A
  // token that shows nothing has none; it lies where the block before
  // it ends, so that the blocks stay in order down the page.
  const outer = new Map()
  function outerOf(b) {
    let r = outer.get(b)
    if (r !== undefined) return r
    if (!b.alone) {
      r = plain(b.el.getBoundingClientRect())
    } else {
      const rects = rectsOf(b.el)
      if (rects.length > 0) {
        r = plain(rects[0])
        for (const o of rects) r = { left: Math.min(r.left, o.left), right: Math.max(r.right, o.right), top: Math.min(r.top, o.top), bottom: Math.max(r.bottom, o.bottom) }
      } else {
        let k = b.index - 1
        while (k >= 0 && !outer.has(blocks[k]) && blocks[k].alone && rectsOf(blocks[k].el).length === 0) k--
        const y = k < 0 ? 0 : outerOf(blocks[k]).bottom
        r = { left: 0, right: 0, top: y, bottom: y }
        // The tokens passed on the way lie there too: kept, a run of
        // them is read once however it is come upon.
        for (let j = k + 1; j < b.index; j++) outer.set(blocks[j], r)
      }
    }
    outer.set(b, r)
    return r
  }

  // A line with no text ends in the break that gives it a row, and a
  // datum drawn before it, such as a row of buttons, may lie above
  // that row: its caret, DRAWN, is on the line's last row. A walk keeps
  // the whole line, or a step up from it would land inside it again.
  function emptyRow(b, drawn) {
    const r = outerOf(b)
    if (r.bottom - r.top <= 0) return null
    const c = getComputedStyle(b.el)
    const x = c.direction === 'rtl' ? r.right - (parseFloat(c.paddingRight) || 0) - (parseFloat(c.borderRightWidth) || 0)
      : r.left + (parseFloat(c.paddingLeft) || 0) + (parseFloat(c.borderLeftWidth) || 0)
    const br = b.el.lastElementChild?.localName === 'br' ? b.el.lastElementChild.getBoundingClientRect() : null
    const row = br === null ? 0 : parseFloat(c.lineHeight) || br.height
    const top = drawn && row > 0 && r.bottom - r.top > row * 1.5 ? r.bottom - row : r.top
    return { b, lo: 0, hi: 0, top, bottom: r.bottom, x }
  }

  // The edge of unit I of B where its text starts, LEAD, or ends.
  function edge(b, i, lead) {
    const u = unitsOf(b)[i]
    if (boxOf(u) === null) return null
    const r = lead ? u.box : u.last
    return { b, i, lead, x: lead === u.way > 0 ? r.left : r.right, top: r.top, bottom: r.bottom }
  }

  const rowStart = (b) => {
    const row = emptyRow(b, true)
    return row === null ? null : { b, i: -1, lead: true, x: row.x, top: row.top, bottom: row.bottom }
  }

  function edgesAt(b, pos) {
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

  // The least and the greatest of the positions that are one place
  // with POS in B.
  function joined(b, pos) {
    let [lo, hi] = [pos, pos]
    for (let n = 0; n < mostJoined && b.joins.has(lo - 1); n++) lo--
    for (let n = 0; n < mostJoined && b.joins.has(hi); n++) hi++
    return [lo, hi]
  }

  // How far the boxes around B inside the view, such as a block of code or a
  // table, are scrolled across. A walk counts across from where such a
  // box starts, as it does from the text's own start in a view scrolled
  // across: the box may be scrolled between one walk and the next.
  const offsets = new Map()
  function slid(b) {
    const from = (el) => {
      if (el === null || foreign(el)) return 0
      let x = offsets.get(el)
      if (x === undefined) offsets.set(el, x = el.scrollLeft + from(el.parentElement))
      return x
    }
    return from(b.el)
  }

  const apart = (a, b) => a.top >= b.bottom - near || b.top >= a.bottom - near
  const level = (a, b) => Math.abs(a.top - b.top) < near && Math.abs(a.bottom - b.bottom) < near
  const middle = (r) => (r.top + r.bottom) / 2

  // A float stands at the edge of the box, beside however many rows, so
  // it says nothing of where a row starts.
  function floats(u) {
    if (u.el === undefined) return false
    if (u.floats === undefined) {
      let el = u.el
      while (el !== null && getComputedStyle(el).display === 'contents') el = el.firstElementChild
      u.floats = el !== null && getComputedStyle(el).float !== 'none'
    }
    return u.floats
  }

  // Whether the unit laid at F, the next in the text after the one laid at
  // L, starts a row: it starts back, before L's middle, and lower. Where a
  // row's start is set in, F may lie past L and under it; so does the text
  // after a small picture at the top of its row, but that row's own height
  // holds the picture.
  function startsRow(l, f, u) {
    if (middle(f) <= middle(l)) return false
    if (f.left < (l.left + l.right) / 2) return true
    if (f.top < l.bottom - near) return false
    const high = parseFloat(getComputedStyle(u.el ?? u.node.parentElement).lineHeight) || f.bottom - f.top
    return middle(l) < middle(f) - high / 2
  }

  // Whether unit J of B is laid on a later row than unit I, which comes
  // before it: G is the box of I that J's follows. Boxes that overlap may
  // be on one row, as a picture, a badge or a raised letter and the text
  // beside them are, or on two, set closer than their letters are tall,
  // and how far they overlap does not tell which: a small raised letter
  // may lie deep in the row above. The order of the text does. In text
  // that runs both ways units start back within a row, so there it is told
  // by their middles, each past the other's edge.
  function later(b, i, j, g = boxOf(unitsOf(b)[i])) {
    const units = unitsOf(b)
    let r = boxOf(units[j])
    const below = r.top >= g.bottom - near
    if (b.mixed) return below || (middle(r) >= g.bottom && middle(g) <= r.top)
    if (below && units[i].node !== undefined && units[i].node === units[j].node) return true
    const laid = (n) => boxOf(units[n]) !== null && !floats(units[n])
    while (j > i && !laid(j)) j--
    if (j === i) return false
    r = boxOf(units[j])
    while (!level(r, g)) {
      // Units level with R before it are on its row.
      const k = firstFrom(j, -1, i, (n) => laid(n) && !level(boxOf(units[n]), r))
      let first = k + 1
      while (!laid(first)) first++
      if (k === i) return !floats(units[i]) && startsRow(g, boxOf(units[first]), units[first])
      if (startsRow(boxOf(units[k]), boxOf(units[first]), units[first])) return true
      r = boxOf(units[k])
      j = k
    }
    return false
  }

  // Where POS is laid in B: at the edges of the units that start and
  // end at it. A place of several positions is laid where what comes
  // before it ends and where what comes after it starts. A position in
  // it that no unit starts or ends at is laid at both; one laid at one
  // of them is laid at the other only where a row breaks between the
  // two, as a position at a soft wrap is laid on both rows. On one row
  // the two may lie apart, and a cursor at the end of one node's text
  // is not drawn at the start of the next node's.
  function edgesIn(b, pos) {
    const at = edgesAt(b, pos)
    if (at.lead !== null && at.trail !== null) return at
    const [lo, hi] = joined(b, pos)
    if (lo === hi) return at
    const up = edgesAt(b, lo).trail
    const down = edgesAt(b, hi).lead
    if (at.lead === null && at.trail === null) return { lead: down, trail: up }
    if (up === null || down === null || !(apart(up, down) || later(b, up.i, down.i, b.units[up.i].last))) return at
    return { lead: at.lead ?? down, trail: at.trail ?? up }
  }

  const firstOf = (b) => (unitsOf(b).length > 0 ? b.units[0].start : b.emptyAt)
  const lastOf = (b) => (unitsOf(b).length > 0 ? b.units[b.units.length - 1].end : b.emptyAt)

  function blockWith(pos) {
    let lo = 0
    let hi = blocks.length
    while (lo < hi) {
      const mid = (lo + hi) >> 1
      const first = firstOf(blocks[mid])
      if (first !== null && joined(blocks[mid], first)[0] <= pos) lo = mid + 1
      else hi = mid
    }
    const b = blocks[lo - 1]
    return b !== undefined && lastOf(b) !== null && pos <= joined(b, lastOf(b))[1] ? b : null
  }

  // A face may part a grapheme cluster between two nodes, and neither
  // part alone tells where the cluster ends. A fold is a token like a
  // node drawn with no text, and stands for more than it shows.
  function plainLine(b) {
    if (b === null || !b.el.matches('.line[data-tuna-at]')) return false
    if (b.plain !== undefined) return b.plain
    b.plain = false
    if (b.runs.length === 0) return (b.plain = b.emptyOffers)
    const counted = (r) => (r.node !== undefined ? r.per === 1 : r.el.matches(aNode) && r.end - r.start <= 2)
    if (!b.runs.every((r) => r.offers === 2 && counted(r))) return false
    const units = unitsOf(b)
    if (b.runs.length > 1) {
      let i = 0
      for (const { segment } of graphemes.segment(b.runs.map((r) => r.node?.data ?? '\ufffc').join(''))) {
        const u = units[i++]
        if (u === undefined || segment.length !== (u.node === undefined ? 1 : u.b - u.a)) return false
      }
      if (i !== units.length) return false
    }
    return (b.plain = true)
  }

  // How many stand-ins a long line holds on its WAY side for its pieces
  // there. Where lines wrap it holds none: the view's stand-in beside it
  // is for its pieces and the lines past them alike, and at the first and
  // last line lies outside what is read here.
  function standIns(b, way) {
    const cuts = b.el.matches('.line') ? b.el.querySelectorAll('[data-tuna-count]') : []
    return Number(cuts[way > 0 ? cuts.length - 1 : 0]?.getAttribute('data-tuna-count')) > 0 ? 1 : 0
  }

  function leftOut(b, way) {
    if (b.el.querySelector('[data-tuna-piece]') === null) return false
    return b.el.querySelector('[data-tuna-count]') === null ? blocks[b.index + way]?.gaps !== b.gaps : standIns(b, way) > 0
  }

  // A line whose node closes with no newline goes on into what follows
  // the node, as one that ends at a card does.
  const ended = (b) => !b.alone && (b.close === null || joined(b, lastOf(b))[1] < b.close)

  // What a fold hides is no gap: Tuna steps over it.
  function besideLine(b, way) {
    const next = blocks[b.index + way]
    if (next === undefined) return null
    const [a, z] = way > 0 ? [b, next] : [next, b]
    return a.gaps + standIns(a, 1) + standIns(z, -1) === z.gaps && ended(a) && lastOf(a) < firstOf(z) ? next : null
  }

  const starts = (b) => besideLine(b, -1) !== null || (b.index === 0 && b.gaps === 0)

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
    if (boxOf(units[i]) === null) return null
    if (floats(units[i])) {
      const laid = (u) => boxOf(u) !== null && !floats(u)
      const after = units.findIndex((u, n) => n > i && laid(u))
      const before = units.findLastIndex((u, n) => n < i && laid(u))
      i = after >= 0 ? after : before >= 0 ? before : i
    }
    const g = boxOf(units[i])
    const hi = firstFrom(i, 1, units.length, (j) => boxOf(units[j]) !== null && later(b, i, j))
    const lo = firstFrom(i, -1, -1, (j) => boxOf(units[j]) !== null && later(b, j, i)) + 1
    return { b, lo, hi, top: g.top, bottom: g.bottom }
  }

  // The block the row past ROW lies in: of the blocks at Y or past it
  // the way the walk goes, the nearest down the page, and of those
  // that lie side by side with it, the nearest across. Distance across
  // counts only among them, or a wide block further on would draw a
  // walk whose goal lies beside a narrow one. A block that starts
  // before the middle of ROW the way the walk goes lies beside ROW,
  // as a taller cell beside a cell does, and holds no row past it
  // unless it is ROW's own or holds ROW's own, as a line holds a box
  // drawn inside it. Blocks come in the order of their
  // positions, and their bottoms nearly so, so the ones near Y are
  // found by halving.
  function blockAt(y, x, way, row) {
    let lo = 0
    let hi = blocks.length
    while (lo < hi) {
      const mid = (lo + hi) >> 1
      if (outerOf(blocks[mid]).bottom > y) hi = mid
      else lo = mid + 1
    }
    const middle = (row.top + row.bottom) / 2
    const past = []
    let nearest = null
    for (let k = Math.max(0, lo - 16); k < Math.min(blocks.length, lo + 17); k++) {
      const r = outerOf(blocks[k])
      if (r.bottom - r.top <= 0) continue
      if (unitsOf(blocks[k]).length === 0 && blocks[k].emptyAt === null) continue
      if ((way > 0 ? r.top < middle : r.bottom > middle) && !blocks[k].el.contains(row.b.el)) continue
      let far
      if (r.top <= y && y < r.bottom) far = 0
      else if (way > 0 && r.top > y) far = r.top - y
      else if (way < 0 && r.bottom <= y) far = y - r.bottom
      else continue
      const found = { b: blocks[k], r, far }
      past.push(found)
      if (nearest === null || far < nearest.far) nearest = found
    }
    let best = nearest
    for (const found of past) {
      if (!apart(found.r, nearest.r) && away(found.r, x - slid(found.b)) < away(best.r, x - slid(best.b))) best = found
    }
    return best === null ? null : best.b
  }

  function rowAt(y, x, way, row) {
    const b = blockAt(y, x, way, row)
    if (b === null) return null
    const units = unitsOf(b)
    if (units.length === 0) return emptyRow(b)
    let k
    if (way > 0) {
      k = firstFrom(-1, 1, units.length, (j) => { const r = boxOf(units[j]); return r !== null && !floats(units[j]) && r.bottom > y })
      if (k >= units.length) k = units.length - 1
    } else {
      k = firstFrom(units.length, -1, -1, (j) => { const r = boxOf(units[j]); return r !== null && !floats(units[j]) && r.top < y })
      if (k < 0) k = 0
    }
    while (k < units.length - 1 && boxOf(units[k]) === null) k++
    while (k > 0 && boxOf(units[k]) === null) k--
    return rowOf(b, k)
  }

  // The row next to ROW the way the walk goes: the one of its own block,
  // whose rows come in the order of its text, unless NEXT, of another
  // block, is nearer. A float or a tall letter may reach past rows, and
  // what is found past it is past them too.
  function nearer(row, next, way) {
    const units = unitsOf(row.b)
    let i = way > 0 ? row.hi : row.lo - 1
    while (i >= 0 && i < units.length && boxOf(units[i]) === null) i += way
    if (i < 0 || i >= units.length) return next
    const beside = rowOf(row.b, i)
    return next !== null && next.b !== row.b && (middle(beside) - middle(next)) * way >= 0 ? next : beside
  }

  function rowPast(row, way, x) {
    let y = way > 0 ? row.bottom + 0.5 : row.top - 0.5
    for (let probes = 0; probes < mostProbes; probes++) {
      const next = rowAt(y, x, way, row)
      if (next === null || next.b !== row.b || (next.lo - row.lo) * way > 0) return nearer(row, next, way)
      y = way > 0 ? Math.max(y, next.bottom) + 0.5 : Math.min(y, next.top) - 0.5
    }
    throw new Unreadable('no row past a row')
  }

  // The place in ROW nearest X. A unit offers the edge its text starts
  // at and the one it ends at.
  function nearest(row, over) {
    const b = row.b
    const x = over - slid(b)
    if (row.hi <= row.lo) return b.emptyOffers ? { pos: b.emptyAt, lead: true, x: row.x, top: row.top, bottom: row.bottom } : null
    const units = unitsOf(b)
    const offers = []
    const offer = (j, lead) => {
      if (units[j].offers < (lead ? 1 : 2)) return
      const e = edge(b, j, lead)
      if (e !== null) offers.push({ pos: lead ? units[j].start : units[j].end, lead, j, x: e.x, top: e.top, bottom: e.bottom })
    }
    if (b.mixed) {
      for (let j = row.lo; j < row.hi; j++) {
        offer(j, true)
        offer(j, false)
      }
    } else {
      const none = (i) => units[i].offers === 0 || boxOf(units[i]) === null || floats(units[i])
      const back = (i) => { while (i >= row.lo && none(i)) i--; return i }
      const on = (i) => { while (i < row.hi && none(i)) i++; return i }
      const j = firstFrom(row.lo - 1, 1, row.hi, (i) => { const r = boxOf(units[i]); return r !== null && !floats(units[i]) && r.left >= x })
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
      // Nor does a float lie across where the text puts it.
      for (let i = row.lo; i < row.hi; i++) {
        if (!floats(units[i])) continue
        offer(i, true)
        offer(i, false)
      }
    }
    let best = null
    for (const o of offers) if (best === null || Math.abs(o.x - x) < Math.abs(best.x - x)) best = o
    if (best === null) return null
    return best
  }

  // The rule of buffers:stop, of the positions that are one place the
  // last of the deepest, since Tuna puts a cursor there.
  function stop(pos) {
    const b = blockWith(pos)
    if (b === null) return null
    const [lo, hi] = joined(b, pos)
    const offers = (u) => lo <= (u.offers === 2 ? u.end : u.start) && u.start <= hi && u.offers > 0 && boxOf(u) !== null
    if (!(b.runs.length === 0 ? b.emptyOffers : unitsOf(b).some(offers))) return null
    let [found, depth, most] = [lo, 0, 0]
    for (let p = lo; p < hi; p++) {
      depth += b.joins.get(p)
      if (depth >= most) [found, most] = [p + 1, depth]
    }
    return found
  }

  function heldBy(run) {
    if (run.node === undefined) return [run.start, run.end]
    const count = codePoints(run.node.data)
    return run.per === 1 ? [run.at + run.from, run.at + run.from + count]
      : [run.at + Math.floor(run.from / run.per), run.at + Math.ceil((run.from + count) / run.per)]
  }

  // The place a walk of ROWS rows on from ROW toward X ends at, or null
  // where it meets none, and how many rows it went.
  function walkFrom(row, x, rows) {
    const way = Math.sign(rows)
    let place = null
    let found = 0
    let passed = 0
    while (found < Math.abs(rows)) {
      const next = rowPast(row, way, x)
      if (next === null) break
      row = next
      const there = nearest(row, x)
      if (there !== null) {
        place = there
        found++
      } else if (++passed > mostPassed) {
        throw new Unreadable('no place in the rows past a row')
      }
    }
    return { place, found }
  }

  function landed({ place, found }, x) {
    const at = stop(place.pos) ?? place.pos
    return { pos: at, side: sideAt(at, place), x: x - left, found }
  }

  function sideAt(pos, edge) {
    const down = caret(pos, 1)
    return down !== null && (apart(down, edge) || Math.abs(down.x - edge.x) > near) ? -1 : 1
  }

  return {
    // Null at a node's edge: some nodes stop a word there, which no mark
    // tells. MORE says the text goes on past what is read.
    word(pos, way, words, more) {
      const inWord = (c) => /[\p{Alphabetic}\p{N}]/u.test(c) || words.includes(c)
      let b = blockWith(pos)
      let found = false
      for (;;) {
        if (!plainLine(b) || leftOut(b, -1) || leftOut(b, 1) || b.joins.size > 0 || b.runs.some((r) => r.node === undefined)) return null
        const text = [...b.runs.map((r) => r.node.data).join('')]
        const first = firstOf(b)
        for (let i = pos - first; way > 0 ? i < text.length : i > 0; i += way) {
          if (inWord(text[way > 0 ? i : i - 1])) found = true
          else if (found) return first + i
        }
        const next = besideLine(b, way)
        if (found || next === null) {
          const edge = more ? false : way > 0 ? b.index === blocks.length - 1 && b.gaps === allGaps : starts(b)
          return found || edge ? (way > 0 ? lastOf(b) : first) : null
        }
        if (next.close !== b.close) return null
        b = next
        pos = way > 0 ? firstOf(b) : lastOf(b)
      }
    },
    line(pos) {
      const b = blockWith(pos)
      if (!plainLine(b)) return null
      return [starts(b) && !leftOut(b, -1) ? firstOf(b) : null, ended(b) && !leftOut(b, 1) ? lastOf(b) : null]
    },
    // Past the last line is the end of the text, and past the first its
    // start, unless the page holds no MORE of it there.
    beside(pos, way, more) {
      const b = blockWith(pos)
      if (!plainLine(b) || !starts(b) || leftOut(b, -1)) return null
      const last = !more && blocks[b.index + way] === undefined && b.gaps === (way > 0 ? allGaps : 0)
      const other = besideLine(b, way)
      if (!last && (!plainLine(other) || !starts(other) || leftOut(other, -1))) return null
      const chars = (u) => (u.node !== undefined ? [...u.node.data.slice(u.a, u.b)].map((c, i) => [u.start + i, c])
        : u.end === u.start + 1 ? [[u.start, '\ufffc']] : [])
      const line = (block) => ({ chars: unitsOf(block).flatMap(chars), end: leftOut(block, 1) ? null : lastOf(block) })
      return { here: line(b), there: last ? { chars: [], end: way > 0 ? lastOf(b) : firstOf(b) } : line(other) }
    },
    adjacent(pos, way) {
      const b = blockWith(pos)
      if (!plainLine(b)) return null
      const [lo, hi] = joined(b, pos)
      const u = unitsOf(b).find((u) => u.start < u.end && (way > 0 ? u.start === hi : u.end === lo))
      if (u !== undefined) return way > 0 ? u.end : u.start
      if ((way > 0 ? hi < lastOf(b) : lo > firstOf(b)) || leftOut(b, way)) return null
      const other = besideLine(b, way)
      return plainLine(other) && !leftOut(other, -way) ? (way > 0 ? firstOf(other) : lastOf(other)) : null
    },
    stop,
    breaks(from, to) {
      const found = []
      for (const b of blocks) {
        const end = lastOf(b)
        if (end === null || end < from || end >= to || !b.el.matches('.line[data-tuna-at]')) continue
        if (ended(b)) found.push(end)
      }
      return found
    },
    start(el) {
      const b = byElement.get(blockElement(el))
      const u = b === undefined ? undefined : unitsOf(b).find((u) => el.contains(u.node ?? u.el))
      if (u !== undefined) return u.start
      for (const m of [el, ...el.querySelectorAll('[data-tuna-at]')]) {
        const place = placed(m)
        if (place !== null && !place.token) return place.at
      }
      return null
    },
    // The text from FROM up to TO, for each block that holds any of
    // it: the text node and offset where it starts there and where it
    // ends. What a block holds between the two goes with them, as a
    // datum drawn in the text does. A token drawn as several characters
    // is taken whole.
    stretches(from, to) {
      const found = []
      for (const b of blocks) {
        let first = null
        let last = null
        for (const run of b.runs) {
          if (run.node === undefined) continue
          const text = run.node.data
          const [start, end] = heldBy(run)
          if (end <= from || start >= to) continue
          const within = run.per === 1
          first ??= [run.node, within && from > start ? unitsBefore(text, from - start) : 0]
          last = [run.node, within && to < end ? unitsBefore(text, to - start) : text.length]
        }
        if (first !== null) found.push([first, last])
      }
      return found
    },
    // How far across the text from FROM to TO reaches, with the elements
    // around it that hold nothing else, so that a table's cell counts
    // whole, its padding with it. Null where none of it is laid out.
    across(from, to) {
      const runs = blocks.flatMap((b) => b.runs).map((run) => ({ run, el: run.el ?? run.node.parentElement, held: heldBy(run) }))
      const within = ({ held: [start, end] }) => from <= start && end <= to
      const others = runs.filter((r) => !within(r))
      const alone = (el) => !el.matches('.line, [data-tuna-row]') && !others.some((r) => el.contains(r.el))
      const rects = []
      for (const { run, el, held: [start, end] } of runs) {
        if (end <= from || start >= to) continue
        if (alone(el)) {
          let around = el
          while (!roots.includes(around) && alone(around.parentElement)) around = around.parentElement
          rects.push(...rectsOf(around))
        } else if (run.node !== undefined) {
          const text = run.node.data
          const unit = (pos) => (run.per === 1 ? unitsBefore(text, pos - start) : pos <= start ? 0 : text.length)
          range.setStart(run.node, unit(Math.max(from, start)))
          range.setEnd(run.node, unit(Math.min(to, end)))
          rects.push(...range.getClientRects())
        } else {
          rects.push(...rectsOf(el))
        }
      }
      const shown = rects.filter((r) => r.height > 0)
      return shown.length === 0 ? null : [Math.min(...shown.map((r) => r.left)) - left, Math.max(...shown.map((r) => r.right)) - left]
    },
    // The rows of text that lie wholly between TOP and BOTTOM: where
    // the first of them starts, and where the last starts and ends.
    // Null where none does. A block's rows come in the order of its
    // text, so the first row past TOP and the last before BOTTOM are
    // found by halving.
    shown(top, bottom) {
      let first = null
      let last = null
      for (const b of blocks) {
        const r = outerOf(b)
        if (r.bottom <= top || r.top >= bottom) continue
        const units = unitsOf(b)
        if (units.length === 0) {
          const row = b.emptyAt === null ? null : emptyRow(b)
          if (row === null || row.top < top - near || row.bottom > bottom + near) continue
          first ??= b.emptyAt
          last = [b.emptyAt, b.emptyAt]
          continue
        }
        const inside = (row) => row !== null && row.top >= top - near && row.bottom <= bottom + near
        if (first === null) {
          const k = firstFrom(-1, 1, units.length, (i) => { const g = boxOf(units[i]); return g !== null && g.top >= top - near })
          const row = k < units.length ? rowOf(b, k) : null
          if (inside(row)) first = units[row.lo].start
        }
        const k = firstFrom(units.length, -1, -1, (i) => { const g = boxOf(units[i]); return g !== null && g.bottom <= bottom + near })
        const row = k >= 0 ? rowOf(b, k) : null
        if (inside(row)) last = [units[row.lo].start, units[row.hi - 1].end]
      }
      return first === null || last === null ? null : { first, last }
    },
    // The caret's box, or null where the position is not laid out.
    caret(pos, side) {
      const c = caret(pos, side)
      return c === null ? null : { x: c.x - left, top: c.top, bottom: c.bottom, el: c.i < 0 ? c.b.el : unitsOf(c.b)[c.i].el ?? unitsOf(c.b)[c.i].node.parentElement }
    },
    // ROWS rows from the cursor, toward GOAL where one is kept: where
    // a cursor stands where the walk ends, and how many rows it went,
    // fewer where what is read ends first. A row that offers no place
    // is passed and not counted. A walk that went no row lands in the
    // cursor's own, or where that offers no place, at the cursor. Null
    // where the cursor is not laid out.
    move(pos, side, goal, rows) {
      const c = caret(pos, side)
      if (c === null) return null
      const x = goal === null ? c.x + slid(c.b) : goal + left
      const row = rowOf(c.b, c.i)
      if (row === null) return null
      const walk = walkFrom(row, x, rows)
      if (walk.found === 0) walk.place = nearest(rowOf(c.b, c.i), x)
      return walk.place === null ? { pos, side, x: x - left, found: walk.found } : landed(walk, x)
    },
    // As move does, from beyond what is read: its first row the way of
    // ROWS is one row on.
    enter(goal, rows) {
      const x = goal + left
      const y = rows > 0 ? -beyond : beyond
      const walk = walkFrom({ b: { el: null, units: [] }, lo: 0, hi: 0, top: y, bottom: y }, x, rows)
      return walk.place === null ? { found: 0 } : landed(walk, x)
    },
  }
}
