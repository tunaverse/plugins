// A spot is named by the elements the server marked, from the innermost
// outwards, and by how far into the innermost one it lies: the server
// resolves a mark from its value alone, whatever the layout. A row and a
// piece of a cut line are marks by their numbers.
export const MARKS = '[data-tuna-at], [data-tuna-row], [data-tuna-piece]'

export function namesOf(el) {
  const names = []
  if (el.hasAttribute('data-tuna-at')) names.push(el.getAttribute('data-tuna-at'))
  if (el.hasAttribute('data-tuna-piece')) names.push(`p${el.getAttribute('data-tuna-piece')}`)
  if (el.hasAttribute('data-tuna-row')) names.push(`r${el.getAttribute('data-tuna-row')}`)
  return names
}

export function marksFrom(el) {
  const at = []
  for (let e = el.closest(MARKS); e !== null; e = e.parentElement?.closest(MARKS) ?? null) at.push(...namesOf(e))
  return at
}

// The box of what EL lays out. An element that lays out none of its own,
// as a node's, whose display is contents, has the box around what it
// holds: its own is empty and at the page's corner, which would put
// every point outside it.
export function boxOf(el) {
  const own = el.getBoundingClientRect()
  if (own.width > 0 || own.height > 0 || el.firstChild === null) return own
  const held = document.createRange()
  held.selectNodeContents(el)
  return held.getBoundingClientRect()
}

export function codePoints(text) {
  let n = 0
  for (const _ of text) n++
  return n
}

const own = (el) => el.closest('[data-tuna-at]')

// Where a caret at NODE and OFFSET stands: the mark of the text it is
// in, or of the element it is between the children of, and the code
// points from that mark's start, counted as the server counts them: in
// the text the mark holds and no other mark does. Null outside every
// mark.
export function caretOf(node, offset) {
  const el = node.nodeType === Node.TEXT_NODE ? node.parentElement : node
  const mark = el === null ? null : own(el)
  if (mark === null) return null
  const end = document.createRange()
  end.setStart(node, offset)
  let count = 0
  const walk = document.createTreeWalker(mark, NodeFilter.SHOW_TEXT)
  for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) {
    if (t === node) return [mark.getAttribute('data-tuna-at'), count + codePoints(t.data.slice(0, offset))]
    if (end.comparePoint(t, t.data.length) > 0) break
    if (own(t.parentElement) === mark) count += codePoints(t.data)
  }
  return [mark.getAttribute('data-tuna-at'), count]
}

// What stands in the gutter's gap stands beside many rows of text, so
// it says nothing of which one is near.
const LEAVES = `:is(${MARKS}):not(.view-gutter-gap *)`

// The marks in BOX that hold no other mark: the units a spot is counted in.
const leavesIn = (box) => [...box.querySelectorAll(LEAVES)].filter((el) => el.querySelector(LEAVES) === null)

const middle = (line) => (line.top + line.bottom) / 2

// The lines of laid-out text in EL, top to bottom: each the union of the
// boxes whose middles lie in it. The boxes are sorted first: a browser
// lists an element's boxes and then its text's, so they do not come in
// the order they are laid. An element with nothing laid out in it is one
// line, its own box.
function linesOf(el) {
  const range = document.createRange()
  range.selectNodeContents(el)
  const lines = []
  for (const r of [...range.getClientRects()].sort((a, b) => middle(a) - middle(b))) {
    const last = lines[lines.length - 1]
    if (last && middle(r) < last.bottom) {
      last.bottom = Math.max(last.bottom, r.bottom)
      last.left = Math.min(last.left, r.left)
      last.right = Math.max(last.right, r.right)
    } else {
      lines.push({ el, top: r.top, bottom: r.bottom, left: r.left, right: r.right })
    }
  }
  if (lines.length === 0) {
    const r = el.getBoundingClientRect()
    lines.push({ el, top: r.top, bottom: r.bottom, left: r.left, right: r.right })
  }
  return lines
}

const away = (x, lo, hi) => (x < lo ? lo - x : x > hi ? x - hi : 0)

// The code points from EL's start to the caret nearest X on the line of
// laid-out text around Y. Single characters' boxes are in reading order,
// so the first character not before the point is found by halving. A
// caret past the last character of a line that wraps would show on the
// next line, so it stays before that character.
export function countAt(el, x, y) {
  const texts = []
  let total = 0
  const walk = document.createTreeWalker(el, NodeFilter.SHOW_TEXT)
  for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) {
    texts.push([t, total])
    total += t.data.length
  }
  if (total === 0) return undefined
  const range = document.createRange()
  const boxAt = (k) => {
    let i = texts.length - 1
    while (texts[i][1] > k) i--
    range.setStart(texts[i][0], k - texts[i][1])
    range.setEnd(texts[i][0], k - texts[i][1] + 1)
    return range.getClientRects()[0]
  }
  // A character with no box, such as a space that a line break took,
  // lies where the next one with a box does.
  const boxFrom = (k) => {
    for (; k < total; k++) {
      const r = boxAt(k)
      if (r !== undefined) return r
    }
    return null
  }
  const before = (r) => r !== null && (r.bottom <= y || (r.top <= y && (r.left + r.right) / 2 <= x))
  let lo = 0
  let hi = total
  while (lo < hi) {
    const mid = (lo + hi) >> 1
    if (before(boxFrom(mid))) lo = mid + 1
    else hi = mid
  }
  const next = boxFrom(lo)
  if (lo > 0 && next !== null && next.top > y) lo--
  let count = 0
  for (const [t, base] of texts) {
    if (base >= lo) break
    count += codePoints(t.data.slice(0, lo - base))
  }
  return count
}

// The line of BOX's units nearest the point X, Y. A point as near two
// lines is on the lower, as a point on the edge between two boxes is in
// the lower one. The line is found from the boxes of what is laid out
// and never by asking what is under the point, since something drawn
// over the text, such as a popup, would answer instead.
export function lineNear(box, x, y) {
  let best = null
  let least = Infinity
  for (const leaf of leavesIn(box)) {
    for (const r of leaf.getClientRects()) {
      const d = away(y, r.top, r.bottom) * 1e6 + away(x, r.left, r.right)
      if (d <= least) [best, least] = [leaf, d]
    }
  }
  if (best === null) return null
  return linesOf(best).reduce((a, b) => (away(y, b.top, b.bottom) <= away(y, a.top, a.bottom) ? b : a))
}
