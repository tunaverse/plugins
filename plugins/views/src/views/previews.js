import { definePreview } from 'views-layer'
import { codePoints } from 'views-marks'

definePreview('insert', ({ point, text }) => (codePoints(text) === 1 && !/\p{Cc}/u.test(text) ? { from: point, to: point, text } : null))

// The text before POINT in its line, and whether its line break was
// met before text that cannot be read. A line cut into pieces is read
// too: in pieces that double, and one position at a time where a piece
// would take in what cannot be read.
function textBefore(point, rows) {
  let [start, k] = [point, 1]
  for (;;) {
    const piece = rows.text(start - k, start)
    if (piece?.includes('\n')) return [rows.text(start - codePoints(piece.slice(piece.lastIndexOf('\n') + 1)), point), true]
    if (piece === null && k === 1) return [rows.text(start, point), false]
    ;[start, k] = piece === null ? [start, 1] : [start - k, k * 2]
  }
}

// DEL takes one code point, a mark typed on a character alone, but for
// where the text before it in its line is what DEL moves the line at.
definePreview('erase-back', ({ point, data, rows }) =>
  (rows.text(point - 1, point) === null || (data.dedents !== undefined && new RegExp(data.dedents).test(textBefore(point, rows)[0])) ? null
    : { from: point - 1, to: point, text: '' }))

// Delete takes a grapheme cluster as Tuna divides them, which the page
// can tell only for a cluster of one code point.
definePreview('erase-forward', ({ point, rows }) => {
  const cluster = rows.cluster(point, 1)
  return cluster === null || codePoints(cluster) !== 1 ? null : { from: point, to: point + 1, text: '' }
})

// With electric indentation and no indenter, RET indents the new line
// as the nearest line above that holds more than blanks, and takes the
// blanks that end the line it ends and start the text after it: none
// of that changes anything where the text before the cursor is a whole
// line that starts and ends in other than a blank, and the text after
// starts with none.
definePreview('newline', ({ point, data, rows }) => {
  const at = { from: point, to: point, text: '\n' }
  if (data.newline !== 'unindented') return data.newline === 'plain' ? at : null
  const [before, whole] = textBefore(point, rows)
  const blank = /^[ \t]|[ \t]$/
  return !whole || before === '' || blank.test(before) || /^[ \t]/.test(rows.text(point, point + 1) ?? '') ? null : at
})

const to = (point) => (point === null ? null : { point, side: 1, goal: null })

definePreview('word-forward', ({ point, data, rows }) => to(rows.word(point, 1, data.words)))
definePreview('word-back', ({ point, data, rows }) => to(rows.word(point, -1, data.words)))

const erased = (a, b) => (b === null || a === b ? null : { from: Math.min(a, b), to: Math.max(a, b), text: '' })

definePreview('erase-word-forward', ({ point, data, rows }) => erased(point, rows.word(point, 1, data.words)))
definePreview('erase-word-back', ({ point, data, rows }) => erased(point, rows.word(point, -1, data.words)))

definePreview('char-forward', ({ point, rows }) => to(rows.adjacent(point, 1)))
definePreview('char-back', ({ point, rows }) => to(rows.adjacent(point, -1)))
definePreview('line-start', ({ point, rows }) => to(rows.line(point)?.[0] ?? null))
definePreview('line-end', ({ point, rows }) => to(rows.line(point)?.[1] ?? null))
definePreview('line-down', ({ point, side, goal, rows }) => rows.landing(point, side, goal, 1))
definePreview('line-up', ({ point, side, goal, rows }) => rows.landing(point, side, goal, -1))

// A move by the buffer's lines keeps the column the run began at, a
// column a character and a tab to its stop, as far as the line beside
// reaches.
function byColumn({ point, kept, data, rows }, way) {
  const lines = rows.beside(point, way)
  if (lines === null) return null
  const past = (c, at) => (c === '\t' ? at + data.tab - (at % data.tab) : at + 1)
  const goal = kept ?? lines.here.chars.reduce((at, [p, c]) => (p < point ? past(c, at) : at), 0)
  let at = 0
  const there = lines.there.chars.find(([, c]) => (at = past(c, at)) > goal)
  return { point: there?.[0] ?? lines.there.end, side: 1, goal: null, kept: goal }
}
definePreview('column-down', (c) => byColumn(c, 1))
definePreview('column-up', (c) => byColumn(c, -1))

// A row a command moves to by its own rule draws the place it lands on
// as data-landing, one in each row; the row the cursor is in is the one
// whose landing is in it or holds it.
function landingFrom(point, rows, way) {
  const row = rows.element(point)?.closest('[data-tuna-row]')
  const landings = row == null ? [] : [...row.closest('.view-lines').querySelectorAll('[data-landing]')]
  const k = landings.findIndex((l) => l.contains(row) || l.closest('[data-tuna-row]') === row)
  return k < 0 || landings[k + way] === undefined ? null : to(rows.start(landings[k + way]))
}
definePreview('landing-down', ({ point, rows }) => landingFrom(point, rows, 1))
definePreview('landing-up', ({ point, rows }) => landingFrom(point, rows, -1))

// A press means one place, so it moves no cursor but the primary.
definePreview('press', ({ hit, index }) => (hit === null || index > 0 ? null : { point: hit, side: 1, goal: null, mark: null }))
