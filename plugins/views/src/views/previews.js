import { codePoints } from 'views-marks'

// A line cut into pieces has text that cannot be read, and reading a long
// line one position at a time is slow: it is read back in pieces that
// double, and by one where a piece takes in what cannot be read.
function textBefore(point, rows) {
  let [start, k] = [point, 1]
  for (;;) {
    const piece = rows.text(start - k, start)
    if (piece?.includes('\n')) return [rows.text(start - codePoints(piece.slice(piece.lastIndexOf('\n') + 1)), point), true]
    if (piece === null && k === 1) return [rows.text(start, point), false]
    ;[start, k] = piece === null ? [start, 1] : [start - k, k * 2]
  }
}

const to = (point) => (point === null ? null : { point, side: 1, goal: null })

const erased = (a, b) => (b === null || a === b ? null : { from: Math.min(a, b), to: Math.max(a, b), text: '' })

function byColumn({ point, kept, data, rows }, way) {
  const lines = rows.beside(point, way)
  if (lines === null) return null
  const past = (c, at) => (c === '\t' ? at + data.tab - (at % data.tab) : at + 1)
  const goal = kept ?? lines.here.chars.reduce((at, [p, c]) => (p < point ? past(c, at) : at), 0)
  let at = 0
  const there = lines.there.chars.find(([, c]) => (at = past(c, at)) > goal)
  return { point: there?.[0] ?? lines.there.end, side: 1, goal: null, kept: goal }
}

function landingFrom(point, rows, way) {
  const row = rows.element(point)?.closest('[data-tuna-row]')
  const landings = row == null ? [] : [...row.closest('.view-lines').querySelectorAll('[data-landing]')]
  const k = landings.findIndex((l) => l.contains(row) || l.closest('[data-tuna-row]') === row)
  return k < 0 || landings[k + way] === undefined ? null : to(rows.start(landings[k + way]))
}

// A list whose current row a view's keys move is drawn outside that view,
// so the server names the view on an element around the list. A heading
// in it stands beside its row, not in one.
function rowBeside(view, way) {
  const lists = '[role="list"], ul, ol'
  const list = document.querySelector(`[data-rows-for="${view.dataset.view}"]`)?.querySelector(lists)
  if (list == null) return null
  const rows = [...list.querySelectorAll('[data-tuna-row] > :is(li, [role="listitem"])')].filter((el) => el.parentElement.closest(lists) === list)
  const at = rows.findIndex((el) => el.getAttribute('aria-current') === 'true')
  const next = at < 0 ? rows[0] : rows[at + way]
  return next === undefined ? null : { current: next }
}

export const previews = Object.freeze({
  'insert': ({ point, text }) => (codePoints(text) === 1 && !/\p{Cc}/u.test(text) ? { from: point, to: point, text } : null),

  // DEL dedents rather than erase after some text, as Tuna's data for the
  // view tells.
  'erase-back': ({ point, data, rows }) =>
    (rows.text(point - 1, point) === null || (data.dedents !== undefined && new RegExp(data.dedents).test(textBefore(point, rows)[0])) ? null
      : { from: point - 1, to: point, text: '' }),

  // Tuna's grapheme clusters are not the browser's, which agree only on one
  // code point.
  'erase-forward': ({ point, rows }) => {
    const cluster = rows.cluster(point, 1)
    return cluster === null || codePoints(cluster) !== 1 ? null : { from: point, to: point + 1, text: '' }
  },

  // With electric indentation and no indenter, RET indents the new line
  // as the nearest line above that holds more than blanks, and takes the
  // blanks that end the line it ends and start the text after it: none
  // of that changes anything where the text before the cursor is a whole
  // line that starts and ends in other than a blank, and the text after
  // starts with none.
  'newline': ({ point, data, rows }) => {
    const at = { from: point, to: point, text: '\n' }
    if (data.newline !== 'unindented') return data.newline === 'plain' ? at : null
    const [before, whole] = textBefore(point, rows)
    const blank = /^[ \t]|[ \t]$/
    return !whole || before === '' || blank.test(before) || /^[ \t]/.test(rows.text(point, point + 1) ?? '') ? null : at
  },

  'word-forward': ({ point, data, rows }) => to(rows.word(point, 1, data.words)),
  'word-back': ({ point, data, rows }) => to(rows.word(point, -1, data.words)),
  'erase-word-forward': ({ point, data, rows }) => erased(point, rows.word(point, 1, data.words)),
  'erase-word-back': ({ point, data, rows }) => erased(point, rows.word(point, -1, data.words)),
  'char-forward': ({ point, rows }) => to(rows.adjacent(point, 1)),
  'char-back': ({ point, rows }) => to(rows.adjacent(point, -1)),
  'line-start': ({ point, rows }) => to(rows.line(point)?.[0] ?? null),
  'line-end': ({ point, rows }) => to(rows.line(point)?.[1] ?? null),
  'line-down': ({ point, side, goal, rows }) => rows.landing(point, side, goal, 1),
  'line-up': ({ point, side, goal, rows }) => rows.landing(point, side, goal, -1),
  'column-down': (c) => byColumn(c, 1),
  'column-up': (c) => byColumn(c, -1),
  'landing-down': ({ point, rows }) => landingFrom(point, rows, 1),
  'landing-up': ({ point, rows }) => landingFrom(point, rows, -1),
  'row-down': ({ view }) => rowBeside(view, 1),
  'row-up': ({ view }) => rowBeside(view, -1),
  'press': ({ hit }) => (hit === null ? null : { point: hit, side: 1, goal: null, mark: null }),
})
