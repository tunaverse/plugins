import { definePreview } from 'views-layer'
import { codePoints } from 'views-marks'

definePreview('insert', ({ point, text }) => (codePoints(text) === 1 && !/\p{Cc}/u.test(text) ? { from: point, to: point, text } : null))

// DEL takes one code point, a mark typed on a character alone.
definePreview('erase-back', ({ point, rows }) => (rows.text(point - 1, point) === null ? null : { from: point - 1, to: point, text: '' }))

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
// starts with none. The line is read back to the break before it, a
// position at a time, which holds in a line cut into pieces too.
definePreview('newline', ({ point, data, rows }) => {
  const at = { from: point, to: point, text: '\n' }
  if (data.newline !== 'unindented') return data.newline === 'plain' ? at : null
  let start = point
  for (let c = rows.text(start - 1, start); c !== '\n'; c = rows.text(start - 1, start)) {
    if (c === null) return null
    start--
  }
  const before = rows.text(start, point)
  const blank = /^[ \t]|[ \t]$/
  return before === null || before === '' || blank.test(before) || /^[ \t]/.test(rows.text(point, point + 1) ?? '') ? null : at
})

const to = (point) => (point === null ? null : { point, side: 1, goal: null })

definePreview('word-forward', ({ point, data, rows }) => to(rows.word(point, 1, data.words)))
definePreview('word-back', ({ point, data, rows }) => to(rows.word(point, -1, data.words)))

const erased = (a, b) => (b === null || a === b ? null : { from: Math.min(a, b), to: Math.max(a, b), text: '' })

definePreview('erase-word-forward', ({ point, data, rows }) => erased(point, rows.word(point, 1, data.words)))
definePreview('erase-word-back', ({ point, data, rows }) => erased(point, rows.word(point, -1, data.words)))
