import { codePoints } from 'views-marks'

const to = (point) => (point === null ? null : { point, side: 1, goal: null })

const erased = (a, b) => (b === null || a === b ? null : { from: Math.min(a, b), to: Math.max(a, b), text: '' })

const typed = ({ point, mark, data }, text) => {
  const other = data.replaces === true ? mark ?? point : point
  return { from: Math.min(point, other), to: Math.max(point, other), text }
}

function byColumn({ point, kept, data, rows }, way) {
  const lines = rows.beside(point, way)
  if (lines === null) return null
  const past = (c, at) => (c === '\t' ? at + data.tab - (at % data.tab) : at + 1)
  const goal = kept ?? lines.here.chars.reduce((at, [p, c]) => (p < point ? past(c, at) : at), 0)
  let at = 0
  const there = lines.there.chars.find(([, c]) => (at = past(c, at)) > goal)
  const to = there?.[0] ?? lines.there.end
  return to === null ? null : { point: to, side: 1, goal: null, kept: goal }
}

function landingFrom(point, rows, way) {
  const row = rows.element(point)?.closest('[data-tuna-row]')
  const landings = row == null ? [] : [...row.closest('.view-lines').querySelectorAll('[data-landing]')]
  const k = landings.findIndex((l) => l.contains(row) || l.closest('[data-tuna-row]') === row)
  const landing = landings[k + way]
  if (k < 0 || (landing === undefined && rows.more(way))) return null
  // A landing that is a list's current row hands that on.
  const current = landings[k].getAttribute('aria-current') === 'true' ? landing : undefined
  const start = landing === undefined ? point : rows.start(landing)
  return start === null ? null : { ...to(start), current }
}

// Where the rows drawn begin inside the section, its first landing is of a
// section in it.
function sectionBack(point, rows) {
  const section = rows.element(point)?.closest('section, .view-lines')
  const heading = section?.querySelector('[data-landing]')
  const start = heading?.closest('section') === section && section != null ? rows.start(heading) : null
  if (start === null) return null
  return rows.stop(point) === rows.stop(start) ? landingFrom(point, rows, -1) : to(start)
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
  'insert': (c) => (codePoints(c.text) === 1 && !/\p{Cc}/u.test(c.text) ? typed(c, c.text) : null),

  // Over a region it is the region that goes, as Tuna has it unless told
  // otherwise.
  'erase-back': ({ point, mark, rows }) =>
    erased(point, mark ?? (rows.text(point - 1, point) === null ? null : point - 1)),
  'erase-forward': ({ point, mark, rows }) => {
    const cluster = rows.cluster(point, 1)
    return erased(point, mark ?? (cluster === null ? null : point + codePoints(cluster)))
  },

  // The line's own indentation; Tuna's screen brings an indenter's.
  'newline': (c) => {
    const start = c.rows.line(c.point)?.[0] ?? c.point
    return typed(c, `\n${/^[ \t]*/.exec(c.rows.text(start, c.point) ?? '')[0]}`)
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
  'section-back': ({ point, rows }) => sectionBack(point, rows),
  'row-down': ({ view }) => rowBeside(view, 1),
  'row-up': ({ view }) => rowBeside(view, -1),
  'press': ({ hit }) => (hit === null ? null : { point: hit, side: 1, goal: null, mark: null }),
})
