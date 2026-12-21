import { definePreview } from 'views-layer'

// A list whose rows a command in a view moves through, as a read's list
// of matches does, is marked with that view's number; its selected row
// moves, and the cursor stays.
function rowBeside(view, way) {
  const list = document.querySelector(`[data-ui-rows-for="${view.dataset.view}"] .ui-list`)
  if (list === null) return null
  const rows = [...list.querySelectorAll('.ui-list-row')].filter((el) => el.closest('.ui-list') === list)
  const at = rows.findIndex((el) => el.getAttribute('aria-current') === 'true')
  const next = at < 0 ? rows[0] : rows[at + way]
  return next === undefined ? null : { current: next }
}

definePreview('row-down', ({ view }) => rowBeside(view, 1))
definePreview('row-up', ({ view }) => rowBeside(view, -1))
