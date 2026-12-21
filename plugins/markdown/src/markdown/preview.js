import { definePreview } from 'views-layer'

// A row's move goes to the cell in the same column of the row beside,
// as far into it as the cursor was into its cell when the run of moves
// began. Past the table's rows it is a line's move, which waits for
// Tuna.
function cellBeside(point, kept, rows, way) {
  const cell = rows.element(point)?.closest('.markdown-table-cell')
  if (cell == null) return null
  const table = cell.closest('.markdown-table')
  const all = [...table.querySelectorAll('.markdown-table-row')]
  const row = cell.closest('.markdown-table-row')
  const cellsOf = (r) => [...r.querySelectorAll('.markdown-table-cell')]
  const target = all[all.indexOf(row) + way]
  if (target === undefined) return null
  const cells = cellsOf(target)
  const below = cells[Math.min(cellsOf(row).indexOf(cell), cells.length - 1)]
  const [from, start, end] = [rows.start(cell), rows.start(below), rows.end(below)]
  if (from === null || start === null || end === null) return null
  const column = kept ?? point - from
  return { point: Math.min(start + column, end), side: 1, goal: null, kept: column }
}

definePreview('table-row-down', ({ point, kept, rows }) => cellBeside(point, kept, rows, 1))
definePreview('table-row-up', ({ point, kept, rows }) => cellBeside(point, kept, rows, -1))

// DEL moves a line whose text before the cursor is only blanks.
definePreview('erase-back-outside-indentation', ({ point, rows }) => {
  let at = point
  while (/^[ \t]$/.test(rows.text(at - 1, at) ?? '')) at--
  const before = rows.text(at - 1, at)
  return before === null || (at < point && before === '\n') ? null : { from: point - 1, to: point, text: '' }
})
