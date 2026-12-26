#!tuna
(plugin (views-test reader))
(import (tuna) (buffers) (document) (json))

;; A reading of what a view's own lines show that shares nothing with
;; the view's own reader: positions come from the buffer's text, walked
;; beside the text the page drew, never from the marks; every unit's box
;; is read; rows are told by where a unit starts back at the left; and a
;; landing is the nearest of every place in the row. Run before the
;; page's scripts, it gives the page one object to ask.
(define script
  (string-append
    "(() => {\n"
    "  const graphemes = new Intl.Segmenter(undefined, { granularity: 'grapheme' })\n"
    "  const count = (text) => [...text].length\n"
    "\n"
    "  // The text nodes of a drawn line, without what stands in its gutter\n"
    "  // and what a view inside the line shows.\n"
    "  function textNodes(line) {\n"
    "    const nodes = []\n"
    "    const walk = document.createTreeWalker(line, NodeFilter.SHOW_TEXT)\n"
    "    for (let t = walk.nextNode(); t !== null; t = walk.nextNode()) {\n"
    "      if (t.parentElement.closest('.view-gutter') === null && t.parentElement.closest('.view') === line.closest('.view') && t.data.length > 0) nodes.push(t)\n"
    "    }\n"
    "    return nodes\n"
    "  }\n"
    "\n"
    "  // Each drawn line matched with the source line it shows: the same\n"
    "  // text, or for a line of which only a part is drawn, a part of it.\n"
    "  function match(drawn, source) {\n"
    "    let from = 0\n"
    "    return drawn.map((text) => {\n"
    "      for (let j = from; j < source.length; j++) {\n"
    "        const whole = source[j].parts.map((p) => p[1]).join('')\n"
    "        if (whole === text) {\n"
    "          from = j + 1\n"
    "          return { line: source[j], skip: 0 }\n"
    "        }\n"
    "        const at = text.length >= 16 ? whole.indexOf(text) : -1\n"
    "        if (at >= 0) {\n"
    "          from = j\n"
    "          return { line: source[j], skip: at }\n"
    "        }\n"
    "      }\n"
    "      throw new Error('a drawn line is no line of the source: ' + JSON.stringify(text.slice(0, 40)))\n"
    "    })\n"
    "  }\n"
    "\n"
    "  // Every unit the view's own lines show, in order, each with the\n"
    "  // positions it starts and ends at, its box and its row; and the rows.\n"
    "  // SOURCE lists each line of the text as its parts: a position, the\n"
    "  // text drawn there and, for a part that stands whole for so many\n"
    "  // positions, that count; none for text drawn that holds no position.\n"
    "  function layout(view, source) {\n"
    "    // A foot's lines come after those that scroll, and below them.\n"
    "    const parts = [view.children[1], ...(view.children[3]?.slot === 'foot' ? [view.children[3]] : [])]\n"
    "    const lines = parts.flatMap((part) => [...part.querySelectorAll('.line')]).filter((el) => el.closest('.view') === view)\n"
    "    const drawn = lines.map((el) => textNodes(el).map((t) => t.data).join(''))\n"
    "    const matched = match(drawn, source)\n"
    "    const range = document.createRange()\n"
    "    const rows = []\n"
    "    const units = []\n"
    "    lines.forEach((el, k) => {\n"
    "      const nodes = textNodes(el)\n"
    "      const { line, skip } = matched[k]\n"
    "      // Where each character of the line's drawn text stands: its part\n"
    "      // and its offset in the part.\n"
    "      const spots = []\n"
    "      for (const part of line.parts) for (let i = 0; i < part[1].length; i++) spots.push([part, i])\n"
    "      let offset = skip\n"
    "      // Units come in the text's order, so the positions before one are\n"
    "      // counted on from the one before it: counted from the part's start\n"
    "      // each time, the end of a line of 750,000 characters is never read.\n"
    "      let counted = { part: null, inside: 0, count: 0 }\n"
    "      const positionsBefore = (part, inside) => {\n"
    "        if (counted.part !== part || inside < counted.inside) counted = { part, inside: 0, count: 0 }\n"
    "        counted.count += count(part[1].slice(counted.inside, inside))\n"
    "        counted.inside = inside\n"
    "        return counted.count\n"
    "      }\n"
    "      let row = null\n"
    "      let last = null\n"
    "      let open = null\n"
    "      const place = (unit) => {\n"
    "        const r = unit.box\n"
    "        if (r !== null) {\n"
    "          if (row === null || (last !== null && r.left < last.right - 1 && r.top > last.top + 1) || r.top >= row.bottom - 0.5) {\n"
    "            row = { units: [], top: r.top, bottom: r.bottom, line: el }\n"
    "            rows.push(row)\n"
    "          }\n"
    "          row.top = Math.min(row.top, r.top)\n"
    "          row.bottom = Math.max(row.bottom, r.bottom)\n"
    "          last = r\n"
    "        }\n"
    "        if (row !== null) {\n"
    "          unit.row = row\n"
    "          row.units.push(unit)\n"
    "        }\n"
    "        units.push(unit)\n"
    "      }\n"
    "      for (const node of nodes) {\n"
    "        for (const { segment, index } of graphemes.segment(node.data)) {\n"
    "          const [part, inside] = spots[offset]\n"
    "          range.setStart(node, index)\n"
    "          range.setEnd(node, index + segment.length)\n"
    "          const rects = [...range.getClientRects()].filter((r) => r.height > 0)\n"
    "          const box = rects.length > 0 ? { left: rects[0].left, right: rects[0].right, top: rects[0].top, bottom: rects[0].bottom } : null\n"
    "          if (part.length === 3 && part[2] === 0) {\n"
    "            // Text drawn at a position that holds none of its own.\n"
    "            open = null\n"
    "          } else if (part.length === 3) {\n"
    "            // A part that stands whole for its positions is one unit,\n"
    "            // whatever it draws.\n"
    "            if (open === null || open.part !== part) {\n"
    "              open = { part, start: part[0], end: part[0] + part[2], box, line }\n"
    "              place(open)\n"
    "            } else if (box !== null && open.box !== null) {\n"
    "              open.box.right = Math.max(open.box.right, box.right)\n"
    "            }\n"
    "          } else {\n"
    "            open = null\n"
    "            const before = positionsBefore(part, inside)\n"
    "            place({ start: part[0] + before, end: part[0] + before + count(segment), box, line })\n"
    "          }\n"
    "          offset += segment.length\n"
    "        }\n"
    "      }\n"
    "      if (nodes.length === 0) {\n"
    "        const r = el.getBoundingClientRect()\n"
    "        const c = getComputedStyle(el)\n"
    "        const x = r.left + parseFloat(c.paddingLeft) + parseFloat(c.borderLeftWidth)\n"
    "        const empty = { units: [], top: r.top, bottom: r.bottom, line: el, empty: { pos: line.parts[0][0], x, line } }\n"
    "        rows.push(empty)\n"
    "      }\n"
    "    })\n"
    "    const below = (row) => (parts.length > 1 && parts[1].contains(row.line) ? 1 : 0)\n"
    "    rows.sort((a, b) => below(a) - below(b) || a.top - b.top)\n"
    "    return { rows, units, left: view.children[1].getBoundingClientRect().left }\n"
    "  }\n"
    "\n"
    "  // Every place a position is laid at: where the unit that starts at it\n"
    "  // starts, and where the unit that ends at it ends.\n"
    "  function places(l) {\n"
    "    const out = []\n"
    "    for (const row of l.rows) {\n"
    "      if (row.empty) out.push({ pos: row.empty.pos, lead: true, x: row.empty.x, row, line: row.empty.line })\n"
    "      for (const u of row.units) {\n"
    "        if (u.box === null) continue\n"
    "        out.push({ pos: u.start, lead: true, x: u.box.left, row, box: u.box, line: u.line })\n"
    "        out.push({ pos: u.end, lead: false, x: u.box.right, row, box: u.box, line: u.line })\n"
    "      }\n"
    "    }\n"
    "    return out\n"
    "  }\n"
    "\n"
    "  // STOPS is what the server says of where a cursor may stand: under\n"
    "  // \"of\", for each position that is no stop itself, the stop of its\n"
    "  // place, or null where its place has none. A place's positions have\n"
    "  // only the openings and closings of nodes between them, so they are\n"
    "  // drawn at the edges of the text before and after them; a stop is\n"
    "  // laid in a line only where it is one of that line's positions.\n"
    "  // Without STOPS every position is a stop.\n"
    "  function stopOf(stops, place) {\n"
    "    const of = stops?.of ?? {}\n"
    "    if (!(place.pos in of)) return place.pos\n"
    "    const s = of[place.pos]\n"
    "    return s !== null && place.line.from <= s && s <= place.line.to ? s : null\n"
    "  }\n"
    "\n"
    "  // Where a cursor at the stop POS on SIDE is drawn. A stop that text\n"
    "  // starts or ends at is drawn at that edge. One that no text starts or\n"
    "  // ends at is drawn where the text before its place ends, upstream, or\n"
    "  // the text after it starts; and one drawn at one of those is drawn at\n"
    "  // the other too where the two lie on different rows.\n"
    "  function placeOf(all, pos, side, stops) {\n"
    "    const members = all.filter((p) => stopOf(stops, p) === pos)\n"
    "    const exactLead = members.find((p) => p.pos === pos && p.lead)\n"
    "    const exactTrail = members.find((p) => p.pos === pos && !p.lead)\n"
    "    const up = members.find((p) => !p.lead)\n"
    "    const down = members.find((p) => p.lead)\n"
    "    const both = (!exactLead && !exactTrail) || (up !== undefined && down !== undefined && up.row !== down.row)\n"
    "    const lead = exactLead ?? (both ? down : undefined)\n"
    "    const trail = exactTrail ?? (both ? up : undefined)\n"
    "    return (side > 0 ? lead ?? trail : trail ?? lead) ?? null\n"
    "  }\n"
    "\n"
    "  // A place at the end of a unit is the upstream side of its stop only\n"
    "  // where the stop is laid again somewhere else: the same position at\n"
    "  // another point, or another position of its place on another row.\n"
    "  function sideOf(all, place, stops) {\n"
    "    if (place.lead) return 1\n"
    "    const stop = stopOf(stops, place)\n"
    "    const again = all.find((p) => p.lead && stopOf(stops, p) === stop &&\n"
    "      (p.pos === place.pos ? p.row !== place.row || Math.abs(p.x - place.x) > 1 : p.row !== place.row))\n"
    "    return again !== undefined ? -1 : 1\n"
    "  }\n"
    "\n"
    "  // The place in ROW nearest X at which a stop is laid.\n"
    "  function nearestIn(all, row, x, stops) {\n"
    "    let best = null\n"
    "    for (const p of all) {\n"
    "      if (p.row !== row || stopOf(stops, p) === null) continue\n"
    "      if (best === null || Math.abs(p.x - x) < Math.abs(best.x - x)) best = p\n"
    "    }\n"
    "    return best\n"
    "  }\n"
    "\n"
    "  window.__reader = {\n"
    "    // Where a cursor at POS on SIDE lands ROWS rows on, by an exhaustive\n"
    "    // search of the row for the place nearest the goal. A row at which\n"
    "    // no stop is laid is passed and not counted; where no row that way\n"
    "    // holds one, the cursor lands in its own row.\n"
    "    move(view, source, pos, side, goal, rows, stops) {\n"
    "      const l = layout(view, source)\n"
    "      const all = places(l)\n"
    "      const from = placeOf(all, pos, side, stops)\n"
    "      if (from === null) return null\n"
    "      const x = goal === null ? from.x : goal + l.left\n"
    "      const at = l.rows.indexOf(from.row)\n"
    "      const step = Math.sign(rows)\n"
    "      let best = null\n"
    "      let went = 0\n"
    "      for (let k = at + step; k >= 0 && k < l.rows.length && went < Math.abs(rows); k += step) {\n"
    "        const found = nearestIn(all, l.rows[k], x, stops)\n"
    "        if (found !== null) {\n"
    "          best = found\n"
    "          went++\n"
    "        }\n"
    "      }\n"
    "      best ??= nearestIn(all, l.rows[at], x, stops)\n"
    "      if (best === null) return { pos, side, x: x - l.left, went: 0, rows: l.rows.length, from: at }\n"
    "      return { pos: stopOf(stops, best), side: sideOf(all, best, stops), x: x - l.left, went: step * went, rows: l.rows.length, from: at }\n"
    "    },\n"
    "    // The box of the unit a caret at POS on SIDE stands at the edge of,\n"
    "    // and that edge.\n"
    "    caret(view, source, pos, side, stops) {\n"
    "      const l = layout(view, source)\n"
    "      const place = placeOf(places(l), pos, side, stops)\n"
    "      if (place === null) return null\n"
    "      return place.box ? { x: place.x, top: place.box.top, bottom: place.box.bottom } : { x: place.x, top: place.row.top, bottom: place.row.bottom }\n"
    "    },\n"
    "    // Each row's first and last position, top to bottom.\n"
    "    rows(view, source) {\n"
    "      return layout(view, source).rows.map((row) => (row.empty ? [row.empty.pos, row.empty.pos] : [row.units[0].start, row.units[row.units.length - 1].end]))\n"
    "    },\n"
    "    // The positions the first and the last text to show in the view's\n"
    "    // box start at, in the order of the text; null where none does.\n"
    "    // Text shows whose middle is inside the box: a row of which the\n"
    "    // box's edge leaves a sliver is not what a reader is looking at.\n"
    "    shown(view, source) {\n"
    "      const r = view.getBoundingClientRect()\n"
    "      const inside = layout(view, source).units.filter((u) => {\n"
    "        if (u.box === null) return false\n"
    "        const [x, y] = [(u.box.left + u.box.right) / 2, (u.box.top + u.box.bottom) / 2]\n"
    "        return x > r.left && x < r.right && y > r.top && y < r.bottom })\n"
    "      return inside.length === 0 ? null : [inside[0].start, inside[inside.length - 1].start]\n"
    "    },\n"
    "    // Every unit's box, to tell whether anything laid out has moved.\n"
    "    boxes(view, source) {\n"
    "      return layout(view, source).units.map((u) => (u.box === null ? null : [u.box.left, u.box.top, u.box.right, u.box.bottom]))\n"
    "    },\n"
    "  }\n"
    "  return true\n"
    "})()\n"))

;; A buffer's text as the reader takes it, each line one part of plain
;; text: its start, past the openings of the nodes it starts with, and
;; its text.
(define (plain buffer)
  (let* ([doc (buffers:document buffer)] [end (document:length doc)] [last (document:line doc end)])
    (list->vector
      (map (lambda (i)
             (let* ([line (+ i 1)]
                    [start (let loop ([p (document:line-start doc line)])
                             (if (and (< p end) (document:node? (document:token doc p))) (loop (+ p 1)) p))]
                    [stop (if (= line last) (- end 1) (- (document:line-start doc (+ line 1)) 1))])
               (list (cons "parts" (vector (vector start (if (< start stop) (buffers:text-between doc start stop) "")))))))
           (iota last)))))

;; A buffer's text as the reader takes it where nodes lie inside its
;; lines: each line its runs of characters, each with the position it
;; starts at, a run ending where a node opens or closes. A line that
;; draws no character is one empty part, at the first position past the
;; openings it starts with.
(define (runs buffer)
  (let* ([doc (buffers:document buffer)] [end (document:length doc)] [last (document:line doc end)])
    (list->vector
      (map (lambda (i)
             (let* ([line (+ i 1)] [from (document:line-start doc line)]
                    [to (if (= line last) end (- (document:line-start doc (+ line 1)) 1))])
               (let loop ([p from] [start #f] [chars '()] [parts '()])
                 (define (closed)
                   (if start (cons (vector start (list->string (reverse chars))) parts) parts))
                 (if (>= p to)
                     (let ([parts (closed)])
                       (list (cons "parts"
                                   (if (null? parts)
                                       (vector (vector (let skip ([q from])
                                                         (if (and (< q to) (document:node? (document:token doc q))) (skip (+ q 1)) q))
                                                       ""))
                                       (list->vector (reverse parts))))
                             (cons "from" from)
                             (cons "to" to)))
                     (let ([t (document:token doc p)])
                       (if (char? t)
                           (loop (+ p 1) (or start p) (cons t chars) parts)
                           (loop (+ p 1) #f '() (closed))))))))
           (iota last)))))

;; Where the server lets a cursor stand in BUFFER, as the reader takes
;; it: for each position that is no stop itself, the stop of its place,
;; or null where its place has none.
(define (stops buffer)
  (let ([end (document:length (buffers:document buffer))])
    (list (cons "of"
                (let loop ([p end] [of '()])
                  (if (< p 0)
                      of
                      (let ([s (buffers:stop buffer p)])
                        (loop (- p 1) (if (eqv? s p) of (cons (cons (number->string p) (or s 'null)) of))))))))))

;; The call of one of the reader's procedures on a view, with a source.
(define (call name view source . arguments)
  (format "window.__reader.~a(document.getElementById('view-~a'), ~a~a)" name view (json->string source)
          (apply string-append (map (lambda (a) (string-append ", " (if (string? a) a (json->string a)))) arguments))))
