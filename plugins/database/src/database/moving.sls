#!tuna
(plugin (database moving))
(import (buffers) (tables) (views) (layout) (editing) (keys) (commands) (web) (ask) (database shown) (database table) (database grid) (database going) (database look))

(define (%here who) (database/grid:here who))

(define (%start g i k) (car (database/grid:cell-range g i k)))

;; Each motion is editing's, by which Shift makes a region and an edge is
;; told; to-cell gets a cell and returns the one to go to.
(define (%move! who n to-cell edge-text)
  (let ([g (%here who)] [view (views:current)])
    (unless (database/grid:some-row? g) (error who "There is no row"))
    (editing:move-cursors! who view n
      (lambda (cursor doc lo hi)
        (let*-values ([(i k) (database/grid:cell-at g (views:cursor-point cursor))] [(i k) (to-cell g i k)])
          (values (%start g i k) #f)))
      (lambda (n) (edge-text g n)))))

(define (%no-row-text g n)
  (let ([t (database/grid:grid-table g)])
    (cond
      [(not (if (> n 0) (database/table:more-after? t) (database/table:more-before? t))) (if (> n 0) "End of the rows" "Beginning of the rows")]
      [(database/table:full? t) (format "~a are held. L reads on" (plural (database/grid:rows g) "row"))]
      [(database/table:reading? t) "More rows are being read"]
      [else "No more rows are read yet"])))

(define (%no-cell-text g n) (if (> n 0) "End of the row" "Beginning of the row"))

(define (%clamp n hi) (fxmax 0 (fxmin n hi)))

(define (%by-rows who n) (%move! who n (lambda (g i k) (values (%clamp (fx+ i n) (fx- (database/grid:rows g) 1)) k)) %no-row-text))
(define (%by-columns who n) (%move! who n (lambda (g i k) (values i (%clamp (fx+ k n) (fx- (database/grid:column-count g) 1)))) %no-cell-text))

(commands:define-command (next-row [n (commands:prefix-number)]) "Moves to the cell N rows down." (%by-rows 'database/moving:next-row n))
(commands:define-command (previous-row [n (commands:prefix-number)]) "Moves to the cell N rows up." (%by-rows 'database/moving:previous-row (- n)))
(commands:define-command (next-cell [n (commands:prefix-number)]) "Moves N cells right." (%by-columns 'database/moving:next-cell n))
(commands:define-command (previous-cell [n (commands:prefix-number)]) "Moves N cells left." (%by-columns 'database/moving:previous-cell (- n)))

(define (%through who n)
  (%move! who n
    (lambda (g i k)
      (let* ([w (database/grid:column-count g)] [at (%clamp (fx+ (fx* i w) k n) (fx- (fx* w (database/grid:rows g)) 1))])
        (values (fxquotient at w) (fxremainder at w))))
    %no-row-text))

(commands:define-command (tab-forward [n (commands:prefix-number)]) "Moves N cells on, past a row's end to the next row." (%through 'database/moving:tab-forward n))
(commands:define-command (tab-backward [n (commands:prefix-number)]) "Moves N cells back, past a row's start to the row above." (%through 'database/moving:tab-backward (- n)))

(commands:define-command (first-cell) "Moves to the row's first cell." (%move! 'database/moving:first-cell 0 (lambda (g i k) (values i 0)) %no-cell-text))
(commands:define-command (last-cell) "Moves to the row's last cell." (%move! 'database/moving:last-cell 0 (lambda (g i k) (values i (fx- (database/grid:column-count g) 1))) %no-cell-text))

(define (%to-end! who last?)
  (let* ([g (%here who)] [t (database/grid:grid-table g)] [view (views:current)])
    (let-values ([(i k) (database/grid:point-cell g view)])
      ;; Rows on their way are the ones whose end is meant.
      (when (or (database/table:coming? t) (if last? (database/table:more-after? t) (database/table:more-before? t)))
        (database/going:needs-connection! t)
        (database/table:while-waiting t (if last? "Reading the last rows" "Reading the first rows")
          (lambda () (database/table:read! t (if last? 'last 'first) (database/table:coming-order t) (database/table:coming-terms t))))
        (when (database/going:shows? view g) (database/grid:go! g view 0 k))))
    (when (database/going:shows? view g) (%to-edge! g view who last?))))

(define (%to-edge! g view who last?)
  (views:with-view view
    (%move! who 0 (lambda (g i k) (values (if last? (fx- (database/grid:rows g) 1) 0) k)) %no-row-text)
    (when (database/grid:some-row? g) (views:place! view (views:point view) (if last? (views:edge end) (views:edge start))))))

(commands:define-command (first-row) "Goes to the first row, reading it when it is not among those read." (%to-end! 'database/moving:first-row #f))
(commands:define-command (last-row) "Goes to the last row, reading it from that end when it is not among those read." (%to-end! 'database/moving:last-row #t))

;; Scrolling by a page puts point at a row's start; the column is the
;; grid's to keep.
(define (%keeping-column who command)
  (let ([g (%here who)] [view (views:current)])
    (let-values ([(i k) (database/grid:point-cell g view)])
      (commands:run command)
      (let-values ([(j first) (database/grid:point-cell g view)]) (database/grid:go! g view j k)))))

(commands:define-command (page-down) "Scrolls down a page, keeping the column." (%keeping-column 'database/moving:page-down views:scroll-up))
(commands:define-command (page-up) "Scrolls up a page, keeping the column." (%keeping-column 'database/moving:page-up views:scroll-down))

;; In what is drawn over a cell, and past the last one, no cell says its
;; column.
(define (%clicked posn)
  (let* ([view (views:posn-view posn)] [p (views:posn-point posn)] [g (database/grid:in view)] [part (views:posn-part posn)])
    (if (and g p (database/grid:some-row? g))
        (let-values ([(i k) (database/grid:cell-at g p)]) (values g view i (or (and (string? part) (string->number part)) k)))
        (values #f view #f #f))))

(tables:define-table drag-keymap "What the pointer's moves run while the button that pressed on a cell is held.")

;; The client whose button is held, the view pressed in and an anchor at
;; the cell, or #f.
(define %drag #f)

(define (%start-drag! g view i k)
  (let ([client (web:current-client)])
    (when client
      (set! %drag (list client view (buffers:anchor (views:buffer view) (%start g i k))))
      (keys:push-keymap! client drag-keymap (lambda (found command) (eq? found drag-keymap))))))

(commands:define-command (drag-cells [event (keys:command-event)])
  "Makes the cells from the one pressed to the one the pointer is over the region."
  (let-values ([(g view i k) (%clicked (keys:event-start event))])
    (when (and g %drag (eq? (car %drag) (web:current-client)) (eq? (cadr %drag) view))
      (let-values ([(from) (buffers:anchor-position (caddr %drag))] [(to) (%start g i k)])
        (when (or (views:mark view) (not (fx= from to)))
          (database/grid:go! g view i k)
          (views:set-mark! view from))))))

(commands:define-command (select-cell [event (keys:command-event)])
  "Selects the view clicked and goes to the cell clicked, with Shift making a region up to it."
  (let-values ([(g view i k) (%clicked (keys:event-start event))])
    (layout:select! view)
    (when g
      (let ([from (or (views:mark view) (views:point view))])
        (database/grid:go! g view i k)
        (views:set-mark! view (and (keys:shift-translated?) from))
        (unless (keys:shift-translated?) (%start-drag! g view i k))))))

(commands:define-command (select-cells [event (keys:command-event)])
  "Makes the cells dragged over the region."
  (let-values ([(g view i k) (%clicked (keys:event-start event))] [(h other j l) (%clicked (keys:event-end event))])
    (when (and g (eq? g h))
      (database/grid:go! g view j l)
      (views:set-mark! view (%start g i k)))))

(define (turn-to-cell! event)
  (let-values ([(g view i k) (%clicked (keys:event-start event))])
    (layout:select! view)
    (when (and g (not (database/grid:in-rectangle? (database/grid:rectangle g view) i k)))
      (views:set-mark! view #f)
      (database/grid:go! g view i k))
    view))

(keys:bind! drag-keymap "<mouse-movement>" drag-cells)
