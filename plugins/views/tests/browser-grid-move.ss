#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (haml) (buffers) (commands) (design-tokens) (keys) (layout) (tables) (views) (editing))

(define page (test-browser:open (page-options [width 800] [height 700])))

(define moved '())

(commands:define-command (note [event (keys:command-event)])
  "Notes the row of the cell the pointer moved to."
  (let-values ([(column row) (views:posn-cell (keys:event-start event))])
    (set! moved (cons row moved))))

(tables:define-table grid-keys)
(tables:define-table held-keys)
(keys:bind! held-keys "<mouse-movement>" note)
(keys:bind! held-keys "<drag-mouse-1>" keys:ignore)

(commands:define-command (hold)
  "Takes the pointer's moves while the button is held."
  (keys:push-keymap! (web:current-client) held-keys (lambda (found command) (eq? found held-keys))))

(keys:bind! grid-keys "<down-mouse-1>" hold)

;; No text is in the grid, so only the cell tells one place in it from another.
(define (draw-samples node view)
  (haml (:div ([id "grid"] [data-tuna-at (views:grid-mark grid-keys #f 1 8)] [style "inline-size: 100px; block-size: 160px"]))))

(buffers:define-kind samples (content atom) (draw draw-samples))

(define b (buffers:make (buffers:free-name "samples") "a\n\nb\n"))
(buffers:insert! b 2 (samples '()))
(layout:switch-to-buffer b)
(test-browser:wait-for-applied page)

(test "a move across a grid with no text is told each time it reaches another cell"
  (let* ([grid (test-browser:call (lambda () (car (page-query page "#grid"))))]
         [box (test-browser:call (lambda () (element-box grid)))]
         [at (lambda (row) (make-point (+ (rectangle-x box) 50) (+ (rectangle-y box) (* 20 row) 10)))])
    (test-browser:press-button! page grid)
    ;; The page tells at most one move every 32 ms, so each is waited for.
    (for-each (lambda (row)
                (test-browser:move-pointer! page (at row))
                (test-runner:wait-until (lambda () (and (pair? moved) (eqv? row (car moved))))))
      '(1 3 6))
    (test-browser:release-button! page)
    (check-equal? '(6 3 1) moved)))

(define (draw-held node view)
  (haml (:div ([style "position: relative"]) "held"
          (:div ([data-tuna-at (views:grid-mark grid-keys #f 1 1)] [style "position: absolute; inset: 0"])))))

(buffers:define-kind held (content atom) (text (lambda (node) "held\n")) (draw draw-held))

(define stack (buffers:make (buffers:free-name "stack") "a\n\n"))
(do ([i 0 (+ i 1)]) ((= i 3)) (buffers:insert! stack 2 (held '())))
(layout:switch-to-buffer stack)
(views:set-point! (layout:selected-view) 2)
(test-browser:wait-for-applied page)

(test "a node drawn with a grid over its words is still a place for the cursor"
  (test-browser:press! page "C-n")
  (test-runner:wait-until (lambda () (= 3 (views:point (layout:selected-view)))))
  (test-browser:press! page "C-n")
  (test-runner:wait-until (lambda () (= 4 (views:point (layout:selected-view))))))
