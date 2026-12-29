#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (buffers) (views) (layout)
        (database) (database waiting) (database changes) (database table) (database grid) (only (database catalogue) field-name)
        (database-test server) (database-test shop) (views-test settled))

(database-test/shop:make!)

(define page (test-browser:open (page-options [width 1200] [height 700] [color-scheme (color-scheme light)])))
(define (js text) (views-test/settled:evaluate page text))
(js views-test/settled:install-js)

(define v (layout:selected-view))
(database-test/shop:open! "pg" "orders")
(define (settle!) (database-test/shop:rest!) (views-test/settled:settle! page (views:id v)))
(settle!)

(js (string-append
      "(() => { window.shown = () => [...document.querySelectorAll('.database-row')].filter((r) => r.getBoundingClientRect().height);"
      " window.cellAt = (id, k) => shown().find((r) => r.querySelector('.database-cell').textContent.trim() === String(id))?.querySelector(`.database-cell[data-tuna-at$=\"part:${k}\"]`);"
      " window.centre = (e) => { const r = e.getBoundingClientRect(); return [Math.round(r.left + r.width / 2), Math.round(r.top + r.height / 2)]; };"
      " return true; })()"))

(define (place selector) (vector->list (js (format "centre(~a)" selector))))
(define (cell-place id name)
  (let* ([g (database-test/shop:grid)]
         [k (let loop ([k 0]) (if (string=? name (field-name (database/grid:field g k))) k (loop (+ k 1))))])
    (place (format "cellAt(~a, ~a)" id k))))

(define (mouse! type x y buttons count)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (list (cons "type" type) (cons "x" x) (cons "y" y) (cons "button" "left") (cons "buttons" buttons) (cons "clickCount" count))))))

(define (click! at)
  (let ([x (car at)] [y (cadr at)])
    (mouse! "mousePressed" x y 1 1)
    (mouse! "mouseReleased" x y 0 1)
    (settle!)))

(define (double-click! at)
  (click! at)
  (let ([x (car at)] [y (cadr at)])
    (mouse! "mousePressed" x y 1 2)
    (mouse! "mouseReleased" x y 0 2)
    (settle!)))

(define (press! keys) (test-browser:press! page keys) (settle!))
(define (type! text) (test-browser:type! page text) (settle!))

(define (waiting) (database/waiting:changes (cons "pg" #f)))
(define (wanted) (map change-wanted (waiting)))

(define (button text)
  (format "[...document.querySelectorAll('button')].find((b) => b.textContent.startsWith('~a') && b.getBoundingClientRect().height)" text))

(test "a double click opens the editor in the cell, what is typed goes there, and a click elsewhere keeps it"
  (double-click! (cell-place 1 "total"))
  (check-equal? "1.00" (js "document.querySelector('.database-cell[data-editing]').textContent.trim()"))
  (press! "C-a")
  (press! "C-k")
  (type! "42")
  (check-equal? "42" (js "document.querySelector('.database-cell[data-editing]').textContent.trim()"))
  (click! (cell-place 5 "note"))
  (check-equal? '((("total" . "42.00"))) (wanted))
  (check-equal? "M" (js "document.querySelector('.database-mark[data-change]').textContent.trim()"))
  (check (js "!document.querySelector('.database-cell[data-editing]')")))

(test "a click on the row below an editor keeps what was typed and nothing else, since nothing covers that row"
  (let ([before (cell-place 3 "note")])
    (double-click! before)
    (check-equal? before (cell-place 3 "note")))
  (check (js "!document.querySelector('.database-edit')"))
  (type! "kept")
  (let ([before (length (waiting))] [below (cell-place 4 "note")])
    (check (js (format "document.elementFromPoint(~a, ~a).closest('.database-cell') !== null" (car below) (cadr below))))
    (click! below)
    (check-equal? (+ before 1) (length (waiting)))
    (check-equal? '(("note" . "kept")) (change-wanted (car (reverse (waiting)))))
    (check (js "!document.querySelector('.database-cell[data-editing]')")))
  (click! (cell-place 3 "note"))
  (press! "u")
  (check-equal? 1 (length (waiting))))

(test "a click on a value of the list takes it, and the buttons in the bar set NULL"
  (double-click! (cell-place 2 "status"))
  (check (js "!!document.querySelector('.database-edit .database-pick')"))
  (click! (place "[...document.querySelectorAll('.database-edit [role=option], .database-edit .database-pick')].find((e) => e.textContent.trim() === 'paid')"))
  (check-equal? "paid" (cdr (assoc "status" (change-wanted (car (reverse (waiting)))))))
  (double-click! (cell-place 10 "note"))
  (click! (place (button "NULL")))
  (check-equal? '("note" . #f) (car (change-wanted (car (reverse (waiting)))))))

(test "Review opens Changes, whose buttons drop a change and apply the rest"
  (click! (place (button "Review")))
  (check (js "!!document.querySelector('.database-change-actions')"))
  (check-equal? 3 (length (waiting)))
  ;; The buttons of the section point is in are shown.
  (click! (place "[...document.querySelectorAll('.ui-section.current button')].find((b) => b.textContent.startsWith('Drop'))"))
  (check-equal? 2 (length (waiting)))
  (click! (place (button "Apply")))
  (test-runner:wait-until (lambda () (null? (waiting))))
  (settle!)
  (check (js "!document.querySelector('.database-page')")))
