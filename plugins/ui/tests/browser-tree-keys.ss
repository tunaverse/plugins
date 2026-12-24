#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (layout) (views) (editing) (ui) (ui-test forest) (views-test settled) (views-test previews))

(define page (test-browser:open (page-options [width 900] [height 500]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define f (ui-test/forest:grow '(#f "a" (open . "b") (closed . "c") "d") '("b" "b1" "b2") '("c" "c1")))
(define b (ui-test/forest:plant! f "*keys*"))
(define v (layout:selected-view))

(define (reset!)
  (ui-test/forest:go! "a")
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id v)))

(define (current)
  (vector->list (views-test/settled:evaluate page "[...document.querySelectorAll('.ui-tree-row[aria-current]')].map((r) => r.querySelector('.ui-tree-label').textContent)")))

(define (key! name)
  (views-test/settled:evaluate page (format "window.__keys(~a, [~s], 0).then(() => true)" (views:id v) name)))

(test "Down, Up, n and p move point from row to row of a tree at once, over open and closed branches, where Tuna puts it"
  (views-test/previews:check-cursors! page v reset! '("<down>" "n" "<down>" "n" "<down>" "<up>" "p" "<up>" "p" "<up>")))

(test "the row at point is the one filled at once, and the only one"
  (reset!)
  (views-test/previews:delay! page 800)
  (let ([seen (let loop ([keys '("ArrowDown" "ArrowDown" "ArrowDown" "n" "ArrowUp")] [acc '()])
                (if (null? keys) (reverse acc) (begin (key! (car keys)) (loop (cdr keys) (cons (current) acc)))))])
    (check-equal? '(("b") ("b1") ("b2") ("c") ("b2")) seen)
    (views-test/previews:wait-for-inputs! page v)
    (views-test/previews:delay! page 0)
    (check-equal? '(("b2") "b2") (list (current) (ui-test/forest:at)))))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
