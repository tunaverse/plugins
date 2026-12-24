#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (hooks) (views) (layout) (buffers) (document) (editing) (completion)
        (completion-popup) (views-test settled) (views-test previews) (completion-test sessions))

(define page (test-browser:open (page-options [width 700] [height 600]) views-test/previews:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (word-region)
  (let* ([v (views:current)] [b (views:buffer v)] [p (views:point v)] [s (editing:forward-word-position b p -1)])
    (and (< s p) (= (editing:forward-word-position b s 1) p)
         (completion:region s p (list (completion:source (candidates '#("alpha" "almond" "alpine"))))))))

(hooks:add! completion:find-region word-region)

(define b (buffers:make (buffers:free-name "words") "one\ntwo\nal\nfour\n"))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (selected) (completion-test/sessions:selected-text (completion-test/sessions:session)))

(define (current) (evaluate "document.querySelector('[data-rows-for] .ui-list-row[aria-current=\"true\"]')?.textContent ?? null"))

(define (key! name) (evaluate (format "(document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: ~s, code: ~s, bubbles: true, cancelable: true })), true)" name name)))

(test "Down and Up while a popup lists the completions at point select the one they go to at once, the one Tuna then selects, and the cursor stays"
  (let ([at (+ (document:line-start (buffers:document b) 3) 2)])
    (views:set-point! v at)
    (test-browser:wait-for-applied page)
    (test-browser:press! page "C-M-i")
    (test-runner:wait-until (lambda () (string? (evaluate "document.querySelector('[data-rows-for] .ui-list-row')?.textContent ?? null"))))
    (views-test/previews:delay! page 800)
    (let ([shown (let loop ([keys '("ArrowDown" "ArrowDown" "ArrowDown" "ArrowUp")] [acc '()])
                   (if (null? keys) (reverse acc) (begin (key! (car keys)) (loop (cdr keys) (cons (current) acc)))))])
      (check-equal? '("alpha" "almond" "alpine" "almond") shown)
      (views-test/previews:wait-for-inputs! page v)
      (views-test/previews:delay! page 0)
      (check-equal? (list "almond" "almond" at) (list (current) (selected) (views:point v))))
    (test-browser:press! page "C-g")))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
