#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (commands) (keys) (views) (layout) (buffers) (editing) (minibuffer)
        (completion) (completion-list) (views-test settled) (views-test previews))

(define page (test-browser:open (page-options [width 700] [height 600]) views-test/previews:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(commands:define-command (read-word)
  "Reads one of four words."
  (completion:read "Word: " (list (completion:source (candidates '#("alpha" "apple" "banana" "cherry")))) #f))

(keys:bind! keys:global "C-c w" read-word)

(define (current) (evaluate "document.querySelector('[data-rows-for] .ui-list-row[aria-current=\"true\"]')?.textContent ?? null"))

(define (key! name) (evaluate (format "(document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key: ~s, code: ~s, bubbles: true, cancelable: true })), true)" name name)))

(test "Down and Up in a read's list select the match they go to at once, the one Tuna then selects"
  (test-browser:press! page "C-c w")
  (test-runner:wait-until (lambda () (equal? "alpha" (current))) current)
  (views-test/previews:delay! page 800)
  (let ([shown (let loop ([keys '("ArrowDown" "ArrowDown" "ArrowDown" "ArrowUp")] [acc '()])
                 (if (null? keys) (reverse acc) (begin (key! (car keys)) (loop (cdr keys) (cons (current) acc)))))])
    (check-equal? '("apple" "banana" "cherry" "banana") shown)
    (views-test/previews:wait-for-inputs! page (layout:selected-view))
    (views-test/previews:delay! page 0)
    (check-equal? "banana" (current))
    (test-browser:press! page "RET")))

(commands:define-command (read-grouped)
  "Reads one of three words in two groups."
  (completion:read "Grouped: "
    (list (completion:source (candidates '#("ant" "bee" "cat")) (group (lambda (text value) (if (string=? text "cat") "Mammals" "Insects"))))) #f))

(keys:bind! keys:global "C-c g" read-grouped)

(test "in a list with group headings, Down and Up pass over the headings at once"
  (test-browser:press! page "C-c g")
  (test-runner:wait-until (lambda () (equal? "ant" (current))) current)
  (check-equal? 2 (evaluate "document.querySelectorAll('[data-rows-for] .ui-list-heading').length"))
  (views-test/previews:delay! page 800)
  (key! "ArrowDown")
  (key! "ArrowDown")
  (check-equal? "cat" (current))
  (key! "ArrowUp")
  (check-equal? "bee" (current))
  (views-test/previews:wait-for-inputs! page (layout:selected-view))
  (views-test/previews:delay! page 0)
  (check-equal? "bee" (current))
  (test-browser:press! page "RET"))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
