#!tuna
(import (tuna) (test) (test-browser) (cdp page) (commands) (keys) (options) (design-tokens)
        (completion) (completion-list) (faces-test))

(define page (test-browser:open))

(commands:define-command (read-word)
  "Read a word."
  (completion:read "Word: " (list (completion:source (candidates '#("alpha" "almond")))) #f))

(keys:bind! keys:global "C-c w" read-word)

(define (show-matches! style)
  (options:set! completion:styles (list style))
  (test-browser:press! page "C-c w")
  (test-browser:type! page "al")
  (faces-test:wait-for page ".ui-list-row[aria-current=true] .completion-match"))

(define (weight selector)
  (test-browser:call
    (lambda () (string->number (element-style (car (page-query page selector)) "font-weight")))))

(define selected-text ".ui-list-row[aria-current=true] .completion-text")
(define selected-match (string-append selected-text " .completion-match"))

(define (match-weights)
  (list (weight selected-match) (weight ".ui-list-row:not([aria-current=true]) .completion-match")))

(test "without a palette selection preserves the weight of plain and any-order matches"
  (show-matches! completion:prefix)
  (check-equal? '(600 600) (match-weights))
  (faces-test:quit-prompt! page)
  (show-matches! completion:any-order)
  (check-equal? '(700 700) (match-weights))
  (faces-test:quit-prompt! page))

(test "under Modus an any-order match stands out on the selected row even with bold off"
  (faces-test:set-case! page #t "")
  (show-matches! completion:any-order)
  (check (> (weight selected-match) (weight selected-text)))
  (check-equal? '(600 400) (match-weights))
  (faces-test:set-case! page #t ":root { --modus-bold-constructs: bold; }")
  (check-equal? '(700 700) (match-weights))
  (faces-test:quit-prompt! page))
