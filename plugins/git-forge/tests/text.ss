#!tuna
(import (tuna) (test) (git-forge text))

(define (blocks text)
  (git-forge/text:blocks text "github.example" "octo/widget" (lambda (attributes label) label)))

(define (plain datum)
  (cond
    [(string? datum) datum]
    [(pair? datum) (apply string-append (map plain (cddr datum)))]
    [else ""]))

(define (words text) (apply string-append (map plain (blocks text))))

(test "an HTML comment is left out, and <!-- in code is not one"
  (check-equal? "Use <!-- to comment. IMPORTANT\n" (words "Use `<!--` to comment. IMPORTANT"))
  (check-equal? "<!-- fenced -->\n" (words "```\n<!-- fenced -->\n```"))
  (check-equal? "<!-- indented -->\n" (words "    <!-- indented -->"))
  (check-equal? "item\n<!-- in a list -->\n" (words "- item\n\n      <!-- in a list -->"))
  (check-equal? "a  b\n" (words "a <!-- hidden --> b"))
  (check-equal? "after\n" (words "<!--\n- one\n\n- two\n-->\nafter"))
  (check-equal? "then <!-- stays\n" (words "<!-- a ` in a comment -->\nthen `<!--` stays"))
  (check-equal? "a <!-- never closed\n" (words "a <!-- never closed"))
  (check-equal? "shown\n" (words "shown\n\n<!-- never closed\nhidden")))
