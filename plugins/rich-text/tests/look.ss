#!tuna
(import (tuna) (test) (design-tokens-test css))

(define rules (design-tokens-test/css:file-rules "rich-text/rich-text.css"))

(define (selects? r selector)
  (member selector (map design-tokens-test/css:trim (design-tokens-test/css:split (design-tokens-test/css:rule-selector r) #\,))))

;; The last rule that sets the property wins, as the cascade decides
;; between rules of equal specificity.
(define (declaration selector property)
  (fold-left (lambda (found r) (or (and (selects? r selector) (design-tokens-test/css:declaration r property)) found)) #f rules))

(test "every rule is in the layer defaults, and those for a pointer that hovers, and for one in a wide view, under that condition"
  (check-equal? '("defaults @media (hover: hover)" "defaults @media (hover: hover) @container (inline-size >= 30rem)" "defaults") (fold-left (lambda (acc r) (if (member (design-tokens-test/css:rule-layer r) acc) acc (cons (design-tokens-test/css:rule-layer r) acc)))
                                         '() rules)))

(test "headings are semibold, levels 1 to 3 larger than the prose"
  (check-equal? "var(--tuna-font-weight-semibold)" (declaration ".rich-text-heading" "font-weight"))
  (check-equal? '("calc(var(--tuna-font-size-prose) * 1.5)" "calc(var(--tuna-font-size-prose) * 1.25)" "calc(var(--tuna-font-size-prose) * 1.125)")
                (map (lambda (n) (declaration (format ".rich-text-heading[aria-level=\"~a\"]" n) "font-size")) '(1 2 3))))

(test "code, inline and in blocks, is in the code font, inline at the prose size and in blocks at the code size, on the code block background, falling back to the subtle surface"
  (check-equal? '("var(--tuna-font-code)" "var(--tuna-font-size-prose)" "var(--tuna-font-code)" "var(--tuna-font-size-code)")
                (list (declaration ".rich-text-code" "font-family") (declaration ".rich-text-code" "font-size")
                      (declaration ".rich-text-code-block" "font-family") (declaration ".rich-text-code-block" "font-size")))
  (check-equal? '("--rich-text-code-block-background" "--tuna-surface-subtle")
                (design-tokens-test/css:var-chain (declaration ".rich-text-code" "background")))
  (check-equal? '("--rich-text-code-block-radius" "--tuna-panel-radius")
                (design-tokens-test/css:var-chain (declaration ".rich-text-code-block" "border-radius")))
  (check-equal? "var(--tuna-text-muted)" (declaration ".rich-text-code-block::before" "color")))

(test "a quote's rule and a table's lines fall back to the border token; header cells are on the subtle surface"
  (check (member "--rich-text-quote-border" (map car (design-tokens-test/css:references (declaration ".rich-text-quote" "border-inline-start")))))
  (check (member "--rich-text-table-border" (map car (design-tokens-test/css:references (declaration ".rich-text-table-cell" "border")))))
  (check-equal? "var(--tuna-surface-subtle)" (declaration ".rich-text-table-cell[role=\"columnheader\"]" "background")))
