#!tuna
(import (tuna) (test) (database) (design-tokens-test css))

;; Every buffer is made of .line and .node, so the browser tries such a
;; rule at each change of any of them: one made page-down 4 ms slower in
;; every buffer.
(test "no rule asks of any buffer's lines or nodes what they hold"
  (check-equal? '()
    (filter (lambda (selector) (or (design-tokens-test/css:search selector ".line:has(" 0) (design-tokens-test/css:search selector ".node:has(" 0)))
      (map design-tokens-test/css:rule-selector (design-tokens-test/css:file-rules "database/database.css")))))
