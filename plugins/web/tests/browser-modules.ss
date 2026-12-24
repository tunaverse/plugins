#!tuna
(import (tuna) (test) (test-browser) (test-user) (test-runner) (web) (tables))

(define (home-file path) (string-append (getenv "HOME") "/.config/tuna/" path))

(call-with-output-file (home-file "asker.js")
  (lambda (p)
    (put-string p "import { action } from \"datastar\";\nimport { report } from \"tuna\";\nimport { shared } from \"shared\";\n\n")
    (put-string p "action({ name: \"tunaShared\", apply: () => report({ type: \"shared\", value: shared }) });\n"))
  'replace)

(call-with-output-file (home-file "shared.js") (lambda (p) (put-string p "export const shared = 7;\n")) 'replace)

(define told '())

(tables:set! web:input-handlers "shared" (lambda (client item) (set! told (cons (cdr (assoc "value" item)) told))))
(tables:set! web:scripts 'asker "asker.js")
(tables:set! web:scripts 'shared "shared.js")
(test-runner:wait-for-batch)

(define page (test-browser:open))

(define (ask!)
  (set! told '())
  (web:call-page! (test-browser:client page) "tunaShared" 'null)
  (test-runner:wait-until (lambda () (pair? told)))
  told)

(test "a page module imports another module of web:scripts by its name"
  (check-equal? '(7) (ask!)))

(test "a script named as a module of the page's own is reported and left out"
  (check-equal? '((web:scripts "~s is the name of a module of the page's own" (tuna)))
                (map (lambda (c) (list (condition-who c) (condition-message c) (condition-irritants c)))
                     (test-runner:reports-during
                       (lambda ()
                         (tables:set! web:scripts 'tuna "shared.js")
                         (test-runner:wait-for-batch)))))
  (tables:remove! web:scripts 'tuna)
  (test-runner:wait-for-batch)
  (check-equal? '(7) (ask!)))
