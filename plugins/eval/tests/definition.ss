#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-user) (echo-area) (views) (files) (chez-scheme) (auto-mode) (eval) (eval-test))

(define (message) (echo-area:current-message))

(define code (eval-test:scheme-buffer! "code.ss" "(define (f x)\n  (* x 2))\n\n(f 5)\n"))

(test "C-M-x evaluates the top-level form point is in or before, and leaves point there"
  (eval-test:at! code "(* x" 1)
  (let ([point (views:point (eval-test:view))])
    (test-user:press! "C-M-x")
    (check-equal? (list "f" point) (list (message) (views:point (eval-test:view)))))
  (eval-test:at! code "\n\n(f 5" 1)
  (test-user:press! "C-M-x")
  (check-equal? "10" (message)))

(test "with no form there is nothing to evaluate"
  (eval-test:scheme-buffer! "empty.ss" "\n")
  (check-equal? '((eval:definition "no form at point")) (eval-test:reports-during (lambda () (test-user:press! "C-M-x")))))

(eval-test:write-file! ".config/tuna/lib/tally.sls"
  "#!tuna\n(plugin tally)\n(define %total (box 0))\n(define (add! n)\n  (set-box! %total (+ (unbox %total) n))\n  (unbox %total))\n")
(import (tally))

(test "in a plugin's file C-M-x redefines the procedure in the plugin, whose state stays"
  (check-equal? 2 (tally:add! 2))
  (let ([buffer (eval-test:show! (files:visit (eval-test:home-path ".config/tuna/lib/tally.sls")))])
    (eval-test:replace! buffer "(+ (unbox %total) n)" "(* (unbox %total) n)")
    (eval-test:at! buffer "(* (unbox" 3)
    (test-user:press! "C-M-x")
    (check-equal? '("add!" 6) (list (message) (tally:add! 3)))))

(test "a failure in a use-plugin line's config stays shown, with no value to show after it"
  (let ([line (eval-test:scheme-buffer! "line.ss" "(use-plugin tally (config (car '()) (tally:add! 1)))\n")])
    (eval-test:at! line "(config" 0)
    (check-equal? "() is not a pair"
      (let ([shown #f])
        (eval-test:reports-during (lambda () (set! shown (eval-test:after-message (lambda () (test-user:press! "C-M-x"))))))
        shown))))
