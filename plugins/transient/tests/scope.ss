#!tuna
(import (tuna) (test) (test-runner) (test-user) (commands) (keys) (transient) (transient-test))

(define seen '())

(define (see! what) (set! seen (cons (cons what (transient:scope)) seen)))

(define (take-seen!) (let ([all (reverse seen)]) (set! seen '()) all))

(define go-on #f)

(define (pause!) (suspend (lambda (resume) (set! go-on resume))))

(define (go-on!) (go-on void) (test-user:settle))

(transient:define-menu outer "A menu." (title (lambda () (format "Outer ~a" (transient:scope)))))

(transient:define-menu inner "Another menu." (title (lambda () (format "Inner ~a" (transient:scope)))))

(commands:define-command (show-outer) "Shows the outer menu for one." (transient:show! outer 'one))

(commands:define-command (show-inner) "Shows the inner menu for two." (transient:show! inner 'two))

(commands:define-command (look) "Notes the scope." (see! 'look))

(commands:define-command (wait) "Notes the scope before a pause and after it." (see! 'before) (pause!) (see! 'after))

(commands:define-command (fail) "Notes the scope and raises." (see! 'fail) (error 'fail "failed"))

(commands:define-command (show-another) "Shows the inner menu and notes the scope." (show-inner) (see! 'another))

(transient:add! outer #f
  (transient:command "l" "Look" look)
  (transient:staying-command "s" "Look, staying" look)
  (transient:command "w" "Wait" wait)
  (transient:command "f" "Fail" fail)
  (transient:command "i" "Inner" show-another)
  (transient:staying-command "a" "Inner, above" show-inner))

(transient:add! inner #f (transient:command "l" "Look" look))

(keys:bind! keys:global "C-c o" show-outer)
(keys:bind! keys:global "C-c i" show-inner)
(keys:bind! keys:global "C-c l" look)

(define (title) (let ([menu (transient-test:menu)]) (and menu (car menu))))

(test "a command chosen in a menu, by its key or a click, has the scope the menu was shown for, though the menu has closed; one run elsewhere has none"
  (test-user:press! "C-c o")
  (check-equal? "Outer one" (title))
  (test-user:press! "l")
  (check-equal? #f (title))
  (test-user:press! "C-c o")
  (transient-test:click-entry! "l")
  (test-user:press! "C-c l")
  (check-equal? '((look . one) (look . one) (look . #f)) (take-seen!)))

(test "it keeps its scope while it waits and another client opens a menu, which has its own, for the command chosen there too"
  (let ([other (test-user:open-client)])
    (test-user:press! "C-c o w")
    (test-user:press! other "C-c i")
    (check-equal? "Inner two" (title))
    (go-on!)
    (check-equal? "Inner two" (title))
    (test-user:press! other "l C-c l")
    (check-equal? '((before . one) (after . one) (look . two) (look . #f)) (take-seen!))))

(test "nothing of it is left after a command that raises or is cancelled"
  (check-equal? '("failed") (map cadr (test-runner:shown-reports-during (lambda () (test-user:press! "C-c o f C-c l")))))
  (check-equal? '((fail . one) (look . #f)) (take-seen!))
  (test-user:press! "C-c o w")
  (test-user:press! "C-g")
  (test-user:press! "C-c l")
  (check-equal? '((before . one) (look . #f)) (take-seen!)))

(test "a menu opened from another's command has its own scope, and the command that opened it still has that of its menu"
  (test-user:press! "C-c o i")
  (check-equal? "Inner two" (title))
  (test-user:press! "l")
  (check-equal? '((another . one) (look . two)) (take-seen!)))

(test "with a menu above another each has its own, also for a staying command"
  (test-user:press! "C-c o s a")
  (check-equal? "Inner two" (title))
  (test-user:press! "C-g")
  (check-equal? "Outer one" (title))
  (test-user:press! "s C-g")
  (check-equal? '((look . one) (look . one)) (take-seen!)))
