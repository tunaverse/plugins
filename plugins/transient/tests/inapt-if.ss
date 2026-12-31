#!tuna
(import (tuna) (test) (test-user) (test-runner) (commands) (keys) (hooks) (options) (ask) (transient) (transient-test))

(define log '())

(define reason "it is closed")

(commands:define-command (note) "Notes that it ran." (set! log (cons 'ran log)))

(transient:define-menu m "A menu.")

(commands:define-command (show-m) "Shows m." (transient:show! m))

(keys:bind! keys:global "C-c t" show-m)

(define said '())

(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(test-user:show! "|one\ntwo\n")

(transient:add! m "Actions"
  (transient:inapt-if (lambda () reason) (transient:command "a" "Apply" note)))

(define (reason-drawn)
  (map test-user:element-text (test-user:elements (test-user:screen) "transient-reason")))

(test "an entry made with transient:inapt-if stays in the menu with its reason, and its key says the reason and runs nothing"
  (test-user:press! "C-c t")
  (check-equal? '("it is closed") (reason-drawn))
  (test-user:press! "a")
  (check-equal? '("it is closed") said)
  (check-equal? '() log)
  (test-user:press! "C-g"))

(test "while its predicate gives no reason, it runs"
  (set! reason #f)
  (test-user:press! "C-c t")
  (check-equal? '() (reason-drawn))
  (test-user:press! "a")
  (check-equal? '(ran) log))

(test "while its predicate fails it runs nothing, and the failure is reported"
  (set! log '())
  (check-equal? 1
    (length
      (test-runner:reports-during
        (lambda ()
          (transient:add! m "Actions"
            (transient:inapt-if (lambda () (car '())) (transient:command "b" "Break" note)))
          (test-user:press! "C-c t")
          (test-user:press! "b")
          (test-user:press! "C-g")))))
  (check-equal? '() log))

(test "transient:inapt-if checks its arguments"
  (check-raises assertion-violation? (transient:inapt-if "closed" (transient:command "a" "Apply" note)))
  (check-raises assertion-violation? (transient:inapt-if (lambda () #f) "a")))
