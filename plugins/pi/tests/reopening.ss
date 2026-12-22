(import (tuna) (test) (test-runner) (processes) (pi-test reopening) (processes-test holding))

(define (new-home name)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home "restart/init.ss")
    home))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (killed file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 137 status)))

(define (home-with-held-pi name)
  (let ([home (new-home name)])
    (passes "restart/first.ss" home)
    home))

(define unclaimed "! (start) processes: held programs that no plugin took back are kept: pi --mode rpc --session-id kept-session; processes:stop-unclaimed ends them\n")

(define (passes-reporting file home)
  (test-runner:make-home! home "restart/unnamed-init.ss")
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? unclaimed errors)))

(test "a Tuna that quits before its chats have their Pis back leaves them as it read them, and the next takes the Pis back"
  (let ([home (home-with-held-pi "quit")])
    (pi-test/reopening:with-stopped-holder home (lambda () (passes "restart/leaving.ss" home)))
    (passes "restart/second.ss" home)))

(test "so does a Tuna killed after another chat's start saved them"
  (let ([home (home-with-held-pi "killed")])
    (pi-test/reopening:with-stopped-holder home (lambda () (killed "restart/leaving-killed.ss" home)))
    (passes "restart/second.ss" home)))

(test "a question answered before Tuna was killed is not asked again"
  (let ([home (new-home "answered")])
    (killed "restart/answered-killed.ss" home)
    (passes "restart/answered.ss" home)))

(test "a chat stopped while it reopens leaves no Pi behind"
  (let ([home (home-with-held-pi "closed")])
    (pi-test/reopening:with-stopped-holder home (lambda () (passes "restart/closing.ss" home)))))

(test "a holder that does not answer may still have Pi"
  (let ([home (home-with-held-pi "unanswered")])
    (pi-test/reopening:with-stopped-holder home (lambda () (passes "restart/unanswered.ss" home)))))

(test "stop-unclaimed leaves the Pi of a chat that could not reach it at the start, though its holder answers since"
  (let ([home (home-with-held-pi "answering-late")])
    (pi-test/reopening:with-stopped-holder home
      (lambda ()
        (check-equal? '(0 "! ask:message: No unclaimed held programs\n")
          (let-values ([(status errors) (test-runner:run-file "restart/answering-late.ss" home)]) (list status errors)))))))

(test "a restart is refused while a Pi taken back has yet to say whether it works"
  (let ([home (new-home "unsettled")])
    (passes "restart/idle.ss" home)
    (test-runner:make-home! home "restart/silent-init.ss")
    (passes "restart/unsettled.ss" home)))

(test "a chat whose Pi's holder was still starting as its Tuna ended gets that Pi, and no second one"
  (for-each
    (lambda (run-first name)
      (let ([home (new-home name)])
        (run-first (format "restart/~a.ss" name) home)
        (passes "restart/started.ss" home)
        (check-equal? 1 (length (pi-test/reopening:started-pids home)))))
    (list passes killed) '("starting-quit" "starting-killed")))

(test "a held Pi that no saved chat names is reported, and a chat on its session takes it back"
  (let ([home (home-with-held-pi "unnamed")])
    (delete-file (pi-test/reopening:saved-file home))
    (passes-reporting "restart/unnamed.ss" home)))
