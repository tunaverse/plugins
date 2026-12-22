(import (tuna) (test) (test-runner) (pi-test reopening) (processes-test holding))

(define (new-home name init)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home init)
    home))

(define (run file home)
  (let-values ([(status errors) (test-runner:run-file file home)]) (cons status errors)))

(test "a Tuna that exits before a restart's new Pi answers ends the new Pi, and the next takes the old one back"
  (let ([home (new-home "answering" "restart/init.ss")])
    (check-equal? '(0 . "") (run "restart/restarting.ss" home))
    (let ([pids (pi-test/reopening:started-pids home)])
      (check-equal? 2 (length pids))
      (check (processes-test/holding:ended-within? (cdr pids) 5)))
    (check-equal? '(0 . "! ask:message: No unclaimed held programs\n") (run "restart/not-restarted.ss" home))))

(test "so does one that exits while the new Pi's holder still starts"
  (let ([home (new-home "starting" "restart/init.ss")])
    (check-equal? '(0 . "") (run "restart/restarting-at-once.ss" home))
    (check (processes-test/holding:ended-within? (cdr (pi-test/reopening:started-pids home)) 5))
    (check-equal? '(0 . "! ask:message: No unclaimed held programs\n") (run "restart/not-restarted.ss" home))))

(define (after-kill name file)
  (let ([home (new-home name "restart/unnamed-init.ss")])
    (check-equal? 137 (car (run "restart/restarting-killed.ss" home)))
    (check-equal? '(0 . "! (start) processes: held programs that no plugin took back are kept: pi --mode rpc --session-id kept-session; processes:stop-unclaimed ends them\n")
      (run file home))))

(test "a Tuna killed before a restart's new Pi answers leaves the old Pi to the chat, and the new one to be reported"
  (after-kill "killed" "restart/left-over.ss"))

(test "a restart starts no Pi beside one still held on the session"
  (after-kill "left-running" "restart/left-running.ss"))
