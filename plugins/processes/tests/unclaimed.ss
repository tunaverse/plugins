#!tuna
(import (tuna) (test) (test-runner) (timers) (processes) (processes-test holding) (processes-test held))

(define (new-home name init)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home init)
    home))

(define (errors-of file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    errors))

(define (contains? text part) (processes-test/holding:contains? text part))

(test "a held program its loaded plugin did not take back is reported, and stop-unclaimed ends it"
  (let ([home (new-home "restored" "held/restoring-init.ss")])
    (processes-test/held:passes "held/starting.ss" home)
    (check-equal? "! (start) processes: held programs that no plugin took back are kept: sleep 600; processes:stop-unclaimed ends them\n"
      (errors-of "held/restored.ss" home))))

(define (with-ended-program name procedure)
  (let ([home (new-home name "held/loaded-init.ss")])
    (processes-test/held:passes "held/ended.ss" home)
    (let ([pids (processes-test/holding:kept (processes-test/held:in-home home "ended-program"))])
      (processes-test/holding:keep! (processes-test/held:in-home home "gone") #t)
      (check (processes-test/holding:ended-within? (list (car pids)) 5))
      (procedure home (cadr pids)))))

(test "a holder whose program ended goes once its plugin asked for its programs and left it, how the program ended told"
  (with-ended-program "left"
    (lambda (home holder)
      (test-runner:make-home! home "held/asking-init.ss")
      (check (processes-test/holding:running? holder))
      (let ([errors (errors-of "held/reporting.ss" home)])
        (check (contains? errors "held programs that no plugin took back had ended: sh -c while"))
        (check (contains? errors "(exited with code 3)\n")))
      (check (processes-test/holding:ended-within? (list holder) 3)))))

(test "a holder whose program ended stays while its plugin is not loaded, never asked, comes from another source or failed to take its programs back, and is reported at each start"
  (with-ended-program "waiting"
    (lambda (home holder)
      (for-each
        (lambda (init+file)
          (test-runner:make-home! home (car init+file))
          (let ([errors (errors-of (cdr init+file) home)])
            (check (contains? errors "held programs that no plugin took back are kept: sh -c while"))
            (check (contains? errors "(exited with code 3); processes:stop-unclaimed ends them\n")))
          (check (processes-test/holding:running? holder)))
        '(("held/report-init.ss" . "held/reporting.ss") ("held/loaded-init.ss" . "held/reporting.ss")
          ("held/other-source-init.ss" . "held/reporting.ss") ("held/restoring-init.ss" . "held/failing.ss")))
      (test-runner:make-home! home "held/asking-init.ss")
      (errors-of "held/reporting.ss" home)
      (check (processes-test/holding:ended-within? (list holder) 3)))))

(test "a program whose holder was still starting as its Tuna was killed is its plugin's at the next start"
  (let ([home (new-home "starting" "held/init.ss")])
    (let-values ([(status errors) (test-runner:run-file "held/starting-slowly.ss" home)]) (check-equal? 137 status))
    (processes-test/held:passes "held/started.ss" home)))

(test "a program whose holder did not start in time never runs, and is not waited for again"
  (let* ([r (processes-test/holding:make-recorder)] [slow (processes-test/holding:slow-holders! 2)]
         [p (processes-test/holding:start r '("touch" "ran") 'wait)])
    (test-runner:wait-until (lambda () (processes-test/holding:starting? (processes:id p))))
    (let ([spec (processes-test/holding:spec-of (processes:id p))])
      (delete-file spec)
      (test-runner:reports-during (lambda () (check (condition? (processes-test/holding:wait-for-exit r)))))
      (timers:sleep 4)
      (check (not (file-exists? "ran")))
      ;; A Tuna killed before it started the holder leaves such a spec.
      (call-with-output-file spec (lambda (p) (put-string p "(")))
      (processes:run "touch" (list "-t" "202001010000" spec))
      (check-equal? '() (processes-test/holding:held-anywhere))
      (check (not (file-exists? spec))))))
