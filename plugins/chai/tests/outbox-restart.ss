#!tuna
(import (tuna) (test) (test-runner) (chai-test))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (chai))

;; Each file it runs would end as skipped, which run! takes for a failure.
(chai-test:skip-without-chai)

(define (in home name) (string-append (getenv "HOME") "/" home "/" name))

(define (run! home file)
  (let-values ([(status errors) (test-runner:run-file file (string-append (getenv "HOME") "/" home))])
    (check-equal? '(0 "") (list status errors))))

(define (leave-unanswered! home)
  (run! home "outbox/send.ss")
  (let ([pid (call-with-input-file (in home "chai.pid") read)])
    (when (file-exists? (format "/proc/~a" pid)) (chai-test:kill-chai-of! (in home "") pid))))

(test "a message that Chai had not answered is sent after a restart of Tuna, once Chai can start, and once"
  (leave-unanswered! "unanswered")
  (rename-file (in "unanswered" ".config/chai/init.ss") (in "unanswered" "init.ss.aside"))
  (run! "unanswered" "outbox/sent-later.ss"))

(test "one that Chai then refuses goes back to the prompt, with why"
  (leave-unanswered! "refused")
  (for-each (lambda (name) (let ([file (in "refused" (string-append ".local/share/chai/" name))]) (when (file-exists? file) (delete-file file))))
            '("sessions.db" "sessions.db-wal" "sessions.db-shm"))
  (run! "refused" "outbox/given-back.ss"))
