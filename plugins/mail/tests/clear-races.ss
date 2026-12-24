#!tuna
(import (tuna) (test) (test-runner) (mail-test maildir))

(mail-test/maildir:require-programs! '("notmuch"))

(define (run! file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (unless (eqv? status 137) (check-equal? "" errors))
    status))

(test "when Tuna is killed between a move and its index, M-x mail puts the inbox right"
  (let ([home (mail-test/maildir:home "killed")])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (check-equal? 137 (run! "clearing/killed.ss" home))
    (check-equal? 0 (run! "clearing/after.ss" home))))

(test "two Tunas that move one mailbox at once lose nothing, nor do their undos"
  (let ([home (mail-test/maildir:home "shared")])
    (mail-test/maildir:run! "mkdir" "-p" home)
    (check-equal? 0 (run! "clearing/mailbox.ss" home))
    (let* ([archiving (spawn-task (lambda (restore) (run! "clearing/archiving.ss" home)))]
           [deleting (spawn-task (lambda (restore) (run! "clearing/deleting.ss" home)))])
      (for-each
        (lambda (task) (let-values ([(how results) (join-task task)]) (check-equal? '(returned (0)) (list how results))))
        (list archiving deleting)))))
