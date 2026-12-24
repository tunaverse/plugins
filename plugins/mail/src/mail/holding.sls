#!tuna
(plugin (mail holding))
(import (web))

;; What is read may pause more than once, so it is read in a task of its
;; own, which a quit of the command ends too.
(define (keys-while read)
  (unless (procedure? read) (assertion-violation 'mail/holding:keys-while "not a procedure" read))
  (let ([reading #f])
    (guard (c [(cancelled? c) (cancel-task reading 'quit) (raise c)])
      (web:suspend-holding-input
        (lambda (resume)
          (set! reading
            (spawn-task
              (lambda (restore)
                (resume (guard (c [(not (cancelled? c)) (lambda () (raise c))]) (let ([v (read)]) (lambda () v))))))))))))
