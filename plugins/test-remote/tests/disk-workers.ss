#!tuna
(import (tuna) (test) (test-runner) (jobs) (test-remote))

(jobs:define-disk-worker (names-of name input emit)
  (may-run-late)
  (emit (list name input)))

(jobs:define-disk-worker (echo name input emit receive)
  (emit (receive)))

(jobs:define-disk-worker (counted name input emit)
  (import (only (chezscheme) iota))
  (for-each emit (iota input)))

(jobs:define-disk-worker (opened name input emit)
  (call-with-input-file name get-line))

(jobs:define-disk-worker (collected name input emit receive)
  (let loop () (emit (receive)) (loop)))

(define (finished worker path input)
  (let ([values '()])
    (suspend
      (lambda (resume)
        (jobs:start worker path input
          (lambda (v) (set! values (cons (list v (current-owner)) values)))
          (lambda (ended) (resume (lambda () (cons ended (reverse values))))))))))

(test "a disk worker on another computer is given the names of a path or of several"
  (check-equal? '("/src/a.c" 1) (jobs:call names-of (test-remote:there "/src/a.c") 1))
  (check-equal? '(("/a" "/b") 1) (jobs:call names-of (map test-remote:there '("/a" "/b")) 1)))

(test "its values come from there in order, as the owner that started it, then its end"
  (let ([me (current-owner)])
    (check-equal? (cons #f (map (lambda (i) (list i me)) (iota 200))) (finished counted (test-remote:there "/") 200))))

(test "it is sent values there, and a stop ends it"
  (let* ([told '()] [note! (lambda (v) (set! told (cons v told)))]
         [first (jobs:start echo (test-remote:there "/") #f note! note!)]
         [second (jobs:start echo (test-remote:there "/") #f note! note!)])
    (check-equal? '(#t "#<job echo>") (list (jobs:job? first) (format "~s" first)))
    (jobs:send! first 'hello)
    (test-runner:wait-until (lambda () (= 2 (length told))))
    (check-equal? '(#f hello) told)
    (jobs:stop! second)
    (test-runner:wait-until (lambda () (= 3 (length told))))
    (check-equal? 'stopped (car told))
    (jobs:send! second 'late)
    (jobs:stop! second)))

(test "a value ten seconds old is lost, which its sender hears, and so is what follows it until jobs:go-on!; one that may be dropped goes alone, and one sent once the job has ended is lost too, on another computer"
  (let* ([taken '()] [lost '()] [ended #f] [job (jobs:start collected (test-remote:there "/") #f (lambda (v) (set! taken (append taken (list v)))) (lambda (e) (set! ended #t)))])
    (define (send! name age) (jobs:send-in-time! job name age (lambda (how) (set! lost (append lost (list (cons name how)))))))
    (send! 'a 9)
    (jobs:send-or-drop! job 'b 10)
    (send! 'c 0)
    (send! 'd 10)
    (send! 'e 0)
    (jobs:send-or-drop! job 'f 0)
    (jobs:send! job 'g)
    (jobs:go-on! job)
    (send! 'h 0)
    (test-runner:wait-until (lambda () (memq 'h taken)))
    (jobs:stop! job)
    (check-equal? '((a c f g h) ((d . not-done) (e . not-done))) (list taken lost))
    (test-runner:wait-until (lambda () ended))
    (send! 'i 0)
    (test-runner:wait-until (lambda () (= 3 (length lost))))
    (check-equal? '(i . not-done) (car (reverse lost)))))

(test "what it raises there is reported and raised again in the task that waits"
  (let* ([caught #f]
         [reports (test-runner:reports-during
                    (lambda ()
                      (guard (c [(i/o-file-does-not-exist-error? c) (set! caught c)])
                        (jobs:call opened (test-remote:there "/no/such") #f))))])
    (check-equal? (list caught) reports)
    (check-equal? "on test:self: failed for ~a: ~(~a~)" (condition-message caught))
    (check-equal? "/no/such" (car (condition-irritants caught)))))
