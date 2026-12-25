#!tuna
(import (tuna) (test) (test-runner) (timers) (processes) (processes-test holding))

(define ids (processes-test/holding:kept "flood-programs"))

(define (status-of id)
  (let ([found (find (lambda (h) (string=? (processes:held-id h) id)) (processes-test/holding:held))])
    (and found (processes:held-status found))))

(define (written file) (and (file-exists? file) (call-with-input-file file read)))

(test "with no Tuna attached, a program in wait mode waits once it has written 64 MB and loses nothing, and one in drop mode ends past processes:log-size, having lost its oldest output; each reports its exit once reattached"
  (test-runner:wait-until (lambda () (and (eqv? 67 (written "waiting-written")) (equal? '(#f 0) (map status-of ids)))))
  (let ([count 0] [size 0] [unread #f] [ended #f] [dropped (processes-test/holding:make-recorder)])
    (letrec ([p (processes:reattach (car ids)
                  (lambda (bytes end)
                    (unless (eof-object? bytes)
                      (unless unread (set! unread (+ (processes:unread-size p) (bytevector-length bytes))))
                      (set! count (+ count (bytevector-length bytes)))
                      (set! size end)))
                  (lambda (status) (set! ended (list status (processes:unread-size p)))))])
      (test-runner:wait-until (lambda () ended))
      (check-equal? '((0 0) 100000006 100000006) (list ended count size))
      (check (<= 66000000 unread (+ 67108864 65536))))
    (processes-test/holding:reattach dropped (cadr ids))
    (check-equal? 0 (processes-test/holding:wait-for-exit dropped))
    (check (> (car (processes-test/holding:starts dropped)) 0))
    (check (< (string-length (processes-test/holding:text dropped)) 1000000))
    (check-equal? 1000006 (processes-test/holding:end dropped))
    (let ([text (processes-test/holding:text dropped)])
      (check-equal? "a\ndone\n" (substring text (- (string-length text) 7) (string-length text))))))
