#!tuna
(import (tuna) (test) (test-user) (modes) (buffers) (syntax-highlighting) (buffers-test) (syntax-highlighting-test)
        (syntax-highlighting-test marks))

(define (running? b) (syntax-highlighting:running? b))

(test "a buffer whose highlighter came in this batch has no running job until the batch ends, then has one"
  (let ([b (buffers:make "start.mk" "#a")])
    (modes:set-major-mode syntax-highlighting-test/marks:mode b)
    (check-equal? #f (running? b))
    (test-user:settle)
    (check-equal? #t (running? b))))

(test "advice on batch-ended added after syntax-highlighting's sees, once next returns, the job the batch started"
  (let* ([b (buffers:make "order.mk" "#a")] [seen '()]
         [note (lambda (next) (next) (set! seen (cons (running? b) seen)))])
    (advice-add! batch-ended note)
    (modes:set-major-mode syntax-highlighting-test/marks:mode b)
    (test-user:settle)
    (advice-remove! batch-ended note)
    (check-equal? #t (car (last-pair seen)))))

(test "a job that raised, a buffer whose highlighter went, and a killed buffer have no running job"
  (let ([r (syntax-highlighting-test:marked "raise.mk" "#r" syntax-highlighting-test/marks:raising)]
        [plain (syntax-highlighting-test:marked "plain.mk" "#p" syntax-highlighting-test/marks:mode)])
    (test-user:settle)
    (check-equal? '(#t #t) (map running? (list r plain)))
    (syntax-highlighting-test:reports-until 1 (lambda () (buffers:insert! r 3 "!")))
    (check-equal? #f (running? r))
    (modes:set-major-mode modes:fundamental plain)
    (test-user:settle)
    (check-equal? #f (running? plain))
    (modes:set-major-mode syntax-highlighting-test/marks:mode plain)
    (test-user:settle)
    (check-equal? #t (running? plain))
    (buffers:kill! plain)
    (test-user:settle)
    (check-equal? #f (running? plain))))

(test "anything but a buffer raises"
  (check-raises (buffers-test:raised-with? 'syntax-highlighting:running? "not a buffer" '(b))
                (syntax-highlighting:running? 'b)))
