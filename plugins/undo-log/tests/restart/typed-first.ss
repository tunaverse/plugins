#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (files) (hooks) (undo) (undo-log-test session)
        (undo-log-test logs))

(define path (undo-log-test/session:home-path "e.txt"))
(undo-log-test/logs:write-text! path "echo\n")
(define b (files:visit path))
(define (type! text) (buffers:replace! b 1 1 text))
(define (state) (list (document:text (buffers:document b)) (buffers:modified? b)))
(define (type-two! b) (spawn-task (lambda (restore) (type! "two "))))

(type! "one ")
(test-user:settle)
(hooks:add! files:write-begins type-two!)
(files:save-buffer b)
(hooks:remove! files:write-begins type-two!)
(test-user:settle)

(test "undo to the text a save wrote leaves the buffer unmodified, though a key came while it was written"
  (check-equal? "one echo\n" (undo-log-test/logs:read-text path))
  (check-equal? '("two one echo\n" #t) (state))
  (let ([typed (car (undo:history b))])
    (undo:go-to! b (cadr (undo:history b)))
    (check-equal? '("one echo\n" #f) (state))
    (undo:go-to! b typed)
    (check-equal? '("two one echo\n" #t) (state))))

(type! "three ")
(test-user:settle)
(test-runner:wait-until
  (lambda ()
    (exists (lambda (r) (and (eq? (car r) 'group) (exists (lambda (e) (equal? (vector-ref e 2) '("three "))) (list-tail r 6))))
            (undo-log-test/logs:records path))))
((foreign-procedure "kill" (int int) int) ((foreign-procedure "getpid" () int)) 9)
