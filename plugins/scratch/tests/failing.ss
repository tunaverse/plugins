#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (buffers) (document) (undo) (undo-log disk) (scratch) (scratch-test kept))

(define (text b) (document:text (buffers:document b)))

(define (type! b text)
  (buffers:replace! b 1 1 text)
  (test-user:settle))

(define (edits-of b) (scratch-test/kept:edits (scratch-test/kept:id-of (buffers:name b))))

(test "a scratch buffer whose files could not be written is reported once for each, and is kept whole once they can be"
  (let* ([b (scratch:make "failing")] [id (scratch-test/kept:id-of "failing")])
    (type! b "one ")
    (test-runner:wait-for-value 1 (lambda () (edits-of b)))
    (let* ([log (scratch-test/kept:file-of id ".log")] [folder (path-parent log)] [text-file (scratch-test/kept:file-of id ".txt")]
           [restore! (lambda () (chmod folder #o700) (when (file-exists? log) (chmod log #o600)))])
      (chmod log #o400)
      (chmod folder #o500)
      (guard (c [#t (restore!) (raise c)])
        (check-equal? 2
          (length (test-runner:reports-during
                    (lambda ()
                      (type! b "two ")
                      (type! b "three ")
                      (timers:sleep 2.5))
                    2)))
        (check-equal? 1 (edits-of b)))
      (restore!)
      (test-runner:wait-for-value 3 (lambda () (edits-of b)))
      (test-runner:wait-for-value (car (undo:history b))
        (lambda () (cadr (call-with-input-file text-file read)))))))

(test "a scratch buffer's log is not replaced while its text could not be"
  (let* ([b (scratch:make "apart")] [id (scratch-test/kept:id-of "apart")])
    (type! b "one ")
    (type! b "more ")
    (test-runner:wait-for-value 2 (lambda () (edits-of b)))
    (let* ([text-file (scratch-test/kept:file-of id ".txt")] [blocked (string-append text-file ".new")]
           [state (lambda () (cadr (call-with-input-file text-file read)))] [before (state)])
      (mkdir blocked)
      (test-runner:reports-during
        (lambda ()
          (undo:forget! b)
          (type! b "two "))
        1)
      (timers:sleep 0.5)
      (check-equal? (list 2 before) (list (edits-of b) (state)))
      (delete-directory blocked)
      (test-runner:wait-for-value (list 1 (car (undo:history b)))
        (lambda () (list (edits-of b) (state)))))))
