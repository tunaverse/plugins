#!tuna
(import (tuna) (test) (test-user) (web) (commands) (keys) (buffers) (layout) (views))

(define left #f)
(define resume #f)

(define (count-down ended)
  (ended)
  (when left
    (set! left (- left 1))
    (when (< left 0)
      (set! left #f)
      (spawn-task (lambda (restore) (resume void))))))

(commands:define-command (show-later)
  "Waits as a command that finds a project does, then pauses for a batch, as a read may before its prompt shows, and shows a buffer."
  (web:holding-input 'show-later (lambda () (suspend (lambda (r) (set! resume r)))))
  (suspend (lambda (r) (r void)))
  (layout:switch-to-buffer (buffers:make (buffers:free-name "found") "the prompt\n")))

(keys:bind! keys:global "C-c s" show-later)

(define blank (buffers:make "blank" "\n"))

(define (shown) (test-user:element-text (car (test-user:elements (test-user:screen) "layout-page-screen"))))

(define (contains? s part)
  (let ([n (string-length part)])
    (exists (lambda (i) (string=? part (substring s i (+ i n)))) (iota (max 0 (- (string-length s) n -1))))))

(test "a key's press returns once the screen shows what its command did after a wait, in whichever batch the wait ended"
  (advice-add! batch-ended count-down)
  (check-equal? '()
    (filter
      (lambda (batches)
        (layout:switch-to-buffer blank)
        (test-user:settle)
        (test-user:press! "C-c")
        (set! resume #f)
        (set! left batches)
        (test-user:press! "s")
        (not (contains? (shown) "the prompt")))
      (map (lambda (i) (+ i 1)) (iota 12))))
  (advice-remove! batch-ended count-down))
