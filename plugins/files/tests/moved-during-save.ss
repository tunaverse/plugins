#!tuna
(import (tuna) (test) (test-runner) (jobs) (buffers) (files) (files-test))

;; Each write by the path it is for: held ones have written, and their
;; answers wait; lost ones never run.
(define held '())
(define lost '())
(define answers '())
(define written '())

(define (hold-write start worker . arguments)
  (if (and (= 4 (length arguments)) (pair? (cadr arguments)) (bytevector? (car (cadr arguments))))
      (let-values ([(path input on-result on-end) (apply values arguments)])
        (define (later answer) (lambda (v) (set! answers (append answers (list (lambda () (answer v)))))))
        (set! written (append written (list (path-last path))))
        (cond
          [(member (path-last path) lost) #f]
          [(member (path-last path) held) (start worker path input (later on-result) (later on-end))]
          [else (start worker path input on-result on-end)]))
      (apply start worker arguments)))

(define (release!) (let ([all answers]) (set! answers '()) (set! held '()) (for-each (lambda (answer) (answer)) all)))

(define (saving b text)
  (buffers:replace! b 1 1 text)
  (let ([task (spawn-task (lambda (restore) (files:save-buffer b)))])
    (test-runner:wait-until (lambda () (= 2 (length answers))))
    task))

(define (state b) (list (path-last (files:path b)) (buffers:modified? b)))

(define (done? task) (eq? 'done (task-state task)))

(advice-add! jobs:start hold-write)

(test "a buffer is written to another file while a save to its first still waits, and that save's end says nothing of the other file"
  (files-test:write-text! "~/a.txt" "a\n")
  (let ([b (files:visit "~/a.txt")])
    (set! held '("a.txt"))
    (let ([first (saving b "one ")])
      (test-runner:join (spawn-task (lambda (restore) (files:write-file "~/b.txt" b))))
      (check-equal? '(("b.txt" #f) "one a\n") (list (state b) (files-test:read-text "~/b.txt")))
      (buffers:replace! b 1 1 "two ")
      (files-test:take-said!)
      (release!)
      (test-runner:join first)
      (check-equal? '(("b.txt" #t) () "one a\n") (list (state b) (files-test:take-said!) (files-test:read-text "~/a.txt"))))))

(test "a write to another file that never came about leaves the buffer modified when the first save ends"
  (files-test:write-text! "~/c.txt" "c\n")
  (let ([b (files:visit "~/c.txt")])
    (set! held '("c.txt"))
    (set! lost '("rescued.txt"))
    (let ([first (saving b "one ")] [writing (spawn-task (lambda (restore) (files:write-file "~/rescued.txt" b)))])
      (test-runner:wait-until (lambda () (member "rescued.txt" written)))
      (cancel-task writing 'quit)
      (release!)
      (test-runner:join first)
      (check-equal? '(("rescued.txt" #t) #f) (list (state b) (files-test:exists? "~/rescued.txt"))))))

(test "a write back to the first file waits for the save still writing it"
  (files-test:write-text! "~/d.txt" "d\n")
  (let ([b (files:visit "~/d.txt")])
    (set! held '("d.txt"))
    (let ([first (saving b "one ")])
      (test-runner:join (spawn-task (lambda (restore) (files:write-file "~/e.txt" b))))
      (buffers:replace! b 1 1 "two ")
      (set! written '())
      (let ([back (spawn-task (lambda (restore) (files:write-file "~/d.txt" b)))])
        (test-runner:wait-until (lambda () (equal? '("d.txt" #t) (state b))))
        (test-runner:wait-for-batch)
        (check-equal? '(() #f) (list written (done? back)))
        (release!)
        (test-runner:join first)
        (test-runner:join back)
        (check-equal? '(("d.txt" #f) "two one d\n") (list (state b) (files-test:read-text "~/d.txt")))))))

(advice-remove! jobs:start hold-write)
