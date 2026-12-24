#!tuna
(import (tuna) (test) (test-runner) (timers) (jobs) (tables) (processes) (processes-test recorder) (test-remote))

;; A computer whose jobs say what the test gives them to say, once the
;; program they start has joined and written "one".
(define sayings '())

(tables:set! jobs:computers "hostile"
  (lambda (name job on-value on-end)
    (let ([over? #f])
      (define (say v) (spawn-task (lambda (restore) (unless over? (on-value v)))))
      (unless (vector-ref job 4)
        (say (vector 'joined "a-boot" 100 0 '("true") #f))
        (say (vector 'output 0 (string->utf8 "one")))
        (for-each say sayings))
      (values (lambda (v) (void)) (lambda () (set! over? #t) (spawn-task (lambda (restore) (on-end 'stopped))))))))

(define huge (expt 10 10000000))

;; The milliseconds this thread has worked, since on a busy computer it may
;; wait for longer than a refusal may take.
(define (worked) (let ([t (current-time 'time-thread)]) (+ (* 1000. (time-second t)) (/ (time-nanosecond t) 1e6))))

(define lost "on hostile:box: what it says of the program makes no sense")

(define (start folder r)
  (processes:start "sh" '("-c" "echo one; sleep 1; echo two") (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r)
    (processes:options [directory folder] [held (processes:held-mode drop)])))

(test "a number that is huge, goes back or is none, and what has no such form, is refused at once as an exit, an offset or a program's id, and another program goes on"
  (let ([other (processes-test/recorder:make)] [nothing (string->utf8 "")])
    (start (test-remote:there "/tmp/") other)
    (for-each
      (lambda (saying)
        (set! sayings (list saying))
        (let ([r (processes-test/recorder:make)] [from (worked)])
          (test-runner:reports-during
            (lambda ()
              (let ([p (start "/hostile:box:/src/" r)])
                (processes-test/recorder:wait-for-exit r)
                (check (< (- (worked) from) 100))
                (check-equal? (list lost "was lost from sight") (list (condition-message (processes:status p)) (processes:status-text (processes:status p)))))))
          (check-equal? '(output "one" 3) (car (processes-test/recorder:events r)))))
      (list
        (vector 'exit huge) (vector 'exit 1000) (vector 'exit '(1 2)) (vector 'exit "0") (vector 'exit) (vector 'exit '#(failed x "y"))
        (vector 'output huge nothing) (vector 'output 2 nothing) (vector 'output -1 nothing) (vector 'output '(3) nothing) (vector 'output 3.0 nothing)
        (vector 'output (expt 2 58) nothing) (vector 'output 3 "text") (vector 'output 3 (make-bytevector 100000 65))
        (vector 'joined "a-boot" huge 0 '("true") #f) (vector 'joined "a-boot" 100 '(0) '("true") #f) (vector 'joined "a-boot" 100 0 huge #f)
        (vector 'errors 0 nothing) (vector huge) (vector 'other) (vector) 'word '(a list) huge))
    (check-equal? '(output "one\ntwo\n" 8) (car (processes-test/recorder:wait-for-exit other)))))

(test "a program run to its end by such a computer raises"
  (tables:set! jobs:computers "hostile"
    (lambda (name job on-value on-end)
      (spawn-task (lambda (restore) (on-value (car sayings))))
      (values (lambda (v) (void)) void)))
  (for-each
    (lambda (saying)
      (set! sayings (list saying))
      (check-equal? lost (guard (c [#t (condition-message c)]) (processes:run "true" '() #f (processes:options [directory "/hostile:box:/"])))))
    (list (vector 'result huge (bytevector) (bytevector)) (vector 'result 0 "text" (bytevector)) (vector 'result 0 (bytevector)) 'word (vector))))

;; A computer that no login reaches until the test says so.
(define refused? #t)
(define joins '())
(tables:set! jobs:computer-states "shut" (lambda (name) (and refused? "box refused")))
(tables:set! jobs:computers "shut"
  (lambda (name job on-value on-end)
    (let ([input (vector-ref job 3)] [late? (vector-ref job 4)])
      (define (say v) (spawn-task (lambda (restore) (on-value v))))
      (cond
        [refused?
         (when late? (set! joins (cons input joins)))
         (spawn-task (lambda (restore) (on-end (condition (jobs:make-unanswered) (make-message-condition "not connected")))))]
        [(and late? (vector? input))
         (set! joins (cons input joins))
         (say (vector 'joined "a-boot" 100 0 '("true") #f))
         (say (vector 'output 0 (string->utf8 "one")))
         (say (vector 'exit 7))
         (say (vector 'closed))]
        [else (spawn-task (lambda (restore) (on-end #f)))])
      (values (lambda (v) (void)) void))))

(test "a program whose computer cannot be reached is neither ended nor given up: it is asked about once that can be, at a reattach and after a start"
  (let ([id "/shut:box:/0123456789abcdef"] [r (processes-test/recorder:make)] [started (processes-test/recorder:make)] [taken #f])
    (test-runner:reports-during
      (lambda ()
        (spawn-task (lambda (restore) (set! taken (processes:reattach id (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r)))))
        (let ([p (start "/shut:box:/src/" started)])
          (test-runner:wait-until (lambda () (= 3 (length (filter vector? joins)))))
          (timers:sleep 6)
          (check-equal? '(3 #f #f) (list (length (filter vector? joins)) taken (processes:status p)))
          (set! refused? #f)
          (check-equal? '(exit 7) (car (reverse (processes-test/recorder:wait-for-exit r))))
          (check-equal? id (processes:id taken))
          (check-equal? '((output "one" 3) (eof 3) (exit 7)) (processes-test/recorder:wait-for-exit started)))))))

(test "a program that an older Tuna started is told of as that, and not as ended"
  (tables:set! jobs:computers "older"
    (lambda (name job on-value on-end)
      (spawn-task (lambda (restore) (on-value (vector 'older))))
      (values (lambda (v) (void)) void)))
  (let ([c (guard (c [#t c]) (processes:reattach "/older:box:/0123456789abcdef" (lambda (bytes end) (void)) (lambda (status) (void))))])
    (check-equal? "on older:box: the program was started by an older Tuna and goes on; processes:stop-held ends it" (condition-message c))
    (check-equal? #f (processes:program-gone? c))))

(test "a computer that ends programs at the logout is told of once, at its first held program"
  (tables:set! jobs:computers "strict"
    (lambda (name job on-value on-end)
      ;; Of the jobs that may run late, the one with no input asks this.
      (when (and (vector-ref job 4) (not (vector-ref job 3))) (spawn-task (lambda (restore) (on-value #t))))
      (values (lambda (v) (void)) void)))
  (let ([warned '()])
    (define (keep next c)
      (if (warning? c) (set! warned (cons (apply format (condition-message c) (condition-irritants c)) warned)) (next c)))
    (advice-add! report keep)
    (for-each (lambda (i) (start "/strict:box:/src/" (processes-test/recorder:make))) '(1 2))
    (test-runner:wait-until (lambda () (pair? warned)))
    (test-runner:wait-for-batch)
    (advice-remove! report keep)
    (check-equal? '("box ends your programs when you log out, and each time the connection to it is lost") warned)))
