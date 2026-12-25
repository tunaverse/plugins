#!tuna
(import (tuna) (test) (test-runner) (test-user) (top) (top-test) (system-processes) (machine) (processes) (sampler) (buffers) (views) (layout) (layout-split) (options) (echo-area) (minibuffer) (completion) (command-picker))

(options:set! top:interval 1 top:sort 'pid)

(define many (top-test:start-many! 80))

(top-test:open!)
(top-test:only-ours!)

(define first (processes:pid many))

(top-test:wait-for-screen (lambda () (equal? '("81") (top-test:texts "top-count"))))

(define (first-shown) (car (top-test:shown-pids)))

(define first (processes:pid many))

(top-test:wait-for-screen (lambda () (equal? '("81") (top-test:texts "top-count"))))

(test "a move to a row far down draws the rows about it, and not all"
  (test-user:press! "M->")
  (check (memv (top-test:selected-pid) (top-test:shown-pids)))
  (check (< (length (top-test:shown-pids)) 81))
  (test-user:press! "<home>")
  (check-equal? first (first-shown))
  (check-equal? first (top-test:selected-pid)))

(test "following keeps the selected process among the rows drawn when the order changes; moving ends it"
  (test-user:press! "C-u 5 n F")
  (check (top-test:setting top:follow?))
  (let ([selected (top-test:selected-pid)])
    (test-user:press! "R")
    (check (memv selected (top-test:shown-pids)))
    (check-equal? selected (top-test:selected-pid)))
  (test-user:press! "n")
  (check (not (top-test:setting top:follow?))))

(test "the page says what it follows"
  (test-user:press! "F z")
  (check-equal? '("Held still · Following sleep") (top-test:texts "top-state"))
  (test-user:press! "F z")
  (check-equal? '() (top-test:texts "top-state")))
