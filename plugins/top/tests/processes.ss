#!tuna
(import (tuna) (test) (test-runner) (test-user) (top) (top-test) (system-processes) (machine) (processes) (sampler) (buffers) (views) (layout) (layout-split) (options) (echo-area) (minibuffer) (completion) (command-picker))

(define sleeps (map (lambda (i) (top-test:start-sleep!)) (iota 3)))
(define busy (top-test:start-busy!))

(define (pid p) (processes:pid p))

(define ours (map pid (cons busy sleeps)))

(options:set! top:interval 1)
(top-test:open!)

(test "a filter keeps the processes with its words, at each key"
  (test-user:press! "/")
  (check (top-test:setting top:filtering?))
  (test-user:type! top-test:mark)
  (check-equal? (list-sort < ours) (list-sort < (top-test:shown-pids)))
  (test-user:type! " SLEEP nothing")
  (check-equal? '() (top-test:shown-pids))
  (test-user:press! "M-DEL")
  (check-equal? (string-append top-test:mark " SLEEP ") (top:filter-text)))

(test "C-g puts back the filter from before, and RET keeps the one typed"
  (test-user:press! "C-g")
  (check-equal? "" (top:filter-text))
  (check (not (top-test:setting top:filtering?)))
  (top-test:only-ours!)
  (check-equal? top-test:mark (top:filter-text))
  (check-equal? (list-sort < ours) (list-sort < (top-test:shown-pids))))

(test "the busy process comes first by CPU, and last when reversed"
  (top-test:wait-for-screen (lambda () (eqv? (pid busy) (car (top-test:shown-pids)))))
  (test-user:press! "R")
  (check-equal? (pid busy) (list-ref (top-test:shown-pids) 3))
  (test-user:press! "s c")
  (check-equal? (pid busy) (car (top-test:shown-pids))))

(test "idle processes keep their places from reading to reading"
  (let ([before (top-test:shown-pids)])
    (top-test:wait-for-reading)
    (top-test:wait-for-reading)
    (check-equal? before (top-test:shown-pids))))

(define (heading title) (find (lambda (e) (string=? title (substring (test-user:element-text e) 0 (min (string-length title) (string-length (test-user:element-text e)))))) (test-user:elements-with (car (top-test:elements "top-columns")) "title")))

(test "a click on a heading sorts by it, and again reverses"
  (test-user:click-element! (heading "PID"))
  (check-equal? (list-sort < ours) (top-test:shown-pids))
  (test-user:click-element! (heading "PID"))
  (check-equal? (list-sort > ours) (top-test:shown-pids)))

(test "n and p move the selection, and it stays on its process when the order changes"
  (test-user:press! "n")
  (check-equal? (car (list-sort > ours)) (top-test:selected-pid))
  (test-user:press! "n n p")
  (let ([selected (list-ref (list-sort > ours) 1)])
    (check-equal? selected (top-test:selected-pid))
    (test-user:press! "R")
    (check-equal? selected (top-test:selected-pid))
    (check-equal? selected (list-ref (top-test:shown-pids) 2))))

(test "a count moves by as many, and stops at the ends"
  (test-user:press! "M-<")
  (check-equal? (car (list-sort < ours)) (top-test:selected-pid))
  (test-user:press! "C-u 2 C-n")
  (check-equal? (list-ref (list-sort < ours) 2) (top-test:selected-pid))
  (test-user:press! "<down> <down> <down>")
  (check-equal? (list-ref (list-sort < ours) 3) (top-test:selected-pid)))

(test "a click selects a process, a double click shows its details, and RET hides them"
  (test-user:click-element! (top-test:row-of busy))
  (check-equal? (pid busy) (top-test:selected-pid))
  (check-equal? '() (top-test:elements "top-detail"))
  (test-user:click-element! (top-test:row-of (car sleeps)) "<double-mouse-1>")
  (check-equal? (list (string-append "Process " (number->string (pid (car sleeps)))))
    (map (lambda (e) (test-user:element-attribute e "aria-label")) (top-test:elements "top-detail")))
  (test-user:press! "RET")
  (check-equal? '() (top-test:elements "top-detail")))

(test "% and m change the figures' units"
  (test-user:press! "% m")
  (check-equal? '(#t #t) (list (top-test:setting top:per-core?) (top-test:setting top:memory-share?)))
  (check (top-test:button "% of one core"))
  (test-user:press! "% m"))

(test "a process that ends goes from the list, and its details say so; the next one down is then next"
  (test-user:press! "s p")
  (test-user:press! "R")
  (unless (equal? (list-sort < ours) (top-test:shown-pids)) (test-user:press! "R"))
  (let ([victim (cadr (top-test:shown-pids))] [after (caddr (top-test:shown-pids))])
    (test-user:press! "M-< n RET")
    (check-equal? victim (top-test:selected-pid))
    (processes:stop! (find (lambda (p) (eqv? victim (pid p))) (cons busy sleeps)))
    (top-test:wait-for-pids (remv victim ours))
    (check-equal? #f (top-test:selected-pid))
    (check-equal? 1 (length (top-test:elements "top-detail")))
    (check-equal? (list (list 'top:send-signal (format "~a (sleep)" victim)))
      (map (lambda (c) (cons (condition-who c) (condition-irritants c)))
           (test-runner:reports-during (lambda () (test-user:press! "k")))))
    (test-user:press! "n")
    (check-equal? after (top-test:selected-pid))
    (test-user:press! "RET")))
