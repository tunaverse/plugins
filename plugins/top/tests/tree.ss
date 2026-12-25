#!tuna
(import (tuna) (test) (test-runner) (test-user) (top) (top-test) (system-processes) (machine) (processes) (sampler) (buffers) (views) (layout) (layout-split) (options) (echo-area) (minibuffer) (completion) (command-picker))

;; A shell with two children, all with the mark in their command lines.
(define family
  (top-test:start! "sh" "-c" (format "sleep ~a & sleep ~a & wait; : ~a" top-test:mark top-test:mark top-test:mark)))

(options:set! top:interval 1 top:sort 'pid)
(top-test:open!)
(top-test:only-ours!)
(top-test:wait-for-screen (lambda () (= 3 (length (top-test:shown-pids)))))

(define parent (processes:pid family))

(define (depths)
  (map (lambda (e) (test-user:element-attribute e "style")) (top-test:elements "top-branch")))

(test "the tree shows each process under its parent"
  (test-user:press! "T")
  (check-equal? parent (car (top-test:shown-pids)))
  (check-equal? '("--top-depth:0" "--top-depth:1" "--top-depth:1") (depths)))

(test "TAB folds the selected process, whose row then has its descendants' figures; again shows them"
  (test-user:press! "n TAB")
  (check-equal? (list parent) (top-test:shown-pids))
  (check-equal? parent (top-test:selected-pid))
  (check (string=? "3" (list-ref (map test-user:element-text (test-user:elements (car (top-test:rows)) "top-threads")) 0)))
  (top-test:wait-for-reading)
  (check-equal? (list parent) (top-test:shown-pids))
  (test-user:press! "TAB")
  (check-equal? 3 (length (top-test:shown-pids))))

(test "a click on the mark folds as TAB does, and leaves the selection"
  (let ([mark (lambda () (car (test-user:elements-with (car (top-test:rows)) "aria-expanded")))])
    (check-equal? "true" (test-user:element-attribute (mark) "aria-expanded"))
    (test-user:click-element! (mark))
    (check-equal? (list parent) (top-test:shown-pids))
    (check-equal? "false" (test-user:element-attribute (mark) "aria-expanded"))
    (test-user:click-element! (mark))))

(test "as a list, the figures are each process's own"
  (test-user:press! "TAB T")
  (check-equal? 3 (length (top-test:shown-pids)))
  (check-equal? '() (top-test:elements "top-branch")))
