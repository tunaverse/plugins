#!tuna
(import (tuna) (test) (test-runner) (test-user) (proced) (proced-test) (system-processes) (processes) (buffers) (layout) (minibuffer) (completion) (command-picker) (test-remote))

;; The pretended computer is this one, so the number of a program there is
;; that of a process here, which Tuna is no ancestor of.
(define there (processes:start "sleep" '("600") (lambda (bytes end) (void)) (lambda (status) (void))
                (processes:options [directory (test-remote:there "/")] [held (processes:held-mode drop)])))
(define here (proced-test:start-sleep!))
(test-runner:wait-until (lambda () (and (processes:pid there) (processes:pid here))))

(test "a process here with the number of a program on another computer is not taken for Tuna's"
  (test-user:show! "|notes")
  (proced-test:open!)
  (test-runner:wait-until (lambda () (for-all (lambda (p) (system-processes:row (processes:pid p))) (list there here))))
  (check-equal? '(#f #t) (map (lambda (p) (proced:tuna-process? (system-processes:row (processes:pid p)))) (list there here)))
  (processes:stop! there)
  (test-runner:wait-until (lambda () (processes:status there))))
