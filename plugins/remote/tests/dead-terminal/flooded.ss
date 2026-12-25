#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (views) (layout) (processes) (terminal) (terminal-test) (remote-test) (remote-test typing) (remote-test shells))

(define t (remote-test/shells:back))
(test "of 80 MB written while no Tuna read, the first 64 are told of as they come, and then the rest is written and comes too"
  (terminal-test:show! t)
  (remote-test/typing:wait-until-shown "Showing what came meanwhile: ")
  (check (or (remote-test/typing:shown? " of 63 MB") (remote-test/typing:shown? " of 64 MB")))
  (let wait ()
    (let ([end (processes:output-end (terminal:process t))])
      (test-runner:wait-until (lambda () (or (remote-test/shells:has? "\nover\n$ ") (> (processes:output-end (terminal:process t)) (+ end 10000000)))))
      (unless (remote-test/shells:has? "\nover\n$ ") (wait))))
  (test-user:settle)
  (check-equal? #f (remote-test/typing:shown? "Showing what came"))
  (check (< 80000000 (processes:output-end (terminal:process t)) (+ 80000000 5000000)))
  (processes:stop! (terminal:process t)))
