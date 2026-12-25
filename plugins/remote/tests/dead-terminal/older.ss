#!tuna
(import (tuna) (test) (test-runner) (timers) (buffers) (processes) (terminal) (terminal-test) (remote-test) (remote-test shells))

(define t (remote-test/shells:back))

(test "a shell that an older Tuna started shows its last screen and what ends it, and no second one starts"
  (remote-test/shells:wait-until-has "[Started by an older Tuna; processes:stop-held ends it.]")
  (check (remote-test/shells:has? "\nready\n"))
  (timers:sleep 1)
  (check-equal? '(#f ()) (list (terminal:process t) (filter processes:held? (processes:all)))))

(test "terminal:open starts another beside it, and leaves it to the next Tuna"
  (let ([other (remote-test/shells:open!)])
    (check-equal? "*terminal*<2>" (buffers:name other))
    (test-runner:wait-until (lambda () (terminal:process other)))
    (processes:stop! (terminal:process other))
    (test-runner:wait-until (lambda () (not (buffers:live? other))))))
