#!tuna
(import (tuna) (test) (test-runner) (buffers) (processes) (remote-test))

(define (holders)
  (let-values ([(status out errors) (processes:run "sh" (list "-c" "ls \"$1\"/tuna-*/held | grep -v '[.]'; true" "sh" remote-test:sockets))])
    (utf8->string out)))

(test "the next Tuna ends what is left of a build whose end was shown, and shows no such build"
  (test-runner:wait-until (lambda () (string=? "" (holders))))
  (check-equal? #f (buffers:find "*short*")))
