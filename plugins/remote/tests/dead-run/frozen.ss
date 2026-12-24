#!tuna
(import (tuna) (test-runner) (hooks) (runs) (remote-test) (remote-test building))

(define (hang! ms)
  (let ([until (add-duration (current-time) (make-time 'time-duration (* (mod ms 1000) 1000000) (div ms 1000)))])
    (let loop () (when (time<? (current-time) until) (loop)))))

;; A Tuna that hangs as the last line comes, so that it has heard of the
;; end and not shown it when the user kills it. It hangs a moment before
;; that too, so that the last line and the end wait together.
(define hung 0)
(hooks:add! runs:output-written
  (lambda (b from to)
    (cond
      [(and (= hung 0) (remote-test/building:holds? "line 38\n")) (set! hung 1) (hang! 600)]
      [(and (= hung 1) (remote-test/building:holds? "line 40\n")) (hang! 3000) (remote-test:kill-self!)])))
(remote-test/building:start!)
(test-runner:wait-until (lambda () (remote-test/building:holds? "line 5\n")))
(remote-test/building:wait-until-saved!)
(suspend (lambda (resume) (void)))
