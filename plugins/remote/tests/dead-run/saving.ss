#!tuna
(import (tuna) (test-runner) (jobs) (remote-test) (remote-test building))

(remote-test/building:start!)
(test-runner:wait-until (lambda () (remote-test/building:holds? "line 5\n")))
(remote-test/building:wait-until-saved!)

;; As a save that writes its file in place.
(jobs:define-disk-worker (slow-writer name input emit)
  (may-run-late)
  (call-with-output-file name
    (lambda (p)
      (put-string p "first half, ")
      (flush-output-port p)
      (sleep (make-time 'time-duration 0 4))
      (put-string p "second half"))))

(define file (string-append remote-test:box "/saved"))
(jobs:start slow-writer (string-append "/ssh:box:" file) #f void void)
(test-runner:wait-until (lambda () (and (file-exists? file) (string=? "first half, " (remote-test:read-text file)))))
(remote-test:kill-self!)
