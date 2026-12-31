#!tuna
(import (tuna) (test) (test-runner) (activities store) (activities importing) (activities-test files) (activities-test made))

;; A higher version of the formats, so that every file is read again.
(activities-test/made:register! 2)

(define expected (call-with-input-file (activities-test/files:path "expected") read))

(define (state)
  (list (activities-test/made:grouping) (activities/store:source-order)
    (map (lambda (a) (list (activities/store:activity-id a) (activities/store:activity-name a) (activities/store:activity-notes a)))
      (activities/store:activities))))

(test "as it was, read again and imported again"
  (check-equal? expected (state))
  (activities/importing:read-stale!)
  (activities-test/files:wait!)
  (check (> (activities/importing:read-again-count) 10))
  (check-equal? expected (state))
  (for-each (lambda (name) (activities/store:import-file! (activities-test/files:path name)))
    '("computer.fit" "watch.fit" "half-1.fit" "half-2.fit" "whole.fit" "o1.fit" "o2.fit" "long.fit" "paused.fit" "typed.lst" "beats.fit"))
  (check-equal? expected (state)))
