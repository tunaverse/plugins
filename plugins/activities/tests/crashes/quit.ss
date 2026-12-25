#!tuna
(import (tuna) (test) (test-runner) (activities store) (activities importing) (activities-test files))

(activities-test/files:register! 1)

(test "Tuna ends while a reader that never ends is at work"
  (activities/importing:import-folder!
    (activities-test/files:folder! "quit" (list (cons "a.lst" 'never))))
  (test-runner:wait-until (lambda () (> (activities-test/files:readings) 0))))
