#!tuna
(import (tuna) (test) (activities store) (activities importing) (activities-test files))

(test "a file whose format is not loaded has no activity and is listed"
  (activities/importing:read-stale!)
  (activities-test/files:wait!)
  (check-equal? '() (activities/store:activities))
  (check-equal? '(("a.lst" unread)) (activities-test/files:statuses (activities/importing:results))))

(test "the activities come back from their kept files"
  (activities-test/files:register! 1)
  (activities/importing:read-stale!)
  (activities-test/files:wait!)
  (check-equal? 1 (activities/importing:read-again-count))
  (check-equal? '("Kept") (map activities/store:activity-name (activities/store:activities))))
