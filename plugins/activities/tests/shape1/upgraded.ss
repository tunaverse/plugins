#!tuna
(import (tuna) (test) (test-runner) (activities store) (activities importing) (activities-test files) (activities-test made))

(activities-test/made:register! 1)

(define ids (call-with-input-file (activities-test/files:path "ids") read))

(define (of name) (activities-test/made:of name))

(define (kept name)
  (let ([a (of name)])
    (list (activities/store:activity-id a) (activities/store:activity-name a) (activities/store:activity-notes a))))

(define (bytes name)
  (call-with-port (open-file-input-port (activities-test/files:path name)) get-bytevector-all))

(define (decided)
  (check-equal? (list (car ids) "Alone" #f) (kept "a.lst"))
  (check-equal? (list (cadr ids) #f #f) (kept "b.lst"))
  (check-equal? (list (caddr ids) "Mine" "on the computer\n\non the watch") (kept "c.lst"))
  (check-equal? '("c.lst" "d.lst") (activities-test/made:files (of "d.lst")))
  (check-equal? #f (of "e.lst"))
  (check-equal? 3 (length (activities/store:activities))))

(test "the numbers, names, notes and deletions are as they were, the double one workout"
  (decided))

(test "what matches a deleted one stays away before anything is read again, and naming its file brings it back"
  (activities-test/made:file! "f.lst" (activities-test/made:made 'running 20010 990 "Phone" (activities-test/made:along 3)))
  (check-equal? 'deleted (activities/store:outcome-status (activities/store:import-bytes! "f.lst" (bytes "f.lst"))))
  (decided)
  (check-equal? 'deleted (activities/store:outcome-status (activities/store:import-bytes! "e.lst" (bytes "e.lst")))))

(test "reading every file again changes none of it"
  (activities-test/made:register! 2)
  (activities/importing:read-stale!)
  (activities-test/files:wait!)
  (decided)
  (check-equal? 'added (activities/store:outcome-status (activities/store:import-file! (activities-test/files:path "e.lst"))))
  (check-equal? "gone too" (activities/store:activity-notes (of "e.lst"))))
