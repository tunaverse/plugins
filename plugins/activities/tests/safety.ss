#!tuna
(import (tuna) (test) (sqlite) (activities store) (activities-test files))

(activities-test/files:register! 1)

(define data (string-append (getenv "HOME") "/.local/share/tuna/activities"))

(define (mode file) (bitwise-and (get-mode (string-append data file)) #o777))

(define (make-old! name)
  (let ([file (string-append data "/originals/" name)])
    (call-with-output-file file (lambda (p) (put-string p "half")) 'replace)
    (system (format "touch -t 200001010000 ~a" file))))

;; Made before the first operation, as a crash of an earlier Tuna leaves it.
(mkdir (string-append (getenv "HOME") "/.local"))
(mkdir (string-append (getenv "HOME") "/.local/share"))
(mkdir (string-append (getenv "HOME") "/.local/share/tuna"))
(mkdir data)
(mkdir (string-append data "/originals"))
(make-old! "abc.1.2.new")
(make-old! "abc.fit")

(test "the first operation deletes temporary files a day old and no others"
  (activities/store:activities)
  (check-equal? '("abc.fit") (directory-list (string-append data "/originals"))))

(test "the database and the originals are for the user alone"
  (let ([a (car (activities/store:outcome-activities
                  (activities/store:import-file! (activities-test/files:write! (activities-test/files:path "a.lst")
                                                   (list (activities-test/files:recording 1700000000 100))))))])
    (check-equal? '(#o700 #o600 #o600)
      (list (mode "") (mode "/activities.sqlite") (mode (string-append "/originals/" (activities/store:activity-hash a) ".lst"))))))

(test "a database another writer holds past 5 s is in use"
  (let ([db (sqlite-open (string-append data "/activities.sqlite"))]
        [a (car (activities/store:activities))])
    (sqlite-execute db "begin immediate")
    (check-raises (lambda (c) (equal? "The activities are in use by another Tuna; try again" (condition-message c)))
      (activities/store:rename! a "Mine"))
    (sqlite-execute db "rollback")
    (sqlite-close db)
    (activities/store:rename! a "Mine")
    (check-equal? "Mine" (activities/store:activity-name (car (activities/store:activities))))))
