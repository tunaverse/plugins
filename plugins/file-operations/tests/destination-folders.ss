#!tuna
(import (tuna) (test) (options) (ask) (files) (files-test) (file-operations) (file-operations-test))

(define asked-and-said file-operations-test:asked-and-said)

(define choose! file-operations-test:choose!)

(define exists? files-test:exists?)

(define (answer-files! path) (options:set! ask:file-name-reader (files-test:answer path)))

(files-test:folder! "~/ops")
(file-operations-test:write! "~/ops/a.txt" "~/ops/b.txt" "~/ops/c.txt")
(file-operations-test:open! "~/ops/")

(options:set! ask:yes-or-no-reader (files-test:answer #t))

(test "by default, R and C of several files into a missing folder say it is not a folder, and ask and make nothing"
  (choose! "~/ops/a.txt" "~/ops/b.txt")
  (answer-files! "~/ops/new")
  (check-equal? '("~/ops/new is not a folder") (file-operations-test:refusal "C"))
  (check-equal? '(("Copy * [2 files] to: ") #f) (list (files-test:questions) (exists? "~/ops/new"))))

(test "with ask, C of several files into a missing folder asks to create it, makes it and the folders above it, and copies into it; after-operation gets the folders made first"
  (options:set! file-operations:create-destination-folders (file-operations:folder-creation ask))
  (answer-files! "~/ops/new/sub/")
  (check-equal? '(("Copy * [2 files] to: " "Create destination folder ~/ops/new/sub/? ") ("Copied 2 files")) (asked-and-said "C"))
  (check-equal? '(#t #t ((copy (#f "~/ops/new") (#f "~/ops/new/sub")
                               ("~/ops/a.txt" "~/ops/new/sub/a.txt") ("~/ops/b.txt" "~/ops/new/sub/b.txt"))))
    (list (exists? "~/ops/new/sub/a.txt") (exists? "~/ops/new/sub/b.txt") (file-operations-test:take-operations!))))

(test "with ask declined, the operation refuses the folder as when the option is never, and makes nothing"
  (options:set! ask:yes-or-no-reader (files-test:answer #f))
  (answer-files! "~/ops/other/")
  (check-equal? '("~/ops/other/ is not a folder") (file-operations-test:refusal "R"))
  (check-equal? '(("Move * [2 files] to: " "Create destination folder ~/ops/other/? ") #f #t)
    (list (files-test:questions) (exists? "~/ops/other") (exists? "~/ops/a.txt")))
  (options:set! ask:yes-or-no-reader (files-test:answer #t)))

(test "with always, the folder is made with no question"
  (options:set! file-operations:create-destination-folders (file-operations:folder-creation always))
  (answer-files! "~/ops/kept")
  (check-equal? '(("Copy * [2 files] to: ") ("Copied 2 files")) (asked-and-said "C"))
  (check (exists? "~/ops/kept/b.txt"))
  (options:set! file-operations:create-destination-folders (file-operations:folder-creation ask)))

(test "one file renamed to a name in a missing folder asks for the folder that holds it, then moves the file there"
  (choose! "~/ops/c.txt")
  (answer-files! "~/ops/m/c2.txt")
  (check-equal? '(("Rename c.txt to: " "Create destination folder ~/ops/m/? ") ("Moved 1 file")) (asked-and-said "R"))
  (check-equal? '(#t #f) (list (exists? "~/ops/m/c2.txt") (exists? "~/ops/c.txt"))))

(test "one file to a missing folder named with a final slash moves into it under ask, and is refused under never"
  (choose! "~/ops/b.txt")
  (answer-files! "~/ops/n/")
  (check-equal? '(("Rename b.txt to: " "Create destination folder ~/ops/n/? ") ("Moved 1 file")) (asked-and-said "R"))
  (check (exists? "~/ops/n/b.txt"))
  (options:set! file-operations:create-destination-folders (file-operations:folder-creation never))
  (choose! "~/ops/a.txt")
  (answer-files! "~/ops/o/")
  (check-equal? '("~/ops/o/ is not a folder") (file-operations-test:refusal "R"))
  (check-equal? '(("Rename a.txt to: ") #f) (list (files-test:questions) (exists? "~/ops/o")))
  (options:set! file-operations:create-destination-folders (file-operations:folder-creation ask)))

(test "declining the folder of one file's new name leaves the file where it was, and the failure names it"
  (options:set! ask:yes-or-no-reader (files-test:answer #f))
  (answer-files! "~/ops/p/a.txt")
  (check-equal? '(("Rename a.txt to: " "Create destination folder ~/ops/p/? ")
                  ("1 of 1 file failed: Cannot move a.txt: failed for ~/ops/a.txt: no such file or directory"))
    (asked-and-said "R"))
  (check-equal? '(#f #t) (list (exists? "~/ops/p") (exists? "~/ops/a.txt")))
  (options:set! ask:yes-or-no-reader (files-test:answer #t)))

(test "a destination folder that exists asks nothing more"
  (answer-files! "~/ops/new/")
  (check-equal? '(("Copy a.txt to: ") ("Copied 1 file")) (asked-and-said "C")))

(test "the option takes only a file-operations:folder-creation name"
  (check-raises assertion-violation? (options:set! file-operations:create-destination-folders 'sometimes)))
