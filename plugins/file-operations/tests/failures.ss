#!tuna
(import (tuna) (test) (test-runner) (hooks) (options) (ask) (buffers) (files) (files-test) (files-test trash) (file-operations) (file-operations-test))

(define asked-and-said file-operations-test:asked-and-said)

(define c-geteuid (begin (load-shared-object #f) (foreign-procedure "geteuid" () unsigned-32)))

(options:set! ask:yes-or-no-reader (files-test:answer #t))
(options:set! ask:y-or-n-reader (files-test:answer #t))

(define (starts-with? prefix s)
  (and (<= (string-length prefix) (string-length s)) (string=? prefix (substring s 0 (string-length prefix)))))

(files-test:folder! "~/f")
(files-test:folder! "~/f/into")
(file-operations-test:open! "~/f/")

(define (vanishing path reply) (lambda (question . rest) (delete-file (files-test:expand path)) reply))

(test "a file gone between the question and the deletion fails alone, trashed or deleted: the others are done, the summary names it, and after-operation is told that it is gone"
  (for-each
    (lambda (trash? verb)
      (options:set! files:delete-by-moving-to-trash? trash? file-operations:deletion-confirmer (vanishing "~/f/b.txt" #t))
      (file-operations-test:write! "~/f/a.txt" "~/f/b.txt" "~/f/c.txt")
      (file-operations-test:choose! "~/f/a.txt" "~/f/b.txt" "~/f/c.txt")
      (check-equal? (list (format "1 of 3 files failed: Cannot ~a b.txt: failed for ~~/f/b.txt: no such file or directory" verb))
        (file-operations-test:said "D"))
      (check-equal? '((delete ("~/f/a.txt" #f) ("~/f/b.txt" #f) ("~/f/c.txt" #f))) (file-operations-test:take-operations!)))
    '(#t #f) '("trash" "delete"))
  (options:unset! files:delete-by-moving-to-trash? file-operations:deletion-confirmer))

(test "a file gone while the target is read fails alone for R and C too"
  (for-each
    (lambda (keys verb operation)
      (file-operations-test:write! "~/f/a.txt" "~/f/b.txt")
      (file-operations-test:choose! "~/f/a.txt" "~/f/b.txt")
      (options:set! ask:file-name-reader (vanishing "~/f/a.txt" "~/f/into/"))
      (check-equal? (list (format "1 of 2 files failed: Cannot ~a a.txt: failed for ~~/f/a.txt: no such file or directory" verb))
        (file-operations-test:said keys))
      (check-equal? (list (list operation '("~/f/b.txt" "~/f/into/b.txt"))) (file-operations-test:take-operations!)))
    '("C" "R") '("copy" "move") '(copy rename)))

(if (zero? (c-geteuid))
    (test-runner:skip-test "a folder without permission" "root may read and write any folder")
    (begin
      (test "a folder the user may not read cannot be deleted outright: it fails alone, by its own reason, and the others are deleted"
        (options:set! files:delete-by-moving-to-trash? #f)
        (files-test:folder! "~/f/closed")
        (file-operations-test:write! "~/f/closed/inside.txt" "~/f/open.txt")
        (files-test:set-mode! "~/f/closed" #o000)
        (file-operations-test:choose! "~/f/closed" "~/f/open.txt")
        (check-equal? '(("Delete * [2 files]? " "Recursively delete closed? ")
                        ("1 of 2 files failed: Cannot delete closed: failed for ~/f/closed: permission denied"))
          (asked-and-said "D"))
        (check-equal? '((delete ("~/f/open.txt" #f))) (file-operations-test:take-operations!))
        (options:unset! files:delete-by-moving-to-trash?)
        (files-test:set-mode! "~/f/closed" #o700)
        (check (files-test:exists? "~/f/closed/inside.txt")))
      (test "a file in a folder the user may not write fails alone, and the others go to the trash"
        (files-test:folder! "~/f/fixed")
        (file-operations-test:write! "~/f/fixed/held.txt" "~/f/loose.txt")
        (files-test:set-mode! "~/f/fixed" #o500)
        (file-operations-test:choose! "~/f/fixed/held.txt" "~/f/loose.txt")
        (check (starts-with? "1 of 2 files failed: Cannot trash held.txt: " (car (file-operations-test:said "D"))))
        (check-equal? '((delete ("~/f/loose.txt" #f))) (file-operations-test:take-operations!))
        (files-test:set-mode! "~/f/fixed" #o700)
        (check-equal? '(#t #f #t) (list (files-test:exists? "~/f/fixed/held.txt") (files-test/trash:holds? "held.txt") (files-test/trash:holds? "loose.txt"))))
      (test "a folder that cannot be read is asked about, or refused, before it goes to the trash, as it may hold files"
        (files-test:set-mode! "~/f/closed" #o300)
        (options:set! file-operations:recursive-deletes (file-operations:recursion never))
        (file-operations-test:choose! "~/f/closed")
        (check-equal? '(("Trash closed? ") ("1 of 1 file failed: Cannot trash closed: it cannot be read and may hold files")) (asked-and-said "D"))
        (options:unset! file-operations:recursive-deletes)
        (options:set! ask:yes-or-no-reader (files-test:replies #t #f))
        (check-equal? '(("Trash closed? " "Recursively trash closed? ") ("Trashed 0 files; declined closed")) (asked-and-said "D"))
        (options:set! ask:yes-or-no-reader (files-test:answer #t))
        (files-test:set-mode! "~/f/closed" #o700)
        (check-equal? '(#t ()) (list (files-test:exists? "~/f/closed/inside.txt") (file-operations-test:take-operations!))))
      (test "a target folder the user may not write leaves the files where they were"
        (files-test:folder! "~/f/locked")
        (files-test:set-mode! "~/f/locked" #o500)
        (file-operations-test:write! "~/f/stay.txt")
        (file-operations-test:choose! "~/f/stay.txt")
        (options:set! ask:file-name-reader (files-test:answer "~/f/locked/"))
        (check-equal? '("1 of 1 file failed: Cannot move stay.txt: failed for ~/f/stay.txt: permission denied") (file-operations-test:said "R"))
        (files-test:set-mode! "~/f/locked" #o700)
        (check-equal? '(#t () ()) (list (files-test:exists? "~/f/stay.txt") (files-test:folder-files "~/f/locked") (file-operations-test:take-operations!))))))

(define other-file-system (format "/dev/shm/file-operations-test-~a" (get-process-id)))

(if (file-directory? "/dev/shm")
    (test "R and C work across file systems, and a buffer visiting the file follows R"
      (mkdir other-file-system)
      (file-operations-test:write! "~/f/far.txt" "~/f/near.txt")
      (let ([far (files:visit "~/f/far.txt")])
        (file-operations-test:choose! "~/f/far.txt")
        (options:set! ask:file-name-reader (files-test:answer (string-append other-file-system "/")))
        (check-equal? '("Moved 1 file") (file-operations-test:said "R"))
        (file-operations-test:choose! "~/f/near.txt")
        (check-equal? '("Copied 1 file") (file-operations-test:said "C"))
        (check-equal? (list (string-append other-file-system "/far.txt") #f #t '("far.txt" "near.txt"))
          (list (files:path far) (files-test:exists? "~/f/far.txt") (files-test:exists? "~/f/near.txt")
                (files-test:folder-files other-file-system)))
        (buffers:kill! far))
      (for-each (lambda (name) (delete-file (string-append other-file-system "/" name))) (directory-list other-file-system))
      (delete-directory other-file-system))
    (test-runner:skip-test "R and C across file systems" "no /dev/shm, a second file system"))

(define renamer #f)

(test "a quit that reaches a rename whose file is in place tells after-operation of that file once, with those before it, and not of the files after it"
  (file-operations-test:write! "~/f/q1.txt" "~/f/q2.txt" "~/f/q3.txt")
  (file-operations-test:take-operations!)
  (let ([rename (lambda (from to)
                  (when (string=? (path-last from) "q2.txt") (cancel-task renamer 'quit)))])
    (hooks:add! files:after-rename rename)
    (set! renamer
      (spawn-task
        (lambda (restore)
          (file-operations:rename (map files-test:expand '("~/f/q1.txt" "~/f/q2.txt" "~/f/q3.txt")) "~/f/into/"))))
    (check-raises cancelled? (test-runner:join renamer))
    (hooks:remove! files:after-rename rename))
  (check-equal? '((rename ("~/f/q1.txt" "~/f/into/q1.txt") ("~/f/q2.txt" "~/f/into/q2.txt"))) (file-operations-test:take-operations!))
  (check (files-test:exists? "~/f/q3.txt")))
