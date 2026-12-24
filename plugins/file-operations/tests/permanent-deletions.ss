#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (document) (buffers) (files) (files-test) (files-test trash) (file-operations) (file-operations-test))

(define asked-and-said file-operations-test:asked-and-said)

(options:set! ask:yes-or-no-reader (files-test:answer #t))

(files-test:folder! "~/p")
(file-operations-test:open! "~/p/")

(define (make! name)
  (let ([folder (string-append "~/p/" name)])
    (files-test:folder! folder)
    (file-operations-test:write! (string-append folder "/inside.txt"))))

(test "delete-permanently says so in its question, whatever files:delete-by-moving-to-trash? is, and deletes the chosen path outright"
  (for-each
    (lambda (trash?)
      (options:set! files:delete-by-moving-to-trash? trash?)
      (file-operations-test:write! "~/p/a.txt")
      (file-operations-test:choose! "~/p/a.txt")
      (check-equal? '(("Delete a.txt permanently? ") ("Deleted 1 file")) (asked-and-said "S-<delete>"))
      (check-equal? '(#f () ((delete ("~/p/a.txt" #f))))
        (list (files-test:exists? "~/p/a.txt") (files-test/trash:names) (file-operations-test:take-operations!))))
    '(#t #f))
  (options:unset! files:delete-by-moving-to-trash?))

(test "it asks about a folder that holds files as recursive-deletes says, and names how the paths were chosen"
  (file-operations-test:write! "~/p/b.txt")
  (make! "full")
  (file-operations-test:choose! "~/p/b.txt" "~/p/full")
  (options:set! ask:yes-or-no-reader (files-test:replies #t #f))
  (check-equal? '(("Delete [next 2 files] permanently? " "Recursively delete full permanently? ") ("Deleted 1 file; declined full"))
    (asked-and-said "2 S-<delete>"))
  (options:set! ask:yes-or-no-reader (files-test:answer #t) file-operations:recursive-deletes (file-operations:recursion never))
  (file-operations-test:choose! "~/p/full")
  (check-equal? '(("Delete full permanently? ") ("1 of 1 file failed: Cannot delete full: it holds files")) (asked-and-said "S-<delete>"))
  (options:set! file-operations:recursive-deletes (file-operations:recursion always))
  (check-equal? '(("Delete full permanently? ") ("Deleted 1 file")) (asked-and-said "S-<delete>"))
  (check-equal? '(() ()) (list (files-test:folder-files "~/p") (files-test/trash:names)))
  (options:unset! file-operations:recursive-deletes))

(test "a no deletes nothing"
  (file-operations-test:write! "~/p/c.txt")
  (file-operations-test:take-operations!)
  (file-operations-test:choose! "~/p/c.txt")
  (options:set! ask:yes-or-no-reader (files-test:answer #f))
  (check-equal? '(("Delete c.txt permanently? ") ("(No deletions performed)")) (asked-and-said "S-<delete>"))
  (check-equal? '(#t ()) (list (files-test:exists? "~/p/c.txt") (file-operations-test:take-operations!)))
  (options:set! ask:yes-or-no-reader (files-test:answer #t)))

(test "a buffer visiting a trashed file stays as after a deletion: it keeps its text and its path, and a save writes the file again"
  (check-equal?
    (list '(#t #t #f "v.txt\n" #t) '(#t #t #f "v.txt\n" #t))
    (map
      (lambda (keys)
        (file-operations-test:write! "~/p/v.txt")
        (let ([b (files:visit "~/p/v.txt")])
          (file-operations-test:choose! "~/p/v.txt")
          (file-operations-test:said keys)
          (let ([left (list (buffers:live? b) (equal? (files-test:expand "~/p/v.txt") (files:path b)) (files-test:exists? "~/p/v.txt")
                            (document:text (buffers:document b)))])
            (buffers:replace! b 1 1 "more ")
            (files:save-buffer b)
            (buffers:kill! b)
            (append left (list (equal? "more v.txt\n" (files-test:read-text "~/p/v.txt")))))))
      '("S-<delete>" "D"))))
