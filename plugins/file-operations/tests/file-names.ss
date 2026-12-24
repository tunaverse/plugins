#!tuna
(import (tuna) (test) (options) (ask) (keys) (buffers) (layout) (files) (files-test) (files-test trash) (file-operations) (file-operations-test))

(define asked-and-said file-operations-test:asked-and-said)

(files-test:folder! "~/names")
(files-test:folder! "~/names/full")
(file-operations-test:write! "~/names/a.txt" "~/names/b.txt" "~/names/full/inside.txt")

(layout:switch-to-buffer (buffers:make "scratch" "s\n"))

(options:set! ask:yes-or-no-reader (files-test:answer #t))

(keys:bind! keys:global "C-c d" file-operations:delete-file)
(keys:bind! keys:global "C-c r" file-operations:rename-file)
(keys:bind! keys:global "C-c c" file-operations:copy-file)

(define (answer-files! . paths) (options:set! ask:file-name-reader (apply files-test:replies paths)))

(test "delete-file reads a file name, then asks as delete does and moves it to the trash, in a view that has no path finder"
  (answer-files! "~/names/a.txt")
  (check-equal? '(("Move file to trash: " "Trash a.txt? ") ("Trashed 1 file")) (asked-and-said "C-c d"))
  (check-equal? '(#f #t ((delete ("~/names/a.txt" #f))))
    (list (files-test:exists? "~/names/a.txt") (files-test/trash:holds? "a.txt") (file-operations-test:take-operations!))))

(test "delete-file deletes a folder named with a final slash, asking about the files it holds"
  (answer-files! "~/names/full/")
  (check-equal? '(("Move file to trash: " "Trash full? " "Recursively trash full? ") ("Trashed 1 file")) (asked-and-said "C-c d"))
  (check-equal? #f (files-test:exists? "~/names/full")))

(test "delete-file deletes outright, and says delete, with C-u and with files:delete-by-moving-to-trash? #f"
  (file-operations-test:write! "~/names/e.txt" "~/names/f.txt")
  (answer-files! "~/names/e.txt")
  (check-equal? '(("Delete file: " "Delete e.txt? ") ("Deleted 1 file")) (asked-and-said "C-u C-c d"))
  (options:set! files:delete-by-moving-to-trash? #f)
  (answer-files! "~/names/f.txt")
  (check-equal? '(("Delete file: " "Delete f.txt? ") ("Deleted 1 file")) (asked-and-said "C-c d"))
  (check-equal? '(#f #f #f #f)
    (append (map files-test:exists? '("~/names/e.txt" "~/names/f.txt")) (map files-test/trash:holds? '("e.txt" "f.txt"))))
  (options:unset! files:delete-by-moving-to-trash?))

(test "the three commands take a path as typed, with ~ and a final slash, when called from code"
  (files-test:folder! "~/names/gone")
  (file-operations-test:write! "~/names/g.txt" "~/names/gone/inside.txt")
  (file-operations:copy-file "~/names/g.txt" "~/names/h.txt")
  (file-operations:rename-file "~/names/h.txt" "~/names/i.txt")
  (file-operations:delete-file "~/names/gone/" #f)
  (check-equal? '(#t #f #t #f) (map files-test:exists? '("~/names/g.txt" "~/names/h.txt" "~/names/i.txt" "~/names/gone"))))

(test "rename-file reads the file, then its new name, starting from its own, and renames it; a buffer visiting it follows"
  (let ([visiting (files:visit "~/names/b.txt")])
    (answer-files! "~/names/b.txt" "~/names/c.txt")
    (check-equal? '(("Rename file: " "Rename b.txt to: ") ("Moved 1 file")) (asked-and-said "C-c r"))
    (check-equal? (list #f #t (files-test:expand "~/names/c.txt"))
      (list (files-test:exists? "~/names/b.txt") (files-test:exists? "~/names/c.txt") (files:path visiting)))))

(test "copy-file reads the file, then the copy's name, and copies it"
  (answer-files! "~/names/c.txt" "~/names/d.txt")
  (check-equal? '(("Copy file: " "Copy c.txt to: ") ("Copied 1 file")) (asked-and-said "C-c c"))
  (check-equal? '(#t #t) (map files-test:exists? '("~/names/c.txt" "~/names/d.txt"))))
