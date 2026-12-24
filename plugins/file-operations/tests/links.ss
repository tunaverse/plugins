#!tuna
(import (tuna) (test) (options) (ask) (files attributes) (files) (files-test) (files-test trash) (file-operations) (file-operations-test))

(define asked-and-said file-operations-test:asked-and-said)

(define (answer-file! path) (options:set! ask:file-name-reader (files-test:answer path)))

(define (leads-to path) (files:abbreviated-path (file-attributes-target (read-file-attributes (files-test:expand path)))))

(files-test:folder! "~/l")
(files-test:folder! "~/l/into")
(files-test:folder! "~/l/sub")
(file-operations-test:write! "~/l/a.txt" "~/l/b.txt" "~/l/c.txt" "~/l/-dash é.txt")
(file-operations-test:open! "~/l/")

(test "S makes one name a link to the chosen path, a file or a folder, and tells after-operation"
  (file-operations-test:choose! "~/l/-dash é.txt")
  (answer-file! "~/l/named")
  (check-equal? '(("Symlink -dash é.txt from: ") ("Linked 1 file")) (asked-and-said "S"))
  (file-operations-test:choose! "~/l/sub")
  (answer-file! "~/l/to-sub")
  (asked-and-said "S")
  (check-equal? '("~/l/-dash é.txt" "~/l/sub" ((link ("~/l/-dash é.txt" "~/l/named")) (link ("~/l/sub" "~/l/to-sub"))))
    (list (leads-to "~/l/named") (leads-to "~/l/to-sub") (file-operations-test:take-operations!))))

(test "the question starts as the path's own name in its folder, and that name left as it is links nothing"
  (let ([given #f])
    (options:set! ask:file-name-reader (lambda (question folder name) (set! given (list (files:abbreviated-path folder) name)) (string-append folder name)))
    (file-operations-test:choose! "~/l/a.txt")
    (check-equal? '(() ("a.txt is already there: nothing linked")) (asked-and-said "S"))
    (check-equal? '(("~/l/" "a.txt") "a.txt\n" ()) (list given (files-test:read-text "~/l/a.txt") (file-operations-test:take-operations!)))))

(test "several paths are linked in a folder; an existing name is asked about, and is replaced only when agreed"
  (file-operations-test:write! "~/l/into/a.txt" "~/l/into/b.txt")
  (file-operations-test:choose! "~/l/a.txt" "~/l/b.txt" "~/l/c.txt")
  (answer-file! "~/l/into")
  (options:set! ask:y-or-n-reader (files-test:replies #t #f))
  (check-equal? '(("Symlink * [3 files] from: " "Overwrite ~/l/into/a.txt? " "Overwrite ~/l/into/b.txt? ") ("Linked 2 files; declined b.txt"))
    (asked-and-said "S"))
  (check-equal? '("~/l/a.txt" #f "~/l/c.txt" ((link ("~/l/a.txt" "~/l/into/a.txt") ("~/l/c.txt" "~/l/into/c.txt"))))
    (list (leads-to "~/l/into/a.txt") (files-test:symlink? "~/l/into/b.txt") (leads-to "~/l/into/c.txt") (file-operations-test:take-operations!))))

(test "a link never takes the place of its own file, nor of a folder"
  (file-operations-test:choose! "~/l/a.txt" "~/l/sub")
  (answer-file! "~/l")
  (check-equal? '(("Symlink * [2 files] from: ") ("2 of 2 files failed: Cannot link a.txt to itself; Cannot link sub to itself")) (asked-and-said "S"))
  (check-equal? "a.txt\n" (files-test:read-text "~/l/a.txt"))
  (file-operations-test:write! "~/l/sub/keep.txt")
  (files-test:folder! "~/l/into/sub")
  (file-operations-test:choose! "~/l/b.txt" "~/l/sub")
  (answer-file! "~/l/into")
  (options:set! ask:y-or-n-reader (files-test:answer #t))
  (check-equal? '("1 of 2 files failed: Cannot link sub: failed for ~/l/into/sub: is a directory") (cadr (asked-and-said "S"))))
