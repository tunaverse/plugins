#!tuna
(import (tuna) (test) (hooks) (options) (ask) (buffers) (files) (files-test) (file-operations) (file-operations-test))

(define %rename (begin (load-shared-object #f) (foreign-procedure "rename" (string string) int)))

(define claimed '())

(define (vc-renamer from to)
  (let ([root (files-test:expand "~/vc/")])
    (and (<= (string-length root) (string-length from)) (string=? root (substring from 0 (string-length root)))
         (begin
           (set! claimed (cons (list (path-last from) (path-last to)) claimed))
           (%rename from to)
           #t))))

(hooks:add! files:renamers vc-renamer)

(define (taken-claims) (let ([c (reverse claimed)]) (set! claimed '()) c))

(define asked-and-said file-operations-test:asked-and-said)

(define choose! file-operations-test:choose!)

(define (answer-files! path) (options:set! ask:file-name-reader (files-test:answer path)))

(files-test:folder! "~/vc")
(files-test:folder! "~/vc/into")
(file-operations-test:write! "~/vc/a.txt" "~/vc/b.txt" "~/vc/c.txt")
(file-operations-test:open! "~/vc/")

(test "with rename-through-version-control? #f, R renames as files:rename-file and asks no renamer"
  (choose! "~/vc/a.txt")
  (answer-files! "~/vc/a2.txt")
  (check-equal? '(("Rename a.txt to: ") ("Moved 1 file")) (asked-and-said "R"))
  (check-equal? '(() ("a2.txt" "b.txt" "c.txt" "into")) (list (taken-claims) (files-test:folder-files "~/vc"))))

(test "with the option #t, R moves the path through the renamer that claims it, and after-operation hears of it"
  (options:set! file-operations:rename-through-version-control? #t)
  (file-operations-test:take-operations!)
  (choose! "~/vc/a2.txt")
  (answer-files! "~/vc/a.txt")
  (check-equal? '(("Rename a2.txt to: ") ("Moved 1 file")) (asked-and-said "R"))
  (check-equal? '((("a2.txt" "a.txt")) ("a.txt" "b.txt" "c.txt" "into") ((rename ("~/vc/a2.txt" "~/vc/a.txt"))))
    (list (taken-claims) (files-test:folder-files "~/vc") (file-operations-test:take-operations!))))

(test "onto an existing file, R asks Overwrite before any renamer: n leaves both, y moves it through the renamer"
  (choose! "~/vc/a.txt")
  (answer-files! "~/vc/b.txt")
  (options:set! ask:y-or-n-reader (files-test:answer #f))
  (check-equal? '(("Rename a.txt to: " "Overwrite ~/vc/b.txt? ") ("Moved 0 files; declined a.txt")) (asked-and-said "R"))
  (check-equal? '(() "b.txt\n") (list (taken-claims) (files-test:read-text "~/vc/b.txt")))
  (options:set! ask:y-or-n-reader (files-test:answer #t))
  (check-equal? '(("Rename a.txt to: " "Overwrite ~/vc/b.txt? ") ("Moved 1 file")) (asked-and-said "R"))
  (check-equal? '((("a.txt" "b.txt")) "a.txt\n" ("b.txt" "c.txt" "into"))
    (list (taken-claims) (files-test:read-text "~/vc/b.txt") (files-test:folder-files "~/vc"))))

(test "onto a file another buffer visits, R is refused as a plain rename is, before Overwrite or any renamer"
  (let ([c (files:visit "~/vc/c.txt")])
    (choose! "~/vc/b.txt")
    (answer-files! "~/vc/c.txt")
    (check-equal? '(("Rename b.txt to: ") ("1 of 1 file failed: Cannot move b.txt: another buffer visits c.txt")) (asked-and-said "R"))
    (check-equal? (list '() (files-test:expand "~/vc/c.txt")) (list (taken-claims) (files:path c)))
    (buffers:kill! c)))

(test "several files moved into a folder go one by one through the renamer"
  (choose! "~/vc/b.txt" "~/vc/c.txt")
  (answer-files! "~/vc/into/")
  (check-equal? '(("Move * [2 files] to: ") ("Moved 2 files")) (asked-and-said "R"))
  (check-equal? '((("b.txt" "b.txt") ("c.txt" "c.txt")) ("b.txt" "c.txt"))
    (list (taken-claims) (files-test:folder-files "~/vc/into"))))
