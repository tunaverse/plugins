#!tuna
(import (tuna) (test) (options) (ask) (files) (files-test) (file-operations) (file-operations-test))

(define (made keys path)
  (options:set! ask:file-name-reader (files-test:answer path))
  (files-test:questions)
  (let ([operations (file-operations-test:operations-after keys)])
    (list (files-test:questions) operations)))

(define (refusal keys path)
  (options:set! ask:file-name-reader (files-test:answer path))
  (file-operations-test:take-operations!)
  (let ([refusal (file-operations-test:refusal keys)])
    (list refusal (file-operations-test:take-operations!))))

(files-test:folder! "~/m")

(file-operations-test:open! "~/m/")

(test "make-folder makes the folder and the missing ones above it, and after-operation gets each, the outermost first"
  (check-equal? '(("Create folder: ") ((make (#f "~/m/new") (#f "~/m/new/deeper")))) (made "+" "~/m/new/deeper"))
  (check (file-directory? (files-test:expand "~/m/new/deeper")))
  (check-equal? '(("Create folder: ") ((make (#f "~/m/slashed")))) (made "+" "~/m/slashed/")))

(test "make-file makes an empty file and the missing folders above it, and after-operation gets each, the file last"
  (check-equal? '(("Create empty file: ") ((make (#f "~/m/a.txt")))) (made "f" "~/m/a.txt"))
  (check-equal? '(("Create empty file: ") ((make (#f "~/m/x") (#f "~/m/x/y") (#f "~/m/x/y/b.txt")))) (made "f" "~/m/x/y/b.txt"))
  (check-equal? '("" "") (map files-test:read-text '("~/m/a.txt" "~/m/x/y/b.txt"))))

(test "a path that exists is refused, naming it, and what is there stays: a file, a folder, a link and a dangling link"
  (files-test:write-text! "~/m/kept.txt" "kept\n")
  (files-test:symlink! "~/m/nowhere" "~/m/dangling")
  (for-each
    (lambda (name)
      (let ([path (string-append "~/m/" name)])
        (check-equal? (list (list (format "Cannot create file ~a: it exists" path)) '()) (refusal "f" path))))
    '("kept.txt" "new" "dangling"))
  (check-equal? '("kept\n" #f) (list (files-test:read-text "~/m/kept.txt") (files-test:exists? "~/m/nowhere")))
  (check-equal? '(("Cannot create folder ~/m/new: it exists") ()) (refusal "+" "~/m/new")))

(test "make-file of a name that ends in a slash is refused, and no folder is made"
  (check-equal? '(("~/m/late/ names a folder") ()) (refusal "f" "~/m/late/"))
  (check-equal? #f (files-test:exists? "~/m/late")))

(test "a file made by another program while the name is read is refused and keeps its text"
  (options:set! ask:file-name-reader
    (lambda (question folder) (files-test:write-text! "~/m/raced.txt" "theirs\n") "~/m/raced.txt"))
  (check-equal? '("Cannot create file ~/m/raced.txt: it exists") (file-operations-test:refusal "f"))
  (check-equal? "theirs\n" (files-test:read-text "~/m/raced.txt")))

(define long-name (make-string 300 #\n))

(test "a file or destination folder that fails after folders were made tells after-operation of the folders, though not of the file"
  (options:set! ask:file-name-reader (files-test:answer (string-append "~/m/half/" long-name)))
  (check-equal? 1 (length (file-operations-test:refusal "f")))
  (check-equal? '((make (#f "~/m/half"))) (file-operations-test:take-operations!))
  (file-operations-test:choose! "~/m/a.txt")
  (options:set! file-operations:create-destination-folders (file-operations:folder-creation always))
  (options:set! ask:file-name-reader (files-test:answer (string-append "~/m/part/" long-name "/")))
  (check-equal? 1 (length (file-operations-test:refusal "C")))
  (options:unset! file-operations:create-destination-folders)
  (check-equal? '((copy (#f "~/m/part"))) (file-operations-test:take-operations!)))
