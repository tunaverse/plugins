#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (minibuffer) (completion) (file-picker) (files) (files-test) (file-operations)
        (file-operations-test))

(define (question)
  (let ([shown (test-user:elements (test-user:screen) "minibuffer-question")])
    (and (pair? shown) (test-user:element-text (car shown)))))

(define (wait-for-question! text)
  (test-runner:wait-for-value text question))

(define (answer! text)
  (test-user:type! text)
  (test-user:press! "RET"))

(define (quit!)
  (test-user:press! "C-g")
  (test-runner:wait-until (lambda () (not (minibuffer:current-prompt))))
  (test-user:settle))

(files-test:folder! "~/q")
(files-test:folder! "~/q/full")
(files-test:folder! "~/q/into")
(file-operations-test:write! "~/q/a.txt" "~/q/b.txt" "~/q/c.txt" "~/q/full/inside.txt")
(file-operations-test:open! "~/q/")

(define (left) (list (files-test:folder-files "~/q") (files-test:folder-files "~/q/into") (file-operations-test:take-operations!)))

(test "C-g at the first question of D, R, C, + and make-file leaves every file as it was, and after-operation hears nothing"
  (file-operations-test:choose! "~/q/a.txt" "~/q/full")
  (for-each
    (lambda (keys first)
      (test-user:press! keys)
      (wait-for-question! first)
      (quit!)
      (check-equal? '(("a.txt" "b.txt" "c.txt" "full" "into") () ()) (left)))
    '("D" "R" "C" "+" "f")
    '("Trash * [2 files]? (yes or no) " "Move * [2 files] to: " "Copy * [2 files] to: " "Create folder: " "Create empty file: ")))

(test "the question for one file's target holds its name, so a name typed over it renames the file"
  (file-operations-test:choose! "~/q/c.txt")
  (test-user:press! "R")
  (wait-for-question! "Rename c.txt to: ")
  (check-equal? "~/q/c.txt" (minibuffer:input (minibuffer:current-prompt)))
  (test-user:press! "M-DEL M-DEL")
  (answer! "d.md")
  (check-equal? '("Moved 1 file") (file-operations-test:summary))
  (check-equal? '(("a.txt" "b.txt" "d.md" "full" "into") () ((rename ("~/q/c.txt" "~/q/d.md")))) (left)))

(test "C-g at Recursively trash keeps that folder and the files after it; after-operation hears of the files already trashed"
  (file-operations-test:choose! "~/q/a.txt" "~/q/full" "~/q/b.txt")
  (test-user:press! "D")
  (wait-for-question! "Trash * [3 files]? (yes or no) ")
  (answer! "yes")
  (wait-for-question! "Recursively trash full? (yes or no) ")
  (quit!)
  (check-equal? '(("b.txt" "d.md" "full" "into") () ((delete ("~/q/a.txt" #f)))) (left)))

(test "C-g at Overwrite keeps the target and the files after it"
  (files-test:write-text! "~/q/into/d.md" "old\n")
  (file-operations-test:choose! "~/q/b.txt" "~/q/d.md" "~/q/full")
  (test-user:press! "R")
  (wait-for-question! "Move * [3 files] to: ")
  (answer! "into/")
  (wait-for-question! "Overwrite ~/q/into/d.md? (y or n) ")
  (quit!)
  (check-equal? '(("d.md" "full" "into") ("b.txt" "d.md") ((rename ("~/q/b.txt" "~/q/into/b.txt")))) (left))
  (check-equal? "old\n" (files-test:read-text "~/q/into/d.md")))

(test "C-g at Recursive copies and at Create destination folder copies and makes nothing"
  (file-operations-test:choose! "~/q/full")
  (test-user:press! "C")
  (wait-for-question! "Copy full to: ")
  (answer! "2")
  (wait-for-question! "Recursive copies of full? (yes or no) ")
  (quit!)
  (options:set! file-operations:create-destination-folders (file-operations:folder-creation ask))
  (test-user:press! "C")
  (wait-for-question! "Copy full to: ")
  (answer! "/none/full")
  (wait-for-question! "Create destination folder ~/q/full/none/? (yes or no) ")
  (quit!)
  (options:unset! file-operations:create-destination-folders)
  (check-equal? '(("d.md" "full" "into") ("b.txt" "d.md") ()) (left)))
