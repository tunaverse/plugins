#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (kill-ring) (buffers) (document) (views) (layout) (files) (ui) (file-operations)
        (file-tree) (files-test) (file-tree-test))

(define make! file-tree-test:make!)
(define wait-shown file-tree-test:wait-shown)
(define go! file-tree-test:go!)
(define press! file-tree-test:press!)
(define plant! file-tree-test:plant!)
(define open! file-tree-test:open!)
(define messages file-tree-test:messages)
(define said-after file-tree-test:said-after)
(define faded file-tree-test:faded)
(define at file-tree-test:at)
(define expand files-test:expand)

(options:set! ask:yes-or-no-reader (files-test:answer #t))
(options:set! ask:y-or-n-reader (files-test:answer #t))

(define tree (plant! "Move" '() '()))

(define (show! root expected)
  (buffers:with-buffer tree (options:set-local! file-tree:roots (list root)))
  (wait-shown tree expected))

;; The question comes once the disk has been looked at, after the keys
;; have settled.
(define (quit-at-question! keys)
  (let ([asked? #f])
    (options:set! ask:y-or-n-reader (lambda (question) (set! asked? #t) (raise (make-cancelled #f))))
    (press! keys)
    (test-runner:wait-until (lambda () asked?))
    (file-tree-test:quiet!)
    (options:set! ask:y-or-n-reader (files-test:answer #t))))

(test "C-y with nothing cut or copied says so"
  (check-equal? '("No files have been cut or copied") (messages (lambda () (press! "C-y")))))

(make! "~/m/to/" "~/m/a.txt" "~/m/b.txt" "~/m/c.txt")

(test "C-w fades the marked files and C-y moves them into the folder at point, their buffers with them"
  (show! "~/m" '("~/m/to" "~/m/a.txt" "~/m/b.txt" "~/m/c.txt"))
  (let ([visiting (files:visit (expand "~/m/a.txt"))])
    (go! "~/m/a.txt")
    (press! "m m")
    (check-equal? '("Paste to move 2 files") (said-after "C-w"))
    (check-equal? '("a.txt" "b.txt") (faded))
    (go! "~/m/to")
    (check-equal? '("Moved 2 files") (said-after "C-y"))
    (wait-shown tree '("~/m/to" "~/m/to/a.txt" "~/m/to/b.txt" "~/m/c.txt"))
    (check-equal? '("~/m/to/b.txt" "~/m/to/a.txt" ()) (list (at) (files:abbreviated-path (files:path visiting)) (faded)))
    (press! "U")))

(test "a second C-y copies the files the first moved, and on a file's row pastes beside the file"
  (go! "~/m/c.txt")
  (check-equal? '("Copied 2 files") (said-after "C-y"))
  (wait-shown tree '("~/m/to" "~/m/to/a.txt" "~/m/to/b.txt" "~/m/a.txt" "~/m/b.txt" "~/m/c.txt")))

(make! "~/k/one/" "~/k/two/" "~/k/a.txt")

(test "M-w leaves the file where it is and fades nothing, and each C-y copies it again"
  (show! "~/k" '("~/k/one" "~/k/two" "~/k/a.txt"))
  (go! "~/k/a.txt")
  (check-equal? '("Paste to copy a.txt") (said-after "M-w"))
  (check-equal? '() (faded))
  (for-each (lambda (folder) (go! folder) (check-equal? '("Copied 1 file") (said-after "C-y"))) '("~/k/one" "~/k/two"))
  (wait-shown tree '("~/k/one" "~/k/one/a.txt" "~/k/two" "~/k/two/a.txt" "~/k/a.txt")))

(test "a copy beside its original asks for a name, starting from the file's own"
  (let ([asked #f])
    (options:set! ask:file-name-reader (lambda (question . rest) (set! asked (cons question rest)) (expand "~/k/again.txt")))
    (go! "~/k/a.txt")
    (check-equal? '("Copied 1 file") (said-after "C-y"))
    (check-equal? (list "Copy a.txt to: " (expand "~/k/") "a.txt") asked)
    (file-tree-test:wait-at "~/k/again.txt")
    (check (files-test:exists? "~/k/a.txt"))))

(test "a cut file pasted where it is stays there, still cut"
  (go! "~/k/a.txt")
  (press! "C-w C-y")
  (check-equal? '(#t ("a.txt")) (list (files-test:exists? "~/k/a.txt") (faded))))

(test "C-g drops the cut, and a later cut or copy replaces an earlier one"
  (press! "C-g")
  (check-equal? '(() ("No files have been cut or copied")) (list (faded) (messages (lambda () (press! "C-y")))))
  (press! "C-w")
  (go! "~/k/again.txt")
  (press! "C-w")
  (check-equal? '("again.txt") (faded))
  (press! "M-w")
  (check-equal? '() (faded))
  (press! "C-g")
  (go! "~/k/one")
  (check-equal? '("Copied 1 file") (said-after "C-y")))

(make! "~/f/in/deep/x.txt" "~/f/in/y.txt" "~/f/out/" "~/f/z.txt")

(test "a folder is not pasted into itself or below, cut or copied"
  (show! "~/f" '("~/f/in" "~/f/out" "~/f/z.txt"))
  (open! tree "~/f/in" '("~/f/in" "~/f/in/deep" "~/f/in/y.txt" "~/f/out" "~/f/z.txt"))
  (for-each
    (lambda (key)
      (go! "~/f/in")
      (press! key)
      (for-each
        (lambda (path) (go! path) (check-equal? '("Cannot paste in into itself") (messages (lambda () (press! "C-y")))))
        '("~/f/in" "~/f/in/deep" "~/f/in/y.txt")))
    '("C-w" "M-w")))

(test "a cut folder fades what is in it, and moves as one with a marked file in it"
  (go! "~/f/in")
  (press! "m m")
  (check-equal? '("Paste to move in") (said-after "C-w"))
  (check-equal? '("in" "deep" "y.txt") (faded))
  (go! "~/f/out")
  (check-equal? '("Moved 1 file") (said-after "C-y"))
  (wait-shown tree '("~/f/out" "~/f/out/in" "~/f/out/in/deep" "~/f/out/in/y.txt" "~/f/z.txt"))
  (press! "U"))

(test "a top folder is neither cut nor copied, and C-y on it pastes into it"
  (buffers:with-buffer tree (options:set-local! file-tree:roots '("~/f/out" "~/k")))
  (wait-shown tree '("~/f/out" "~/f/out/in" "~/f/out/in/deep" "~/f/out/in/y.txt" "~/k" "~/k/one" "~/k/one/a.txt" "~/k/one/again.txt" "~/k/two" "~/k/two/a.txt"
                     "~/k/a.txt" "~/k/again.txt"))
  (go! "~/k")
  (for-each (lambda (key) (check-equal? '("Cannot operate on a root folder")  (messages (lambda () (press! key))))) '("C-w" "M-w"))
  (make! "~/f/out/new.txt")
  (test-runner:wait-until (lambda () (member "~/f/out/new.txt" (file-tree-test:shown tree))))
  (go! "~/f/out/new.txt")
  (press! "M-w")
  (go! "~/k")
  (check-equal? '("Copied 1 file") (said-after "C-y"))
  (file-tree-test:wait-at "~/k/new.txt"))

(test "C-y on a file of an only root pastes into the root, and so it does on the row that stands for an empty one; on a folder it pastes there"
  (make! "~/w/a.txt" "~/w/folder/" "~/none/")
  (show! "~/none" '("~/none"))
  (go! "~/none")
  (check-equal? '("Copied 1 file") (said-after "C-y"))
  (wait-shown tree '("~/none/new.txt"))
  (show! "~/w" '("~/w/folder" "~/w/a.txt"))
  (go! "~/w/a.txt")
  (check-equal? '("Copied 1 file") (said-after "C-y"))
  (wait-shown tree '("~/w/folder" "~/w/a.txt" "~/w/new.txt"))
  (delete-file (expand "~/w/a.txt"))
  (delete-file (expand "~/w/new.txt"))
  (wait-shown tree '("~/w/folder"))
  (go! "~/w/folder")
  (check-equal? '("Copied 1 file") (said-after "C-y"))
  (wait-shown tree '("~/w/folder" "~/w/folder/new.txt")))

(make! "~/g/to/" "~/g/gone.txt" "~/g/here.txt" "~/g/last.txt")

(test "a cut file that is gone fails alone, and then the files that moved are copied"
  (show! "~/g" '("~/g/to" "~/g/gone.txt" "~/g/here.txt" "~/g/last.txt"))
  (go! "~/g/gone.txt")
  (press! "m m C-w")
  (delete-file (expand "~/g/gone.txt"))
  (wait-shown tree '("~/g/to" "~/g/here.txt" "~/g/last.txt"))
  (press! "U")
  (go! "~/g/to")
  (check-equal? '("1 of 2 files failed: Cannot move gone.txt: failed for ~/g/gone.txt: no such file or directory") (said-after "C-y"))
  (wait-shown tree '("~/g/to" "~/g/to/here.txt" "~/g/last.txt"))
  (go! "~/g/last.txt")
  (check-equal? '("Copied 1 file") (said-after "C-y")))

(test "a paste that moves nothing leaves the files cut, for another folder"
  (make! "~/g/shut/")
  (wait-shown tree '("~/g/shut" "~/g/to" "~/g/to/here.txt" "~/g/here.txt" "~/g/last.txt"))
  (files-test:set-mode! "~/g/shut" #o500)
  (go! "~/g/last.txt")
  (press! "C-w")
  (go! "~/g/shut")
  (check-equal? '("1 of 1 file failed: Cannot move last.txt: failed for ~/g/last.txt: permission denied") (said-after "C-y"))
  (check-equal? '("last.txt") (faded))
  (go! "~/g/to")
  (check-equal? '("Moved 1 file") (said-after "C-y"))
  (wait-shown tree '("~/g/shut" "~/g/to" "~/g/to/here.txt" "~/g/to/last.txt" "~/g/here.txt")))

(test "a quit at the question to overwrite keeps the file cut, and one whose name was changed is still found"
  (make! "~/q/to/a.txt" "~/q/a.txt")
  (show! "~/q" '("~/q/to" "~/q/a.txt"))
  (go! "~/q/a.txt")
  (press! "C-w")
  (go! "~/q/to")
  (quit-at-question! "C-y")
  (check-equal? '("a.txt") (faded))
  (files:rename-file (expand "~/q/a.txt") (expand "~/q/b.txt"))
  (test-runner:wait-for-value '("b.txt") faded)
  (go! "~/q/to")
  (check-equal? '("Moved 1 file") (said-after "C-y"))
  (test-runner:wait-until (lambda () (files-test:exists? "~/q/to/b.txt"))))

(test "a quit part way leaves the file it moved to be copied, and the other where it was"
  (make! "~/p/to/b.txt" "~/p/a.txt" "~/p/b.txt")
  (show! "~/p" '("~/p/to" "~/p/a.txt" "~/p/b.txt"))
  (go! "~/p/a.txt")
  (press! "m m C-w U")
  (go! "~/p/to")
  (quit-at-question! "C-y")
  (wait-shown tree '("~/p/to" "~/p/to/a.txt" "~/p/to/b.txt" "~/p/b.txt"))
  (check-equal? '() (faded))
  (go! "~/p/b.txt")
  (check-equal? '("Copied 1 file") (said-after "C-y"))
  (wait-shown tree '("~/p/to" "~/p/to/a.txt" "~/p/to/b.txt" "~/p/a.txt" "~/p/b.txt")))

(make! "~/l/real/in.txt" "~/l/other/")
(files-test:symlink! "~/l/real" "~/l/link")

(test "files under a link are cut, faded and moved, and the link itself moves as a link"
  (show! "~/l" '("~/l/link" "~/l/other" "~/l/real"))
  (open! tree "~/l/link" '("~/l/link" "~/l/link/in.txt" "~/l/other" "~/l/real"))
  (open! tree "~/l/real" '("~/l/link" "~/l/link/in.txt" "~/l/other" "~/l/real" "~/l/real/in.txt"))
  (go! "~/l/link/in.txt")
  (press! "C-w")
  (check-equal? '("in.txt" "in.txt") (faded))
  (go! "~/l/other")
  (check-equal? '("Moved 1 file") (said-after "C-y"))
  (wait-shown tree '("~/l/link" "~/l/other" "~/l/other/in.txt" "~/l/real"))
  (go! "~/l/link")
  (press! "C-w")
  (go! "~/l/other")
  (check-equal? '("Moved 1 file") (said-after "C-y"))
  (test-runner:wait-until (lambda () (files-test:symlink? "~/l/other/link")))
  (check (files-test:exists? "~/l/real")))

(test "a link is not pasted into itself, though the disk would put it in the folder it leads to"
  (show! "~/l/other" '("~/l/other/link" "~/l/other/in.txt"))
  (open! tree "~/l/other/link" '("~/l/other/link" "~/l/other/in.txt"))
  (go! "~/l/other/link")
  (press! "C-w")
  (check-equal? '("Cannot paste link into itself") (messages (lambda () (press! "C-y")))))

(test "two trees share the files cut, and C-y in text pastes text"
  (make! "~/s/a.txt" "~/t/b.txt")
  (show! "~/s" '("~/s/a.txt"))
  (kill-ring:push! (list "killed"))
  (go! "~/s/a.txt")
  (press! "C-w")
  (let ([text (buffers:make "text" "")])
    (layout:switch-to-buffer text)
    (press! "C-y")
    (check-equal? "killed" (document:text (buffers:document text))))
  (let ([other (plant! "Other" '("~/t") '("~/t/b.txt"))])
    (check-equal? '("Moved 1 file") (said-after "C-y"))
    (wait-shown other '("~/t/a.txt" "~/t/b.txt"))))
