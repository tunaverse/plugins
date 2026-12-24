#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (hooks) (options) (ask) (commands) (buffers) (views) (layout)
        (layout-split) (keys) (minibuffer) (completion) (files) (file-operations) (undo) (dired) (dired-test) (files-test trash))

(define (lines) (dired-test:shown-lines))

(define (asked-and-said keys) (let ([said (dired-test:press-for-message! keys)]) (list (dired-test:questions) said)))

(define (answer-files! path) (options:set! ask:file-name-reader (dired-test:answer path)))

(for-each (lambda (name) (dired-test:touch! (string-append "ops/" name) "x\n")) '("a.txt" "b.txt" "c.txt" "full/inside.txt"))

(define b (dired:visit (dired-test:home-path "ops")))

(layout:switch-to-buffer b)

(options:set! ask:yes-or-no-reader (dired-test:answer #t))

(test "D, S-<delete>, R, C, + and w in a listing are file-operations' commands, which act on dired:operation-paths"
  (check-equal? '(file-operations:delete file-operations:delete-permanently file-operations:rename file-operations:copy file-operations:make-folder
                  file-operations:copy-names-as-kill)
    (map (lambda (key) (commands:command-name (keys:lookup-in (list dired:keymap) key))) '("D" "S-<delete>" "R" "C" "+" "w")))
  (dired-test:goto! "a.txt")
  (check-equal? (dired:operation-paths (dired-test:view) 2) (file-operations:chosen-paths (dired-test:view) 2)))

(define %rename (begin (load-shared-object #f) (foreign-procedure "rename" (string string) int)))

(define lines-at-summary #f)

(define (note-lines text) (set! lines-at-summary (lines)))

(test "D moves the entry at point to the trash; its line is gone before the summary is shown"
  (dired-test:goto! "a.txt")
  (let ([write (ask:message-writer)])
    (options:set! ask:message-writer (lambda (text) (note-lines text) (write text)))
    (check-equal? '(("Trash a.txt? ") "Trashed 1 file") (asked-and-said "D"))
    (options:set! ask:message-writer write))
  (check-equal? '(#f #t ("  ." "  .." "  b.txt" "  c.txt" "  full"))
    (list (dired-test:exists? "ops/a.txt") (files-test/trash:holds? "a.txt") lines-at-summary)))

(test "D of the marked entries leaves the one that failed listed, with its mark"
  (options:set! file-operations:recursive-deletes (file-operations:recursion never))
  (dired-test:goto! "c.txt")
  (test-user:press! "m m")
  (check-equal? '(("Trash * [2 files]? ") "1 of 2 files failed: Cannot trash full: it holds files") (asked-and-said "D"))
  (check-equal? '("  ." "  .." "  b.txt" "* full") (lines))
  (options:unset! file-operations:recursive-deletes))

(test "D on an entry whose file is already gone takes its line away, and says why it failed"
  (dired-test:touch! "ops/gone.txt" "g\n")
  (dired-test:press-until-read! "g")
  (delete-file (dired-test:home-path "ops/gone.txt"))
  (dired-test:goto! "gone.txt")
  (test-user:press! "U")
  (dired-test:questions)
  (check-equal? '(("Trash gone.txt? ") "1 of 1 file failed: Cannot trash gone.txt: failed for ~/ops/gone.txt: no such file or directory")
    (asked-and-said "D"))
  (check-equal? '("  ." "  .." "  b.txt" "  full") (lines))
  (dired-test:goto! "full")
  (test-user:press! "m"))

(test "x moves the entries flagged D to the trash after asking, naming the flag for several, and says so when none are"
  (check-equal? "(No deletions requested)" (dired-test:press-for-message! "x"))
  (for-each (lambda (name) (dired-test:touch! (string-append "ops/" name) "x\n")) '("x.txt" "y.txt" "z.txt"))
  (dired-test:press-until-read! "g")
  (dired-test:goto! "x.txt")
  (test-user:press! "d d")
  (check-equal? '(("Trash D [2 files]? ") "Trashed 2 files") (asked-and-said "x"))
  (check-equal? '(("  ." "  .." "  b.txt" "* full" "  z.txt") #t #t) (list (lines) (files-test/trash:holds? "x.txt") (files-test/trash:holds? "y.txt")))
  (test-user:press! "U"))

(test "x with files:delete-by-moving-to-trash? #f, and S-<delete> always, delete outright; S-<delete> acts on the marked entries"
  (for-each (lambda (name) (dired-test:touch! (string-append "ops/" name) "x\n")) '("m1.txt" "m2.txt" "m3.txt"))
  (dired-test:press-until-read! "g")
  (dired-test:goto! "m1.txt")
  (test-user:press! "d")
  (options:set! files:delete-by-moving-to-trash? #f)
  (check-equal? '(("Delete m1.txt? ") "Deleted 1 file") (asked-and-said "x"))
  (options:unset! files:delete-by-moving-to-trash?)
  (dired-test:goto! "m2.txt")
  (test-user:press! "m m")
  (check-equal? '(("Delete * [2 files] permanently? ") "Deleted 2 files") (asked-and-said "S-<delete>"))
  (check-equal? '(("  ." "  .." "  b.txt" "  full" "  z.txt") (#f #f #f))
    (list (lines) (map files-test/trash:holds? '("m1.txt" "m2.txt" "m3.txt"))))
  (test-user:press! "U"))

(test "R renames the entry at point, which keeps its mark, and point follows the file"
  (dired-test:goto! "z.txt")
  (test-user:press! "m")
  (dired-test:goto! "z.txt")
  (answer-files! "~/ops/a.txt")
  (check-equal? '(("Rename z.txt to: ") "Moved 1 file") (asked-and-said "R"))
  (check-equal? '(("  ." "  .." "* a.txt" "  b.txt" "  full") "a.txt") (list (lines) (dired-test:point-name))))

(define into #f)

(test "several entries moved into a folder show in that folder's listing with their marks; one declined stays, marked"
  (dired-test:touch! "ops/into/b.txt" "old\n")
  (set! into (dired:visit (dired-test:home-path "ops/into")))
  (dired-test:press-until-read! "g")
  (dired-test:goto! "b.txt")
  (test-user:press! "m")
  (answer-files! "~/ops/into/")
  (options:set! ask:y-or-n-reader (dired-test:answer #f))
  (check-equal? '(("Move * [2 files] to: " "Overwrite ~/ops/into/b.txt? ") "Moved 1 file; declined b.txt") (asked-and-said "R"))
  (check-equal? '(("  ." "  .." "* a.txt" "  b.txt") ("  ." "  .." "* b.txt" "  full" "  into")) (list (dired-test:lines into) (lines))))

(test "a file moved keeps its mark though both listings are read again before the operation ends"
  (dired-test:touch! "ops/a.txt" "new\n")
  (dired-test:press-until-read! "g")
  (dired-test:goto! "a.txt")
  (test-user:press! "m")
  (dired-test:touch! "ops/early/b.txt" "old\n")
  (let ([early (dired:visit (dired-test:home-path "ops/early"))])
    (answer-files! "~/ops/early/")
    (options:set! ask:y-or-n-reader (lambda (question) (dired:refresh b) (dired:refresh early) #t))
    (check-equal? "Moved 2 files" (dired-test:press-for-message! "R"))
    (check-equal? '("  ." "  .." "* a.txt" "* b.txt") (dired-test:lines early))
    (buffers:kill! early)))

(test "a file moved by a version control system slower than the next read of its listing keeps its mark"
  (dired-test:touch! "ops/slow.txt" "s\n")
  (dired-test:press-until-read! "g")
  (dired-test:goto! "slow.txt")
  (test-user:press! "m")
  (dired-test:goto! "slow.txt")
  (let ([renamer (lambda (from to) (%rename from to) (dired:refresh b) #t)])
    (hooks:add! files:renamers renamer)
    (options:set! file-operations:rename-through-version-control? #t)
    (answer-files! "~/ops/slow2.txt")
    (check-equal? "Moved 1 file" (dired-test:press-for-message! "R"))
    (options:unset! file-operations:rename-through-version-control?)
    (hooks:remove! files:renamers renamer))
  (check (member "* slow2.txt" (lines)))
  (delete-file (dired-test:home-path "ops/slow2.txt"))
  (dired-test:press-until-read! "g"))

(test "C marks the copies C and leaves the marks of the files copied"
  (dired-test:touch! "ops/w.txt" "w\n")
  (dired-test:press-until-read! "g")
  (dired-test:goto! "w.txt")
  (test-user:press! "m")
  (dired-test:goto! "w.txt")
  (dired-test:questions)
  (answer-files! "~/ops/v.txt")
  (check-equal? '(("Copy w.txt to: ") "Copied 1 file") (asked-and-said "C"))
  (check-equal? '(("  ." "  .." "  early" "  full" "  into" "C v.txt" "* w.txt") "v.txt") (list (lines) (dired-test:point-name)))
  (test-user:press! "U"))

(test "+ puts point on the first folder made, and a file made shows with point on it"
  (answer-files! "~/ops/made/deeper")
  (dired-test:press-until! "+" (lambda () (equal? "made" (dired-test:point-name))))
  (check-equal? '("Create folder: ") (dired-test:questions))
  (answer-files! "~/ops/empty.txt")
  (keys:bind! dired:keymap "c f" file-operations:make-file)
  (dired-test:press-until! "c f" (lambda () (equal? "empty.txt" (dired-test:point-name))))
  (keys:unbind! dired:keymap "c f")
  (check-equal? '("  ." "  .." "  early" "  empty.txt" "  full" "  into" "  made" "  v.txt" "  w.txt") (lines)))

(test "a listing of the folder above a destination folder made shows it, while point stays in the listing of the files"
  (options:set! file-operations:create-destination-folders (file-operations:folder-creation always))
  (dired-test:folder! "other")
  (let ([other (dired:visit (dired-test:home-path "other"))])
    (dired-test:goto! "w.txt")
    (answer-files! "~/other/new/deeper/")
    (check-equal? "Copied 1 file" (dired-test:press-for-message! "C"))
    (check-equal? '(("  ." "  .." "  new") "w.txt") (list (dired-test:lines other) (dired-test:point-name)))
    (answer-files! "~/ops/new/")
    (check-equal? "Copied 1 file" (dired-test:press-for-message! "C"))
    (check-equal? (list #t "w.txt") (list (and (member "  new" (lines)) #t) (dired-test:point-name))))
  (options:unset! file-operations:create-destination-folders))

(test "point stays on the file when its destination folder was made in the same listing and the copy failed"
  (options:set! file-operations:create-destination-folders (file-operations:folder-creation always)
                file-operations:recursive-copies (file-operations:recursion never))
  (dired-test:goto! "full")
  (answer-files! "~/ops/unfilled/")
  (check-equal? "1 of 1 file failed: Cannot copy full: it holds files" (dired-test:press-for-message! "C"))
  (check-equal? '(#t "full") (list (and (member "  unfilled" (lines)) #t) (dired-test:point-name)))
  (options:unset! file-operations:create-destination-folders)
  (options:unset! file-operations:recursive-copies))

(test "with file-operations:target-in-other-view?, R and C start in the folder of the first listing in the views after the selected one, going round"
  (let ([started #f])
    (define (start-of-copy name)
      (dired-test:goto! name)
      (dired-test:press-for-message! "C")
      started)
    (options:set! ask:file-name-reader
      (lambda (question folder name) (set! started (files:abbreviated-path folder)) (string-append "~/ops/into/copy-of-" name)))
    (options:set! file-operations:target-in-other-view? #t)
    (layout-split:split-right #f)
    (layout:switch-to-buffer into)
    (layout:other-view 1)
    (check-equal? "~/ops/into/" (start-of-copy "w.txt"))
    (dired-test:touch! "ops/third/t.txt" "t\n")
    (layout-split:split-right #f)
    (layout:switch-to-buffer (dired:visit (dired-test:home-path "ops/third")))
    (check-equal? '("~/ops/into/" "~/ops/third/" "~/ops/")
      (map files:abbreviated-path (filter values (map (lambda (v) (dired:folder (views:buffer v))) (layout:views)))))
    (for-each (lambda (folder) (layout:select! (find (lambda (v) (equal? (dired:folder (views:buffer v)) folder)) (layout:views))))
              (map dired-test:home-path '("ops/" "ops/into/" "ops/third/")))
    (check-equal? "~/ops/" (start-of-copy "t.txt"))
    (options:unset! file-operations:target-in-other-view?)))

(test "C-g at a later question leaves the listing as the disk is: the entries already deleted are gone"
  (options:unset! ask:yes-or-no-reader)
  (dired-test:touch! "quit/a.txt" "a\n")
  (dired-test:touch! "quit/full/inside.txt" "i\n")
  (dired-test:touch! "quit/z.txt" "z\n")
  (options:set! file-operations:deletion-confirmer (dired-test:answer #t))
  (layout:switch-to-buffer (dired:visit (dired-test:home-path "quit")))
  (test-user:press! "t")
  (dired-test:press-until! "D" minibuffer:current-prompt)
  (dired-test:press-until! "C-g" (lambda () (equal? '("  ." "  .." "* full" "* z.txt") (lines))))
  (check-equal? '(#f #t) (map dired-test:exists? '("quit/a.txt" "quit/z.txt")))
  (options:unset! file-operations:deletion-confirmer)
  (options:set! ask:yes-or-no-reader (dired-test:answer #t))
  (dired-test:questions))

(test "C-u D, R and C act on the entry at point even with others marked; C-u w names the marked entries"
  (dired-test:touch! "ops/pick/a.txt" "a\n")
  (dired-test:touch! "ops/pick/b.txt" "b\n")
  (dired-test:touch! "ops/pick/c.txt" "c\n")
  (layout:switch-to-buffer (dired:visit (dired-test:home-path "ops/pick")))
  (dired-test:goto! "b.txt")
  (test-user:press! "m")
  (dired-test:goto! "a.txt")
  (check-equal? '(("Trash a.txt? ") "Trashed 1 file") (asked-and-said "C-u D"))
  (check-equal? '("  ." "  .." "* b.txt" "  c.txt") (lines))
  (dired-test:goto! "c.txt")
  (answer-files! "~/ops/pick/d.txt")
  (check-equal? '(("Rename c.txt to: ") "Moved 1 file") (asked-and-said "C-u R"))
  (check-equal? '("  ." "  .." "* b.txt" "  d.txt") (lines))
  (dired-test:goto! "d.txt")
  (answer-files! "~/ops/pick/e.txt")
  (check-equal? '(("Copy d.txt to: ") "Copied 1 file") (asked-and-said "C-u C"))
  (check-equal? '("  ." "  .." "* b.txt" "  d.txt" "C e.txt") (lines))
  (dired-test:goto! "d.txt")
  (check-equal? "b.txt" (dired-test:press-for-message! "C-u w")))

(test "dired:operation-paths takes a prefix argument of its own, so a command whose C-u means something else asks for the marked entries"
  (check-equal? '("d.txt")
    (parameterize ([commands:prefix-argument '-]) (map path-last (dired:operation-paths (dired-test:view)))))
  (check-equal? '("b.txt")
    (parameterize ([commands:prefix-argument '(4)]) (map path-last (dired:operation-paths (dired-test:view) #f))))
  (check-equal? '("d.txt") (map path-last (dired:operation-paths (dired-test:view) '(4)))))

(test "D, C and R on . or .. say they cannot operate on them, and ask nothing"
  (dired-test:touch! "ops/dots/a.txt" "a\n")
  (layout:switch-to-buffer (dired:visit (dired-test:home-path "ops/dots")))
  (dired-test:questions)
  (dired-test:goto! ".")
  (check-equal? '("Cannot operate on . or .." 1) (dired-test:refused "D"))
  (check-equal? '("Cannot operate on . or .." 1) (dired-test:refused "C"))
  (dired-test:goto! "..")
  (check-equal? '("Cannot operate on . or .." 1) (dired-test:refused "R"))
  (check-equal? '(() ("  ." "  .." "  a.txt")) (list (dired-test:questions) (lines))))

(test "a count acts on that many entries from point, or before it, and the question says so"
  (for-each (lambda (name) (dired-test:touch! (string-append "ops/dots/" name) "x\n")) '("b.txt" "c.txt" "d.txt"))
  (dired-test:press-until-read! "g")
  (options:set! file-operations:deletion-confirmer (dired-test:answer #f))
  (dired-test:goto! "c.txt")
  (dired-test:press-for-message! "2 D")
  (dired-test:goto! "d.txt")
  (dired-test:press-for-message! "- 2 D")
  (check-equal? '("Trash [next 2 files]? " "Trash [next -2 files]? ") (dired-test:questions))
  (options:unset! file-operations:deletion-confirmer))
