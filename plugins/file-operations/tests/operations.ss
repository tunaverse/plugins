#!tuna
(import (tuna) (test) (test-runner) (test-user) (eval-test caught-reports) (hooks) (options) (tables) (ask) (keys) (document) (buffers)
        (views) (layout) (layout-split) (modes) (files attributes) (files) (kill-ring) (files-test) (files-test trash) (file-operations)
        (file-operations-test))

(define asked-and-said file-operations-test:asked-and-said)

(define (answer-files! path) (options:set! ask:file-name-reader (files-test:answer path)))

(options:set! ask:yes-or-no-reader (files-test:answer #t))

(files-test:folder! "~/ops")
(file-operations-test:write! "~/ops/a.txt" "~/ops/b.txt" "~/ops/c.txt")
(files-test:folder! "~/ops/full")
(file-operations-test:write! "~/ops/full/inside.txt")

(test "in a view whose mode has no path finder, each command that acts on chosen paths says so in one sentence, and does nothing"
  (layout:switch-to-buffer (buffers:make "plain" "text\n"))
  (for-each (lambda (command) (keys:bind! keys:global "C-c x" command)
              (check-equal? '("no files to act on here") (file-operations-test:refusal "C-c x")))
            (list file-operations:delete file-operations:rename file-operations:copy file-operations:copy-names-as-kill))
  (keys:unbind! keys:global "C-c x")
  (check-equal? '(() ()) (list (files-test:questions) (file-operations-test:take-operations!))))

(test "a finder serves its mode and the modes derived from it, and gets the prefix argument; chosen-paths takes one of its own"
  (file-operations-test:choose! "~/ops/a.txt")
  (file-operations-test:open! "~/ops/" file-operations-test:derived-mode)
  (check-equal? (list (files-test:expand "~/ops/a.txt")) (file-operations:chosen-paths (layout:selected-view) 3))
  (check-equal? 3 (file-operations-test:chosen-with))
  (file-operations-test:said "C-u 0 w")
  (check-equal? 0 (file-operations-test:chosen-with))
  (check-raises assertion-violation? (file-operations:chosen-paths (layout:selected-view) "three")))

(test "M-x offers the commands on chosen paths in a view whose mode has a path finder, and only there"
  (define (offered) (map (lambda (command) (modes:command-for-view? command (layout:selected-view)))
                      (list file-operations:delete file-operations:copy file-operations:make-folder)))
  (check-equal? '(#t #t #t) (offered))
  (layout:switch-to-buffer (buffers:find "plain"))
  (check-equal? '(#f #f #t) (offered)))

(file-operations-test:open! "~/ops/")

(test "D asks with deletion-confirmer, moves the chosen path to the trash and tells after-operation"
  (check-equal? '(("Trash a.txt? ") ("Trashed 1 file")) (asked-and-said "D"))
  (check-equal? '(#f #t ((delete ("~/ops/a.txt" #f))))
    (list (files-test:exists? "~/ops/a.txt") (files-test/trash:holds? "a.txt") (file-operations-test:take-operations!))))

(define shown-while-asking #f)

(define (note-deletions question)
  (set! shown-while-asking
    (let ([names (buffers:find " *Deletions*")])
      (and names (pair? (views:showing names)) (document:text (buffers:document names)))))
  ((files-test:answer #t) question))

(test "several paths are named in *Deletions* while it asks; a folder that holds files is asked about, as recursive-deletes is top"
  (file-operations-test:choose! "~/ops/b.txt" "~/ops/full")
  (options:set! file-operations:deletion-confirmer note-deletions)
  (check-equal? '(("Trash * [2 files]? " "Recursively trash full? ") ("Trashed 2 files")) (asked-and-said "D"))
  (check-equal? '("b.txt\nfull\n" #f ("c.txt") ((delete ("~/ops/b.txt" #f) ("~/ops/full" #f))))
    (list shown-while-asking (buffers:find " *Deletions*") (files-test:folder-files "~/ops") (file-operations-test:take-operations!)))
  (options:unset! file-operations:deletion-confirmer))

(test "with recursive-deletes never, a folder that holds files is refused; the other paths are done, and only they reach after-operation"
  (files-test:folder! "~/ops/keep")
  (file-operations-test:write! "~/ops/keep/inside.txt" "~/ops/gone.txt")
  (file-operations-test:choose! "~/ops/keep" "~/ops/gone.txt")
  (options:set! file-operations:recursive-deletes (file-operations:recursion never))
  (check-equal? '(("Trash * [2 files]? ") ("1 of 2 files failed: Cannot trash keep: it holds files")) (asked-and-said "D"))
  (check-equal? '(("c.txt" "keep") ((delete ("~/ops/gone.txt" #f))))
    (list (files-test:folder-files "~/ops") (file-operations-test:take-operations!)))
  (options:unset! file-operations:recursive-deletes))

(test "a folder the user declines to delete is named apart, and after-operation is not called when nothing was done"
  (file-operations-test:choose! "~/ops/keep")
  (options:set! ask:yes-or-no-reader (files-test:replies #t #f))
  (check-equal? '(("Trash keep? " "Recursively trash keep? ") ("Trashed 0 files; declined keep")) (asked-and-said "D"))
  (options:set! ask:yes-or-no-reader (files-test:answer #f))
  (check-equal? '(("Trash keep? ") ("(No deletions performed)")) (asked-and-said "D"))
  (check-equal? '(#t ()) (list (files-test:exists? "~/ops/keep/inside.txt") (file-operations-test:take-operations!)))
  (options:set! ask:yes-or-no-reader (files-test:answer #t)))

(test "with files:delete-by-moving-to-trash? #f, D's questions say delete, and the files are gone outright"
  (options:set! files:delete-by-moving-to-trash? #f)
  (check-equal? '(("Delete keep? " "Recursively delete keep? ") ("Deleted 1 file")) (asked-and-said "D"))
  (check-equal? '(#f #f ((delete ("~/ops/keep" #f))))
    (list (files-test:exists? "~/ops/keep") (files-test/trash:holds? "keep") (file-operations-test:take-operations!)))
  (options:unset! files:delete-by-moving-to-trash?))

(test "the question names how several files were chosen: the count typed, else *, or what the caller gives, which is a mark or a count; it counts the files, though the count took more rows"
  (file-operations-test:write! "~/ops/d.txt")
  (file-operations-test:choose! "~/ops/c.txt" "~/ops/d.txt")
  (options:set! file-operations:deletion-confirmer (files-test:answer #f))
  (for-each file-operations-test:said '("D" "2 D" "- 2 D" "C-u D"))
  (let ([paths (map files-test:expand '("~/ops/c.txt" "~/ops/d.txt"))])
    (file-operations:delete paths #\D)
    (file-operations:delete paths 2)
    (file-operations:delete paths 5)
    (file-operations:delete paths -5)
    (for-each (lambda (chosen-by) (check-raises assertion-violation? (file-operations:delete paths chosen-by))) '("D" 0 #f)))
  (check-equal? '("Trash * [2 files]? " "Trash [next 2 files]? " "Trash [next -2 files]? " "Trash * [2 files]? "
                  "Trash D [2 files]? " "Trash [next 2 files]? " "Trash [next 2 files]? " "Trash [next -2 files]? ")
    (files-test:questions))
  (options:unset! file-operations:deletion-confirmer))

(define c (files:visit "~/ops/c.txt"))

(define started '())

(test "R and C on one file start with its name in its own folder, whichever is current; on several, in the current folder"
  (options:set! ask:file-name-reader
    (lambda (question folder . initial) (set! started (cons (cons (files:abbreviated-path folder) initial) started)) "~/ops/none/"))
  (files-test:folder! "~/elsewhere")
  (file-operations-test:write! "~/elsewhere/far.txt")
  (for-each
    (lambda (paths)
      (apply file-operations-test:choose! paths)
      (file-operations-test:refusal "R")
      (file-operations-test:refusal "C"))
    '(("~/ops/c.txt") ("~/elsewhere/far.txt") ("~/ops/c.txt" "~/elsewhere/far.txt")))
  (check-equal? '(("~/ops/" "c.txt") ("~/ops/" "c.txt") ("~/elsewhere/" "far.txt") ("~/elsewhere/" "far.txt") ("~/ops/") ("~/ops/"))
    (reverse started)))

(test "the name left as it is changes nothing on the disk and asks nothing, for a rename and a copy, of a file, a folder that holds files and a link to one"
  (options:set! ask:file-name-reader (lambda (question folder name) (string-append folder name)))
  (files-test:folder! "~/ops/holds")
  (file-operations-test:write! "~/ops/holds/inside.txt")
  (files-test:symlink! "~/ops/holds" "~/ops/to-holds")
  (for-each
    (lambda (path)
      (file-operations-test:choose! path)
      (let ([name (path-last path)])
        (check-equal? (list (list '() (list (format "~a is already there: nothing moved" name)))
                            (list '() (list (format "~a is already there: nothing copied" name))))
          (list (asked-and-said "R") (asked-and-said "C")))))
    '("~/ops/c.txt" "~/ops/holds" "~/ops/to-holds"))
  (check-equal? '(("c.txt" "d.txt" "holds" "to-holds") "c.txt\n" ())
    (list (files-test:folder-files "~/ops") (files-test:read-text "~/ops/c.txt") (file-operations-test:take-operations!))))

(test "R renames the chosen path; a buffer visiting it follows, and after-operation gets where it was and where it is"
  (file-operations-test:choose! "~/ops/c.txt")
  (answer-files! "~/ops/z.txt")
  (check-equal? '(("Rename c.txt to: ") ("Moved 1 file")) (asked-and-said "R"))
  (check-equal? (list "z.txt" (files-test:expand "~/ops/z.txt") '((rename ("~/ops/c.txt" "~/ops/z.txt"))))
    (list (buffers:name c) (files:path c) (file-operations-test:take-operations!))))

(test "after-operation names a file under a linked folder by its true path"
  (files-test:symlink! "~/ops" "~/link")
  (file-operations-test:choose! "~/link/z.txt")
  (answer-files! "~/link/y.txt")
  (file-operations-test:said "R")
  (file-operations-test:choose! "~/ops/y.txt")
  (answer-files! "~/ops/z.txt")
  (file-operations-test:said "R")
  (check-equal? '((rename ("~/ops/z.txt" "~/ops/y.txt")) (rename ("~/ops/y.txt" "~/ops/z.txt"))) (file-operations-test:take-operations!)))

(test "one file into its own folder, or to its name through a link, is left alone; among several it fails and the others are done"
  (file-operations-test:choose! "~/ops/z.txt")
  (for-each
    (lambda (target)
      (answer-files! target)
      (check-equal? '("z.txt is already there: nothing moved") (file-operations-test:said "R"))
      (check-equal? '("z.txt is already there: nothing copied") (file-operations-test:said "C")))
    '("~/ops/" "~/ops/z.txt" "~/link/z.txt"))
  (file-operations-test:choose! "~/ops/z.txt" "~/elsewhere/far.txt")
  (answer-files! "~/ops/")
  (check-equal? '("1 of 2 files failed: Cannot copy z.txt to itself") (file-operations-test:said "C"))
  (check-equal? '("1 of 2 files failed: Cannot move z.txt to itself; declined far.txt")
    (begin (options:set! ask:y-or-n-reader (files-test:answer #f)) (file-operations-test:said "R")))
  (check-equal? '((copy ("~/elsewhere/far.txt" "~/ops/far.txt"))) (file-operations-test:take-operations!))
  (files-test:questions))

(test "several paths move into a folder; an existing target is asked about, and one declined is named apart and stays"
  (files-test:folder! "~/ops/into")
  (files-test:write-text! "~/ops/into/d.txt" "old\n")
  (file-operations-test:choose! "~/ops/d.txt" "~/ops/z.txt")
  (answer-files! "~/ops/into/")
  (options:set! ask:y-or-n-reader (files-test:answer #f))
  (check-equal? '(("Move * [2 files] to: " "Overwrite ~/ops/into/d.txt? ") ("Moved 1 file; declined d.txt")) (asked-and-said "R"))
  (check-equal? '("old\n" #t #t ((rename ("~/ops/z.txt" "~/ops/into/z.txt"))))
    (list (files-test:read-text "~/ops/into/d.txt") (files-test:exists? "~/ops/d.txt") (files-test:exists? "~/ops/into/z.txt")
          (file-operations-test:take-operations!))))

(define (modified path) (file-attributes-modified (read-file-attributes (files-test:expand path))))

(test "C copies, keeping the modification time, and a folder with everything in it after asking, as recursive-copies is top"
  (file-operations-test:choose! "~/ops/d.txt")
  (answer-files! "~/ops/e.txt")
  (check-equal? '(("Copy d.txt to: ") ("Copied 1 file")) (asked-and-said "C"))
  (check (= (modified "~/ops/d.txt") (modified "~/ops/e.txt")))
  (file-operations-test:choose! "~/ops/into")
  (answer-files! "~/ops/into2")
  (check-equal? '(("Copy into to: " "Recursive copies of into? ") ("Copied 1 file")) (asked-and-said "C"))
  (check-equal? '(("d.txt" "z.txt") ((copy ("~/ops/d.txt" "~/ops/e.txt")) (copy ("~/ops/into" "~/ops/into2"))))
    (list (files-test:folder-files "~/ops/into2") (file-operations-test:take-operations!)))
  (options:set! ask:yes-or-no-reader (files-test:answer #f))
  (answer-files! "~/ops/into3")
  (check-equal? '(("Copy into to: " "Recursive copies of into? ") ("Copied 0 files; declined into")) (asked-and-said "C"))
  (options:set! ask:yes-or-no-reader (files-test:answer #t)))

(test "R onto a file another buffer visits is refused before Overwrite is asked, and nothing moves"
  (let ([e (files:visit "~/ops/e.txt")])
    (file-operations-test:choose! "~/ops/d.txt")
    (answer-files! "~/ops/e.txt")
    (check-equal? '(("Rename d.txt to: ") ("1 of 1 file failed: Cannot move d.txt: another buffer visits e.txt")) (asked-and-said "R"))
    (check-equal? (list #t (files-test:expand "~/ops/e.txt")) (list (files-test:exists? "~/ops/d.txt") (files:path e)))
    (buffers:kill! e)))

(test "C of a link onto a folder fails after Overwrite, and the folder keeps its files"
  (files-test:symlink! "elsewhere" "~/ops/l")
  (files-test:folder! "~/dst")
  (files-test:folder! "~/dst/l")
  (file-operations-test:write! "~/dst/l/precious.txt")
  (file-operations-test:choose! "~/ops/l")
  (answer-files! "~/dst/")
  (options:set! ask:y-or-n-reader (files-test:answer #t))
  (let ([result (asked-and-said "C")])
    (check-equal? '("Copy l to: " "Overwrite ~/dst/l? ") (car result))
    (check-equal? "1 of 1 file failed: Cannot copy l: " (substring (caadr result) 0 35)))
  (check (files-test:exists? "~/dst/l/precious.txt")))

(test "C of a folder into a folder inside it fails, naming the target from the folder's own"
  (files-test:folder! "~/ops/into/inner")
  (file-operations-test:choose! "~/ops/into")
  (answer-files! "~/ops/into/inner/copy")
  (check-equal? '(("Copy into to: " "Recursive copies of into? ") ("1 of 1 file failed: Cannot copy into into its own folder into/inner/copy"))
    (asked-and-said "C"))
  (check (not (files-test:exists? "~/ops/into/inner/copy"))))

(test "R or C of several files into a path that is not a folder says so, naming it"
  (file-operations-test:choose! "~/ops/d.txt" "~/ops/e.txt")
  (answer-files! "~/ops/d.txt")
  (check-equal? '("~/ops/d.txt is not a folder") (file-operations-test:refusal "C")))

(test "a path given by code that is no path, or none at all, raises before anything is asked"
  (files-test:questions)
  (for-each (lambda (thunk) (check-raises assertion-violation? (thunk)))
    (list (lambda () (file-operations:delete '() #\*)) (lambda () (file-operations:delete-permanently '() #\*))
          (lambda () (file-operations:delete-permanently '("/a") "D")) (lambda () (file-operations:rename '(1) "~/x")) (lambda () (file-operations:copy '(1) "~/x"))
          (lambda () (file-operations:copy '("/a") 1)) (lambda () (file-operations:make-folder 1)) (lambda () (file-operations:make-file 1))
          (lambda () (file-operations:copy-names-as-kill "a"))))
  (check-equal? '() (files-test:questions)))

(test "R and C of several files show their names while they ask for the target, and take them away when answered"
  (let ([names #f])
    (options:set! ask:file-name-reader
      (lambda (question folder)
        (set! names (document:text (buffers:document (buffers:find " *Marked Files*"))))
        "~/dst/"))
    (file-operations-test:said "C")
    (check-equal? '("d.txt\ne.txt\n" #f ("d.txt" "e.txt" "l"))
      (list names (buffers:find " *Marked Files*") (files-test:folder-files "~/dst")))))

(test "w copies the names to the kill ring, and with 0 the whole paths; C-u chooses as no prefix does"
  (file-operations-test:said "w")
  (check-equal? "d.txt e.txt" (kill-ring:text (kill-ring:current)))
  (file-operations-test:said "0 w")
  (check-equal? (string-append (files-test:expand "~/ops/d.txt") " " (files-test:expand "~/ops/e.txt")) (kill-ring:text (kill-ring:current)))
  (file-operations-test:said "C-u w")
  (check-equal? #f (file-operations-test:chosen-with)))

(define others #f)

(define (start-of-copy)
  (options:set! ask:file-name-reader
    (lambda (question folder . initial) (set! others (cons (files:abbreviated-path folder) initial)) "~/ops/none/"))
  (file-operations-test:refusal "C")
  others)

(test "target-in-other-view? starts in the folder of the first view after the selected one, going round, whose mode has a finder, with one file's name"
  (options:set! file-operations:target-in-other-view? #t)
  (check-equal? '("~/ops/") (start-of-copy))
  (layout-split:split-right #f)
  (layout-split:split-right #f)
  (let ([ops (views:buffer (layout:selected-view))])
    (layout:other-view 1)
    (layout:switch-to-buffer (buffers:make "no finder" ""))
    (layout:other-view 1)
    (file-operations-test:open! "~/dst/" file-operations-test:derived-mode)
    (layout:select! (find (lambda (view) (eq? (views:buffer view) ops)) (layout:views)))
    (check-equal? '("~/dst/") (start-of-copy))
    (file-operations-test:choose! "~/ops/d.txt")
    (check-equal? '("~/dst/" "d.txt") (start-of-copy))
    (options:unset! file-operations:target-in-other-view?)
    (check-equal? '("~/ops/" "d.txt") (start-of-copy))))

(define told '())

(define (note-first operation pairs) (set! told (cons (files-test:take-said!) told)))

(define (raising operation pairs) (error 'raising "an entry's own trouble"))

(test "after-operation runs before the summary, and an entry that raises is reported and stops neither the others nor the summary"
  (hooks:add! file-operations:after-operation raising -10)
  (hooks:add! file-operations:after-operation note-first)
  (file-operations-test:take-operations!)
  (file-operations-test:choose! "~/ops/e.txt")
  (let ([said #f])
    (check-equal? '("an entry's own trouble")
      (map condition-message (eval-test/caught-reports:during (lambda () (set! said (file-operations-test:said "D"))))))
    (check-equal? '((()) ("Trashed 1 file") ((delete ("~/ops/e.txt" #f)))) (list told said (file-operations-test:take-operations!))))
  (hooks:remove! file-operations:after-operation raising)
  (hooks:remove! file-operations:after-operation note-first))
