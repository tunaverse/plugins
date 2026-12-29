#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (buffers) (document) (files) (files-test) (jobs) (denote notes)
        (only (host) host-set-modified-time!))

(options:set! denote/notes:folders '("~/n"))

(define (home name) (files-test:expand (string-append "~/n/" name)))

(define (write! name text) (files-test:write-text! (home name) text))

(define (titles notes) (map denote/notes:note-title notes))

(define (sorted strings) (list-sort string<? strings))

(define (paths) (sorted (map denote/notes:note-path (denote/notes:notes))))

(define (note name) (denote/notes:note-at (home name)))

(files-test:folder! "~/n")
(files-test:folder! "~/n/sub")
(write! "20240101T000000--first__b_a.md" "---\ntitle: \"The First\"\ndate: 2023-12-31T10:00:00+00:00\ntags: [\"z\"]\n---\n\n# Head\nSee [second](denote:20240102T000000).\n")
(write! "sub/20240102T000000--second-note.org" "#+title: \n\nplain\n")
(write! "20240103T000000.txt" "nothing but text [[denote:20240103T000000]]\n")
(write! "--no-identifier__k.pdf" "%PDF")
(write! "20240104T000000--secret.org.gpg" "#+title: leaked\n")
(write! ".20240105T000000--hidden.md" "x")
(write! "20240105T000000--backup.md~" "x")
(write! "plain.md" "x")
(files-test:folder! "~/n/.git")
(write! ".git/20240105T000000--in-git.md" "x")
(files-test:symlink! "~/n" "~/n/sub/loop")

(test "the index holds the notes and attachments of the note folders and their subfolders, a symbolic link loop listed once, and no hidden, backup or unnamed file"
  (denote/notes:refresh!)
  (check-equal? (sorted (map home '("--no-identifier__k.pdf" "20240101T000000--first__b_a.md" "20240103T000000.txt"
                                    "20240104T000000--secret.org.gpg" "sub/20240102T000000--second-note.org")))
                (paths)))

(test "a note's title is its front matter's, else its name's with spaces, else empty; an empty front matter title stays empty; keywords are the name's"
  (let ([first (note "20240101T000000--first__b_a.md")])
    (check-equal? "The First" (denote/notes:note-title first))
    (check-equal? '("b" "a") (denote/notes:note-keywords first))
    (check-equal? 'markdown-yaml (denote/notes:note-type first))
    (check-equal? "20240101T000000" (denote/notes:note-identifier first))
    (check-equal? 2023 (date-year (denote/notes:note-date first)))
    (check-equal? "# Head\nSee [second](denote:20240102T000000).\n" (denote/notes:note-head first))
    (check-equal? "Head" (cdr (assq 'heading (car (denote/notes:note-links first)))))
    (check-equal? (files-test:expand "~/n") (denote/notes:note-folder first)))
  (check-equal? "" (denote/notes:note-title (note "sub/20240102T000000--second-note.org")))
  (check-equal? "" (denote/notes:note-title (note "20240103T000000.txt")))
  (check-equal? #f (denote/notes:note-type (note "--no-identifier__k.pdf")))
  (check-equal? "no identifier" (denote/notes:note-title (note "--no-identifier__k.pdf")))
  (check-equal? #f (denote/notes:note-unsaved? (note "20240103T000000.txt")))
  (check-equal? "secret" (denote/notes:note-title (note "20240104T000000--secret.org.gpg")))
  (check-equal? "" (denote/notes:note-head (note "20240104T000000--secret.org.gpg"))))

(test "a note is found by its identifier and by its path, and notes are newest modified first"
  (check-equal? (home "sub/20240102T000000--second-note.org") (denote/notes:note-path (denote/notes:find "20240102T000000")))
  (check-equal? #f (denote/notes:find "19990101T000000"))
  (check-equal? #f (denote/notes:note-at (home "plain.md")))
  (let ([modified (map denote/notes:note-modified (denote/notes:notes))])
    (check-equal? modified (list-sort > modified))))

(test "notes modified at one time are listed in their paths' order"
  (let ([names '("sub/20240101T000001--c.md" "20240101T000003--b.md" "20240101T000002--a.md")])
    (for-each (lambda (name)
                (write! name "x")
                (check-equal? 0 (host-set-modified-time! (home name) 2000000000)))
              names)
    (denote/notes:refresh!)
    (check-equal? (map home '("20240101T000002--a.md" "20240101T000003--b.md" "sub/20240101T000001--c.md"))
                  (map denote/notes:note-path (list-head (denote/notes:notes) 3)))
    (for-each (lambda (name) (delete-file (home name))) names)
    (denote/notes:refresh!)))

(test "the links to a note are each other note's, not its own, and keywords are counted"
  (check-equal? (list (home "20240101T000000--first__b_a.md"))
                (map (lambda (pair) (denote/notes:note-path (car pair))) (denote/notes:backlinks "20240102T000000")))
  (check-equal? '() (denote/notes:backlinks "20240103T000000"))
  (check-equal? '(("a" . 1) ("b" . 1) ("k" . 1)) (denote/notes:keywords)))

(test "two files with one identifier are listed as duplicates, and a text note stands for the identifier"
  (write! "20240103T000000--attached__k.pdf" "%PDF")
  (denote/notes:refresh!)
  (check-equal? (list (list "20240103T000000" (home "20240103T000000--attached__k.pdf") (home "20240103T000000.txt")))
                (map (lambda (d) (cons (car d) (map denote/notes:note-path (cdr d)))) (denote/notes:duplicates)))
  (check-equal? (home "20240103T000000.txt") (denote/notes:note-path (denote/notes:find "20240103T000000")))
  (delete-file (home "20240103T000000--attached__k.pdf")))

(test "a file written, renamed or removed by another program is read again when its folder's watch says so"
  (write! "sub/20240106T000000--from-outside.md" "---\ntitle: Outside\n---\n")
  (test-runner:wait-for-value "Outside"
    (lambda () (let ([n (note "sub/20240106T000000--from-outside.md")]) (and n (denote/notes:note-title n)))))
  (write! "sub/20240106T000000--from-outside.md" "---\ntitle: Changed outside\n---\n")
  (test-runner:wait-for-value "Changed outside"
    (lambda () (denote/notes:note-title (note "sub/20240106T000000--from-outside.md"))))
  (files-test:folder! "~/n/sub/new")
  (write! "sub/new/20240107T000000--in-new-folder.md" "x")
  (test-runner:wait-until (lambda () (note "sub/new/20240107T000000--in-new-folder.md")))
  (delete-file (home "sub/new/20240107T000000--in-new-folder.md"))
  (test-runner:wait-until (lambda () (not (note "sub/new/20240107T000000--in-new-folder.md")))))

(test "an open note with unsaved edits counts as its buffer says, marked unsaved, and a saved one as its file says"
  (let ([b (files:visit (home "20240103T000000.txt"))])
    (buffers:replace! b 1 1 "title: Typed\n---\n")
    (let ([n (note "20240103T000000.txt")])
      (check-equal? "Typed" (denote/notes:note-title n))
      (check-equal? #t (denote/notes:note-unsaved? n))
      (check-equal? n (car (denote/notes:notes)))
      (check-equal? n (denote/notes:find "20240103T000000")))
    (files:save-buffer b)
    (let ([n (note "20240103T000000.txt")])
      (check-equal? "Typed" (denote/notes:note-title n))
      (check-equal? #f (denote/notes:note-unsaved? n)))
    (buffers:kill! b)))

(test "a note never saved is in the index"
  (let ([b (files:visit (home "20240108T000000--never-saved.md"))])
    (buffers:replace! b 1 1 "---\ntitle: Draft\n---\n")
    (check-equal? "Draft" (denote/notes:note-title (note "20240108T000000--never-saved.md")))
    (check (memp (lambda (n) (equal? "Draft" (denote/notes:note-title n))) (denote/notes:notes)))
    (buffers:set-modified! b #f)
    (buffers:kill! b)
    (check-equal? #f (note "20240108T000000--never-saved.md"))))

(test "in-folders? is true under a note folder, but not of what is excluded or hidden"
  (check (denote/notes:in-folders? (home "sub/x.md")))
  (check (denote/notes:in-folders? "~/n/x.md"))
  (check-equal? #f (denote/notes:in-folders? (files-test:expand "~/other/x.md")))
  (check-equal? #f (denote/notes:in-folders? (home ".git/x.md")))
  (options:set! denote/notes:excluded-folders '("sub") denote/notes:excluded-files '("20240103T000000.txt"))
  (check-equal? #f (denote/notes:in-folders? (home "sub/x.md")))
  (check-equal? #f (denote/notes:in-folders? (home "20240103T000000.txt")))
  (denote/notes:refresh!)
  (check-equal? (sorted (map home '("--no-identifier__k.pdf" "20240101T000000--first__b_a.md" "20240104T000000--secret.org.gpg")))
                (paths))
  (options:set! denote/notes:excluded-folders '() denote/notes:excluded-files '())
  (denote/notes:refresh!))

(test "a file that is not UTF-8 is read with replacement characters for the index, and its bytes are untouched"
  (files-test:write-bytes! (home "20240109T000000--latin.org") #vu8(35 43 116 105 116 108 101 58 32 99 97 102 233 10))
  (denote/notes:refresh!)
  (check-equal? "caf\xFFFD;" (denote/notes:note-title (note "20240109T000000--latin.org")))
  (check-equal? #vu8(35 43 116 105 116 108 101 58 32 99 97 102 233 10) (files-test:read-bytes (home "20240109T000000--latin.org")))
  (delete-file (home "20240109T000000--latin.org")))

(test "a file over 4 MiB is listed from its name only"
  (write! "20240110T000000--huge-file.md" (string-append "---\ntitle: Not read\n---\n" (make-string (* 4 1024 1024) #\x)))
  (denote/notes:refresh!)
  (let ([n (note "20240110T000000--huge-file.md")])
    (check-equal? "huge file" (denote/notes:note-title n))
    (check-equal? "" (denote/notes:note-head n)))
  (delete-file (home "20240110T000000--huge-file.md")))

(test "a file that cannot be read is listed from its name and said once"
  (files-test:take-said!)
  (files-test:write-text! "~/locked" "x")
  (chmod (files-test:expand "~/locked") 0)
  (files-test:symlink! "~/locked" "~/n/20240111T000000--unreadable.md")
  (denote/notes:refresh!)
  (denote/notes:refresh!)
  (check-equal? "unreadable" (denote/notes:note-title (note "20240111T000000--unreadable.md")))
  (check-equal? (list (string-append "Cannot read ~/n/20240111T000000--unreadable.md"))
                (filter (lambda (m) (not (string=? m "Reading notes…"))) (files-test:take-said!)))
  (delete-file (home "20240111T000000--unreadable.md")))

(test "a missing note folder gives no notes and says so, while the other folders count"
  (files-test:take-said!)
  (options:set! denote/notes:folders '("~/n" "~/missing"))
  (check (pair? (denote/notes:notes)))
  (check (member "No notes folder ~/missing/" (files-test:take-said!)))
  (files-test:folder! "~/missing")
  (files-test:write-text! "~/missing/20240112T000000--found.md" "x")
  (check (memp (lambda (n) (equal? "found" (denote/notes:note-title n))) (denote/notes:notes)))
  (options:set! denote/notes:folders '("~/n")))

(test "a note folder that is a symbolic link holds the notes visited through it"
  (files-test:folder! "~/real")
  (files-test:write-text! "~/real/20240113T000000--behind-a-link.md" "x\n")
  (files-test:symlink! "~/real" "~/linked")
  (options:set! denote/notes:folders '("~/linked"))
  (denote/notes:refresh!)
  (let ([b (files:visit "~/linked/20240113T000000--behind-a-link.md")])
    (buffers:replace! b 1 1 "---\ntitle: Seen\n---\n")
    (check-equal? '("Seen") (titles (denote/notes:notes)))
    (check-equal? (files-test:expand "~/linked/20240113T000000--behind-a-link.md")
                  (denote/notes:note-path (car (denote/notes:notes))))
    (buffers:set-modified! b #f)
    (buffers:kill! b))
  (options:set! denote/notes:folders '("~/n")))

(test "a scan asked for while one runs runs once more after it"
  (write! "20240114T000000--one.md" "x")
  (let ([first (spawn-task (lambda (restore) (denote/notes:refresh!)))])
    (write! "20240115T000000--two.md" "x")
    (denote/notes:refresh!)
    (check (note "20240115T000000--two.md"))
    (join-task first)))

(test "a quit while waiting for the index leaves the other callers waiting and served"
  (write! "20240116T000000--waited.md" "x")
  (let ([quit (spawn-task (lambda (restore) (denote/notes:refresh!)))]
        [other (spawn-task (lambda (restore) (denote/notes:refresh!) (and (note "20240116T000000--waited.md") 'served)))])
    (spawn-task (lambda (restore) (cancel-task quit 'quit)))
    (let-values ([(how detail) (join-task quit)])
      (check-equal? 'cancelled how))
    (let-values ([(how detail) (join-task other)])
      (check-equal? (list 'returned '(served)) (list how detail)))))

(test "a note saved while a scan runs stays listed when that scan ends"
  (let ([name "20240117T000000--saved-during.md"]
        [held '()]
        [hold? #f])
    ;; The scan's answers are kept back until the note has been saved.
    ;; Only the first job started while holding is held, the scan's.
    (define keep
      (case-lambda
        [(start worker input on-value on-end)
         (if hold?
             (begin
               (set! hold? #f)
               (start worker input
                 (lambda (value) (set! held (cons (lambda () (on-value value)) held)))
                 (lambda (ended) (set! held (cons (lambda () (on-end ended)) held)))))
             (start worker input on-value on-end))]
        [(start . arguments) (apply start arguments)]))
    (denote/notes:refresh!)
    (advice-add! jobs:start keep)
    (set! hold? #t)
    (let ([waiting (spawn-task (lambda (restore) (denote/notes:refresh!)))])
      (test-runner:wait-until (lambda () (and (pair? held) (procedure? (car held)) (>= (length held) 2))))
      (let ([b (files:visit (home name))])
        (buffers:replace! b 1 1 "x")
        (files:save-buffer b)
        (check (note name))
        (for-each (lambda (answer) (answer)) (reverse held))
        (check (note name))
        (join-task waiting)
        (buffers:kill! b)
        (delete-file (home name))))
    (advice-remove! jobs:start keep)))
