#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (files-test)
        (keys) (commands) (minibuffer) (completion) (completion-test picking) (completion-test sessions) (jump-history) (hooks) (tables)
        (buffer-picker) (denote) (denote notes) (denote picker) (denote-test commands))

(denote-test/commands:setup!)

(define (write! name title keywords extra)
  (denote-test/commands:write! name
    (string-append "---\ntitle:      \"" title "\"\ntags:       " keywords "\n---\n\n" extra)))

(write! "20240101T000000--reading-list__books.md" "Reading list" "[\"books\"]" "Unread books.\n")
(write! "20240102T000000--bicycle-repair__garage.md" "Bicycle repair" "[\"garage\"]" "Fix the chain.\n")
(files-test:folder! "~/n/home")
(write! "home/20240103T000000==1a--sourdough-log__baking_kitchen.md" "Sourdough log" "[\"baking\", \"kitchen\"]"
        "See [the list](denote:20240101T000000) and [gone](denote:19990101T000000).\n")
(denote-test/commands:write! "20240104T000000--secret.org.gpg" "cipher\n")

;; Newest modified first: the order the files are written in, a second apart.
(for-each (lambda (name seconds)
            (system (format "touch -d @~a '~a'" seconds (denote-test/commands:home name))))
          '("20240101T000000--reading-list__books.md" "20240102T000000--bicycle-repair__garage.md"
            "home/20240103T000000==1a--sourdough-log__baking_kitchen.md" "20240104T000000--secret.org.gpg")
          '(3000000 2000000 1000000 500000))

(denote/notes:refresh!)

(layout:switch-to-buffer (buffers:make "*start*" ""))

(define (session) (completion-test/picking:session))

(define (rows)
  (let ([s (session)])
    (completion-test/sessions:wait-matches s)
    (map (lambda (m) (list (completion:title s m) (completion:row-text s m) (completion:annotation s m)))
         (completion-test/sessions:matches s))))

(define (texts) (map cadr (rows)))

(define (name) (path-last (files:path (denote-test/commands:current))))

(define (start!) (layout:switch-to-buffer (buffers:find "*start*")))

(define (shown)
  (remp buffers:internal-name? (map (lambda (v) (buffers:name (views:buffer v))) (layout:views))))

(define (preview-buffers)
  (filter (lambda (b) (files:temporary? b)) (files:buffers)))

(test "denote:find lists each note's signature, title, keywords and date in columns, newest modified first, with its folder"
  (denote-test/commands:prompt-with "C-c n f")
  (check-equal? "Note: " (denote-test/commands:question))
  (check-equal?
    '("Reading list       #books            2024-01-01"
      "Bicycle repair     #garage           2024-01-02"
      "1a  Sourdough log  #baking #kitchen  2024-01-03"
      "secret                               2024-01-04")
    (texts))
  (check-equal? '(() () ((shadow . "home/")) ()) (map caddr (rows)))
  (denote-test/commands:quit!))

(test "denote:find matches words of title, keywords and date in any order, and RET visits the note, recording the place left"
  (start!)
  (denote-test/commands:prompt-with "C-c n f")
  (denote-test/commands:type! "kitchen sour")
  (check-equal? '("1a  Sourdough log  #baking #kitchen  2024-01-03" "kitchen sour") (texts))
  (denote-test/commands:finish! "RET" denote:find)
  (check-equal? "20240103T000000==1a--sourdough-log__baking_kitchen.md" (name))
  (test-user:press! "M-,")
  (check-equal? "*start*" (buffers:name (denote-test/commands:current))))

(test "the row's signature, keywords and date are drawn in denote's faces"
  (start!)
  (denote-test/commands:prompt-with "C-c n f")
  (denote-test/commands:type! "sour")
  (let* ([s (session)]
         [m (car (completion-test/sessions:matches s))])
    (check-equal? '((0 2 ((face . denote.signature))) (19 35 ((face . denote.keyword))) (37 47 ((face . denote.date))))
                  (completion:row-faces s m)))
  (denote-test/commands:quit!))

(test "denote's r in the actions on notes renames the note as denote:rename does, so it is not renamed as a plain file"
  (check (eq? denote:rename-note (keys:lookup-in (tables:ref completion:action-keymaps denote/picker:note #f) "r")))
  (check (memq completion:file-action-keymap (tables:ref completion:action-keymaps denote/picker:note #f))))

(test "the selection previews the note, and C-g closes what the preview opened"
  (start!)
  (for-each buffers:kill! (files:buffers))
  (start!)
  (denote-test/commands:prompt-with "C-c n f")
  (denote-test/commands:type! "bicycle")
  ;; A preview's buffer is called by the note's title too.
  (test-runner:wait-until (lambda () (member "Bicycle repair" (map buffers:name (preview-buffers)))))
  (check (pair? (preview-buffers)))
  (denote-test/commands:quit!)
  (test-runner:wait-until (lambda () (null? (files:buffers))))
  (check-equal? "*start*" (buffers:name (denote-test/commands:current))))

(test "C-u denote:find visits in another view"
  (start!)
  (denote-test/commands:prompt-with "C-u C-c n f")
  (denote-test/commands:type! "bicycle")
  (denote-test/commands:finish! "RET" denote:find)
  (check-equal? '("*start*" "Bicycle repair") (shown))
  (check-equal? "20240102T000000--bicycle-repair__garage.md" (name))
  (layout:reset-layout))

(test "the last row makes a note with the typed title, which denote:find then asks the other prompts for"
  (start!)
  (denote-test/commands:prompt-with "C-c n f")
  (denote-test/commands:type! "Bicycle repair two")
  (check-equal? '("Make a new note with this title") (map car (rows)))
  (denote-test/commands:press! "RET")
  (test-runner:wait-until (lambda () (equal? "Keywords: " (denote-test/commands:question))))
  (denote-test/commands:type! "garage")
  (denote-test/commands:finish! "RET" denote:find)
  (check-equal? "garage" (let ([n (name)]) (substring n (- (string-length n) 9) (- (string-length n) 3))))
  (check (buffers:modified? (denote-test/commands:current)))
  (buffers:set-modified! (denote-test/commands:current) #f)
  (buffers:kill! (denote-test/commands:current))
  (start!))

(test "the new note row stands beside notes that match, and M-RET takes the typed title though notes match"
  (start!)
  (denote-test/commands:prompt-with "C-c n f")
  (denote-test/commands:type! "list")
  (check-equal? '(#f "Make a new note with this title") (map car (rows)))
  (denote-test/commands:press! "M-RET")
  (test-runner:wait-until (lambda () (equal? "Keywords: " (denote-test/commands:question))))
  (denote-test/commands:quit!)
  (check-equal? "*start*" (buffers:name (denote-test/commands:current))))

(test "denote:find of an encrypted note says that it is not opened"
  (start!)
  (denote-test/commands:prompt-with "C-c n f")
  (denote-test/commands:type! "secret")
  (denote-test/commands:take-said!)
  (denote-test/commands:finish! "RET" denote:find)
  (check-equal? '("denote does not open encrypted notes") (denote-test/commands:take-said!))
  (check-equal? "*start*" (buffers:name (denote-test/commands:current))))

(test "denote:find-keyword asks for a keyword of the notes, then one of its notes"
  (start!)
  (denote-test/commands:prompt-with "C-c n k")
  (check-equal? "Keyword: " (denote-test/commands:question))
  (check-equal? '("baking" "books" "garage" "kitchen") (texts))
  (check-equal? '(((shadow . "1 note")) ((shadow . "1 note")) ((shadow . "1 note")) ((shadow . "1 note")))
                (map caddr (rows)))
  (denote-test/commands:type! "gar")
  (denote-test/commands:press! "RET")
  (test-runner:wait-until (lambda () (equal? "Note: " (denote-test/commands:question))))
  (check-equal? '("Bicycle repair  #garage  2024-01-02") (texts))
  (denote-test/commands:finish! "RET" denote:find-keyword)
  (check-equal? "20240102T000000--bicycle-repair__garage.md" (name)))

(test "denote:search searches the notes' text once three characters are typed, the newest note first, under its title and date"
  (start!)
  (denote-test/commands:write! "plain.md" "chain\n")
  (denote-test/commands:prompt-with "C-c n s")
  (check-equal? "Search notes: " (denote-test/commands:question))
  (denote-test/commands:type! "th")
  (check-equal? '() (texts))
  (denote-test/commands:press! "C-a C-k")
  (denote-test/commands:type! "the")
  (check-equal? '(("Sourdough log  2024-01-03" "6:See [the list](denote:20240101T000000) and [gone](denote:19990101T000000).")
                  ("Bicycle repair  2024-01-02" "6:Fix the chain."))
                (map (lambda (row) (list (car row) (cadr row))) (rows)))
  (denote-test/commands:type! "#chain")
  (check-equal? '("6:Fix the chain.") (texts))
  (denote-test/commands:finish! "RET" denote:search)
  (check-equal? "20240102T000000--bicycle-repair__garage.md" (name))
  (check-equal? 6 (document:line (buffers:document (denote-test/commands:current)) (views:point (layout:selected-view))))
  (delete-file (denote-test/commands:home "plain.md")))

(test "without rg denote:search says so"
  (start!)
  (options:set! grep/search:command-line '("no-such-rg"))
  (denote-test/commands:take-said!)
  (denote-test/commands:finish! "C-c n s" denote:search)
  (check-equal? '("denote:search needs rg") (denote-test/commands:take-said!))
  (options:unset! grep/search:command-line))

(test "denote:find-linked lists the notes that link here and the notes linked from here"
  (denote-test/commands:visit! "20240101T000000--reading-list__books.md")
  (denote-test/commands:prompt-with "C-c n o")
  (check-equal? "Linked note: " (denote-test/commands:question))
  (check-equal? '(("Links here" "1a  Sourdough log  #baking #kitchen  2024-01-03")) (map (lambda (r) (list (car r) (cadr r))) (rows)))
  (denote-test/commands:finish! "RET" denote:find-linked)
  (check-equal? "20240103T000000==1a--sourdough-log__baking_kitchen.md" (name))
  (denote-test/commands:prompt-with "C-c n o")
  (check-equal? '("Links from here") (map car (rows)))
  (denote-test/commands:quit!))

(test "denote:find-linked says when the buffer is no note, or has no links"
  (start!)
  (denote-test/commands:take-said!)
  (denote-test/commands:finish! "C-c n o" denote:find-linked)
  (check-equal? '("Not a note") (denote-test/commands:take-said!))
  (denote-test/commands:visit! "20240102T000000--bicycle-repair__garage.md")
  (denote-test/commands:finish! "C-c n o" denote:find-linked)
  (check-equal? '("No links to or from this note") (denote-test/commands:take-said!)))

(test "a link at point is a target of the notes' actions, and its l links to it"
  (denote-test/commands:visit! "20240102T000000--bicycle-repair__garage.md")
  (let ([b (denote-test/commands:current)])
    (buffers:replace! b (- (document:length (buffers:document b)) 1) (- (document:length (buffers:document b)) 1)
                      "[x](denote:20240101T000000)")
    (views:set-point! (layout:selected-view) (- (document:length (buffers:document b)) 3))
    (let ([target (exists (lambda (entry) (entry (layout:selected-view))) (hooks:entries completion:target-finders))])
      (check-equal? denote/picker:note (completion:target-category target))
      (check-equal? (denote-test/commands:home "20240101T000000--reading-list__books.md") (completion:target-value target))
      (check-equal? "Reading list" (completion:target-text target)))
    (check (eq? denote:link (keys:lookup-in (tables:ref completion:action-keymaps denote/picker:note #f) "l")))
    (buffers:set-modified! b #f)
    (buffers:kill! b)))

(test "denote/picker:buffer-source lists the open note buffers under Notes, hidden until narrowed with n"
  (for-each (lambda (b) (buffers:set-modified! b #f) (buffers:kill! b)) (files:buffers))
  (start!)
  (denote-test/commands:visit! "20240101T000000--reading-list__books.md")
  (denote-test/commands:visit! "20240102T000000--bicycle-repair__garage.md")
  (start!)
  (options:set! buffer-picker:sources (list denote/picker:buffer-source))
  (denote-test/commands:prompt-with "C-x b")
  (check-equal? '("Bicycle repair" "Reading list") (texts))
  (check-equal? '("Notes" "Notes") (map car (rows)))
  (denote-test/commands:quit!)
  (options:set! buffer-picker:sources (list (lambda (view) (buffer-picker:buffers #f)) denote/picker:buffer-source))
  (denote-test/commands:prompt-with "C-x b")
  (check (not (member "Notes" (map car (rows)))))
  (test-user:type! "n ")
  (check-equal? '("Bicycle repair" "Reading list") (texts))
  (denote-test/commands:quit!)
  (options:unset! buffer-picker:sources))
