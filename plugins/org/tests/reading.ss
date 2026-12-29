#!tuna
(import (tuna) (test) (test-runner) (test-user) (org) (auto-mode) (files) (files-test) (layout) (views)
        (buffers) (document) (modes) (languages) (syntax) (syntax-highlighting) (chez-scheme) (options) (outline) (syntax-highlighting-test embedding))

(define (show text)
  (test-user:show! text #\@)
  (let ([b (views:buffer (layout:selected-view))])
    (modes:set-major-mode org:mode b)
    (test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (buffers:version b))))
    (test-user:settle)
    b))

(define (spans b key)
  (buffers:spans (buffers:layer b key) 0 (document:length (buffers:document b))))

(define (drawn face)
  (map test-user:element-text
       (filter (lambda (e) (equal? face (test-user:element-attribute e "data-face")))
               (test-user:elements-with (test-user:screen) "data-face"))))

(test "a visit shows both drawers, and a save changes no bytes, even with CRLF and no last newline"
  (let ([text "* Here\r\n:PROPERTIES:\r\n:KEY: café\r\n:END:\r\n:NOTES:\r\nstart\r\n:END:"])
    (files-test:write-text! "~/visit.ORG" text)
    (let ([b (files:visit (files-test:expand "~/visit.ORG"))])
      (layout:switch-to-buffer b)
      (check-equal? 'org:mode (modes:major-mode b))
      (check-equal? "org" (languages:of org:mode))
      (test-user:press! "C-l")
      (let ([lines (map test-user:element-text (test-user:elements (test-user:screen) "line"))])
        (check (member "start" lines))
        (check (member ":KEY: café" lines)))
      (files:save-buffer b)
      (check-equal? text (files-test:read-text "~/visit.ORG")))))

(test "the page keeps heading and link faces under emphasis and leaves every marker visible"
  (show "@#+title: Notes\n* TODO [#A] COMMENT A *red* /bird/ :trip:\n** DONE Home\n[[#id][*go*]] _here_ +gone+ ~foo~ =bar=\n")
  (check-equal? '("Notes") (drawn "org.title"))
  (check-equal? '("TODO") (drawn "org.todo"))
  (check-equal? '("DONE" "Home") (drawn "org.done"))
  (check-equal? '("[#A]") (drawn "org.priority"))
  (check-equal? '(":trip:") (drawn "org.tag"))
  (check (member "COMMENT" (drawn "org.keyword")))
  (check (member "*red*" (drawn "org.level-1")))
  (check-equal? '("*red*" "*go*") (drawn "markup.strong"))
  (check-equal? '("/bird/") (drawn "markup.italic"))
  (check-equal? "[[#id][*go*]]" (apply string-append (drawn "markup.link")))
  (check-equal? '("_here_") (drawn "markup.underline"))
  (check-equal? '("+gone+") (drawn "markup.strikethrough"))
  (check-equal? '("~foo~") (drawn "markup.raw"))
  (check-equal? '("=bar=") (drawn "org.verbatim")))

(test "task words follow local settings and a declaration anywhere overrides them"
  (let ([b (show "@* WAIT First\n* OK Last\n")])
    (define (names) (map outline:entry-name (outline:roots (outline:get b))))
    (check-equal? '("WAIT First" "OK Last") (names))
    (buffers:with-buffer b (options:set-local! org:todo-keywords '("WAIT" "|" "OK")))
    (test-runner:wait-until (lambda () (member "WAIT" (drawn "org.todo"))))
    (check-equal? '("First" "Last") (names))
    (check-equal? '("OK" "Last") (drawn "org.done"))
    (buffers:insert! b (- (document:length (buffers:document b)) 1) "#+TODO: NEXT(n) | WAIT(w)\n")
    (test-runner:wait-until (lambda () (member "WAIT" (drawn "org.done"))))
    (check-equal? '("First" "OK Last") (names))))

(test "dates, planning, properties, lists, counts, tables, rules, comments and all eight heading colours"
  (show "@* One\nSCHEDULED: <2027-01-05 Tue>\n:PROPERTIES:\n:KEY: Here\n:END:\n- [X] One :: two [1/2]\n- [-] [100%]\n- [ ] open\n- [x] text\n| a | b |\n|---+---|\n-----\n# hi\n** B\n*** C\n**** D\n***** E\n****** F\n******* G\n******** H\n********* I\n")
  (check-equal? '("SCHEDULED:" ":KEY:") (drawn "org.keyword"))
  (check-equal? '("<2027-01-05 Tue>") (drawn "org.date"))
  (check-equal? '(":PROPERTIES:" ":END:") (drawn "org.drawer"))
  (check-equal? '("Here") (drawn "org.value"))
  (check-equal? '("-" "-" "-" "-") (drawn "org.bullet"))
  (check-equal? '("[X]" "[-]" "[ ]") (drawn "org.checkbox"))
  (check-equal? '("One" "::") (drawn "markup.strong"))
  (check-equal? '("[1/2]") (drawn "org.todo"))
  (check-equal? '("[100%]") (drawn "org.done"))
  (check-equal? '("| a | b |" "|---+---|") (drawn "org.table"))
  (check-equal? '("-----") (drawn "org.rule"))
  (check-equal? '("# hi") (drawn "comment"))
  (for-each (lambda (i) (check (pair? (drawn (format "org.level-~a" i))))) '(1 2 3 4 5 6 7 8))
  (check (member "********* I" (drawn "org.level-1"))))

(test "literal contexts mask links and emphasis; an unfinished fence does not"
  (let ([b (show "@# [[https://example.org]]\n=see [[x][b]]= ~https://example.org~\n\\( *hidden* \\) src_x{ *hidden* }\n#+begin_example\n*hidden*\n#+end_example\n#+begin_src scheme\n*visible*\n")])
    (check-equal? '() (spans b org:links))
    (check-equal? '("*visible*") (drawn "markup.strong"))))

(test "embedded Scheme sees no common indentation or escaping commas; offsets still name the displayed source"
  (let* ([b (show "@  #+begin_src scheme\n    ,* hidden\n      ,#+title\n    (define (square x) (* x x))\n  #+end_src\n")]
         [span (car (spans b syntax-highlighting:embedded))])
    (check-equal? "scheme" (cdr (assq 'language (caddr span))))
    (check-equal? '((0 . 4) (4 . 5) (14 . 18) (20 . 21) (29 . 33)) (cdr (assq 'excluded (caddr span))))
    (test-runner:wait-until (lambda () (member "define" (drawn "keyword"))))
    (check-equal? '("  #+begin_src scheme" "  #+end_src") (drawn "org.delimiter"))
    (check-equal? '("square") (drawn "function"))))

(test "line comments do not start on keywords, mid-line or without a separator"
  (let* ([b (show "@#+title: Name\n# hi\n  #\n#word\nx # y\n\t#\ttext\n")] [doc (buffers:document b)])
    (check-equal? '("# hi" "#" "#\ttext")
      (map (lambda (l) (document:text doc (syntax:lexeme-start l) (syntax:lexeme-end l)))
           (filter (lambda (l) (eq? (syntax:lexeme-class l) (syntax:class comment)))
                   (syntax:lexemes b 0 (document:length doc)))))
    (test-user:press! "C-x C-;")
    (check-equal? "# #+title: Name\n|# hi\n  #\n#word\nx # y\n\t#\ttext\n" (test-user:text))
    (test-user:press! "C-p C-x C-;")
    (check-equal? "#+title: Name\n|# hi\n  #\n#word\nx # y\n\t#\ttext\n" (test-user:text)))
  (show "#+ti@tle: Name")
  (test-user:press! "M-;")
  (check-equal? "# |\n#+title: Name" (test-user:text)))

(test "deeply repeated emphasis does not stack identical faces"
  (let* ([stars (make-string 64 #\*)] [b (show (string-append "@" stars "word" stars))])
    (check (for-all (lambda (s) (equal? '(markup.strong) (cdr (assq 'face (caddr s)))))
                    (spans b syntax-highlighting:faces)))
    (check-equal? (string-append stars "word" stars) (apply string-append (drawn "markup.strong")))))

(test "M-; also starts separate comments at additional cursors without touching keywords"
  (let ([b (show "@first\n#+title: second")])
    (views:add-cursor! (layout:selected-view) 9)
    (test-user:press! "M-;")
    (check-equal? "# \nfirst\n# \n#+title: second" (document:text (buffers:document b)))))

(test "a missing Denote handler explains how to open note links"
  (show "@[[denote:20250101T080000]]")
  (check-equal? '("Load denote to open note links")
    (map condition-message (test-runner:reports-during (lambda () (test-user:press! "C-c C-o"))))))

(test "changing task words does not reread the input of other languages' highlighters"
  (let ([b (buffers:make "unrelated" "text")])
    (modes:set-major-mode syntax-highlighting-test/embedding:echo b)
    (test-runner:wait-until (lambda () (>= (length (syntax-highlighting-test/embedding:echoed)) 2)))
    (let ([before (syntax-highlighting-test/embedding:echoed)])
      (options:set! org:todo-keywords '("PLAN" "DONE"))
      (check-equal? before (syntax-highlighting-test/embedding:echoed)))))
