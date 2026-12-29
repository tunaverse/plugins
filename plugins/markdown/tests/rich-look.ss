#!tuna
(import (tuna) (test) (test-user) (test-runner) (buffers) (document) (views) (layout) (commands) (options) (files) (auto-mode) (modes) (faces) (ask) (kill-ring)
        (markdown) (markdown-test source) (markdown-test commands) (views-test page))

(options:set! ask:message-writer (lambda (text) (void)))

(define (visit! name text)
  (let ([path (string-append (getenv "HOME") "/" name)])
    (call-with-output-file path (lambda (p) (put-string p text)) 'replace)
    (files:visit path)))

(define (settings v) (views:with-view v (list (views:hide-markup?) (views:text-face) (views:text-width))))

(define rich (list #t faces:variable-pitch 80))
(define raw '(#f #f #f))

(define (settings-of b) (settings (views:make b)))

(test "a file opens in the rich view, and a buffer that visits none opens raw"
  (check-equal? rich (settings-of (visit! "rich.md" "# H\n")))
  (check-equal? raw (settings-of (markdown-test/source:markdown-buffer "none" "# H\n")))
  (check-equal? raw (settings-of (visit! "rich.txt" "# H\n"))))

(test "markdown:rich-view? off opens files raw, and markdown:rich-view-width is the width it takes"
  (options:set! markdown:rich-view? #f)
  (check-equal? raw (settings-of (visit! "off.md" "# H\n")))
  (options:unset! markdown:rich-view?)
  (options:set! markdown:rich-view-width #f)
  (check-equal? (list #t faces:variable-pitch #f) (settings-of (visit! "wide.md" "# H\n")))
  (options:unset! markdown:rich-view-width))

(test "the command turns all of the rich view off and on in its view alone"
  (let* ([b (visit! "both.md" "# H\n")] [v (views:make b)] [w (views:make b)])
    (define (toggle!) (views:with-view v (commands:run markdown:toggle-rich-view)))
    (toggle!)
    (check-equal? (list raw rich) (map settings (list v w)))
    (toggle!)
    (check-equal? (list rich rich) (map settings (list v w)))))

(define (attributes line names) (map (lambda (name) (test-user:element-attribute line name)) names))

(define (lines v)
  (filter (lambda (l) (equal? "line" (test-user:element-attribute l "class")))
          (test-user:elements (views-test/page:element-for-no-client v) "line")))

;; Each line of TEXT as a view draws it, with its cursor at |: its text
;; and what NAMES say of it.
(define (drawn text names)
  (let ([b (markdown-test/commands:show! text #\@)])
    (views:set-option! (layout:selected-view) views:hide-markup? #t)
    (map (lambda (l) (cons (test-user:element-text l) (attributes l names))) (lines (layout:selected-view)))))

(define (line-faces text) (drawn text '("data-line-face")))

(test "a heading's lines take its face, code, front matter and a table the code font"
  (check-equal? '(("" #f) ("H" "markup.heading.2") ("" #f) ("S" "markup.heading.1") ("===" "markup.heading.1") ("" #f))
    (line-faces "@\n## H\n\nS\n===\n"))
  (check-equal? '(("---" "fixed-pitch") ("k: v" "fixed-pitch") ("---" "fixed-pitch") ("" #f))
    (map (lambda (l) (list (car l) (cadr l))) (line-faces "---\nk: v\n---\n@")))
  (check-equal? '(("" #f) ("| *a* | b |" "fixed-pitch") ("|-----|---|" "fixed-pitch") ("" #f) ("c" #f) ("" #f))
    (cons '("" #f) (line-faces "| *a* | b |\n|-----|@---|\n\nc\n"))))

(test "a raw view of the buffer draws none of it"
  (drawn "@\n# H\n" '())
  (check-equal? '(("" #f) ("# H" #f) ("" #f))
    (map (lambda (l) (cons (test-user:element-text l) (attributes l '("data-line-face")))) (lines (views:make (views:buffer (layout:selected-view)))))))

(define (texts text) (map car (drawn text '())))

(test "a code block hides its fences and keeps their lines, until a cursor is on a line of the block"
  (check-equal? '("a" "" "x" "" "" "b" "") (texts "a@\n```scheme\nx\n\n```\nb\n"))
  (check-equal? '("a" "```scheme" "x" "" "```" "b" "") (texts "a\n```scheme\nx@\n\n```\nb\n"))
  (check-equal? '("a" "```scheme" "x" "" "```" "b" "") (texts "a\n@```scheme\nx\n\n```\nb\n"))
  (check-equal? '("a" "```scheme" "x" "" "```" "b" "") (texts "a\n```scheme\nx\n\n```@\nb\n"))
  (check-equal? '(("a" #f) ("" "markup.raw.block") ("x" "markup.raw.block") ("" "markup.raw.block") ("" "markup.raw.block") ("b" #f) ("" #f))
    (line-faces "a@\n```scheme\nx\n\n```\nb\n"))
  (check-equal? '(("• a" #f) ("  " "markup.raw.block") ("  x" "markup.raw.block") ("  " "markup.raw.block") ("@" #f))
    (append (list-head (line-faces "- a\n  ```\n  x\n  ```\n@") 4) '(("@" #f)))))

(test "a quote's lines have a bar for each quote they are in and hide each >, which shows on the cursor's line"
  (check-equal? '(("a" "markup.quote") ("" "markup.quote") ("b" "markup.quote markup.quote.2") ("c" "markup.quote markup.quote.2 markup.quote.3") ("" #f))
    (line-faces "> a\n>\n>> b\n> > > c\n@"))
  (check-equal? '("a" "> > b" "") (texts "> a\n> > b@\n"))
  (check-equal? '("a" "b" "" "") (texts "> a\nb\n\n@")))

(test "a callout is a quote with its kind named in its colour, whose tag shows on the cursor's line"
  (define (named text) (drawn text '("data-line-face")))
  (check-equal? '(("Note" "markdown.callout.note markup.quote") ("a" "markdown.callout.note markup.quote") ("" #f)) (named "> [!NOTE]\n> a\n@"))
  (check-equal? '(("Bug" "markdown.callout markup.quote") ("" #f)) (named "> [!BUG]\n@"))
  (check-equal? '(("a" "markup.quote") ("" "markup.quote") ("Tip" "markup.quote markup.quote.2") ("" #f)) (named "> a\n>\n> > [!TIP]\n@"))
  (check-equal? '("Bug two" "") (texts "> [!bug] two\n@"))
  (check-equal? '("> [!NOTE]" "a" "") (texts "> [!NOTE@]\n> a\n"))
  (check-equal? '("[!NOTE]" "") (texts "[!NOTE]\n@"))
  (drawn "> [!TIP]\n@" '())
  (check-equal? '("Tip") (map test-user:element-text
                           (filter (lambda (e) (equal? "markdown.callout.tip" (test-user:element-attribute e "data-face")))
                                   (test-user:elements-with (views-test/page:element-for-no-client (layout:selected-view)) "data-face")))))

(define (indents text) (drawn text '("data-wrap-indent")))

(test "a list line's wrapped rows start under its text, past its marker, its box and what it is indented by"
  (check-equal? '(("• a" "2") ("  b" "2") ("  • c" "4") ("    d" "4") ("e" #f) ("" #f)) (indents "- a\n  b\n  - c\n    d\ne\n@"))
  (check-equal? '(("10. a" "4") (" b" "2") ("" #f)) (indents "10. a\n- [ ] b\n@"))
  (check-equal? '(("• a" "2") ("   b" "4") ("  • c" "4") ("1.  d" "5") ("" #f)) (indents "- a\n  - [ ] b\n  - c\n1. [ ] d\n@"))
  (check-equal? '(("• a" "2") ("  b" "2") ("" #f)) (indents "> - a\n>   b\n@"))
  (check-equal? '(("• a" "2") ("  " #f) ("      x" #f) ("  " #f) ("" #f)) (indents "- a\n  ```\n      x\n  ```\n@")))

(test "a rule is drawn as a line, until the cursor is on it"
  (check-equal? '("" "" "" "") (texts "@\n***\n\n"))
  (check-equal? 1 (length (test-user:elements (views-test/page:element-for-no-client (layout:selected-view)) "markdown-rule")))
  (check-equal? '("" "* * *" "" "") (texts "\n* * *@\n\n")))

(test "a view switched to raw or rich shows other buffers as they are"
  (let ([v (views:make (visit! "one.md" "# H\n"))])
    (views:with-view v (commands:run markdown:toggle-rich-view))
    (views:set-buffer! v (visit! "two.md" "# H\n"))
    (check-equal? rich (settings v))
    (views:set-buffer! v (visit! "one.md" "# H\n"))
    (check-equal? raw (settings v))))

(define (settle!) (markdown-test/commands:quiet (views:buffer (layout:selected-view))))

(define (boxes)
  (map (lambda (e) (and (test-user:element-attribute e "checked") #t))
       (filter (lambda (e) (equal? "checkbox" (test-user:element-attribute e "type")))
               (test-user:elements-with (views-test/page:element-for-no-client (layout:selected-view)) "type"))))

(test "a list's -, * or + is drawn as a bullet but at the cursor, a number as it is, and a task's as its box alone"
  (check-equal? '("• a" "" "• b" "" "• c" "" "1. d" "") (texts "- a\n\n* b\n\n+ c\n\n1. d\n@"))
  (check-equal? '("- a" "• b" "") (texts "@- a\n- b\n"))
  (check-equal? '("- a" "• b" "") (texts "-@ a\n- b\n"))
  (check-equal? '("• a" "• b" "") (texts "- @a\n- b\n"))
  (check-equal? '(" a" " b" "") (texts "- [ ] a\n- [x] b\n@"))
  (check-equal? '(#f #t) (boxes))
  (check-equal? '("1.  a" "") (texts "1. [X] a\n@"))
  (check-equal? '(#t) (boxes)))

(test "a task's box is a box at whichever side the cursor is; a click checks it, DEL after it leaves a list item, and typing one makes one"
  (for-each (lambda (text) (check-equal? '(" a" "") (texts text)) (check-equal? '(#f) (boxes)))
    '("@- [ ] a\n" "- [ ]@ a\n" "- [ ] @a\n"))
  (test-user:click-element! (car (test-user:elements (test-user:screen (test-user:client)) "markdown-box")))
  (markdown-test/commands:quiet (views:buffer (layout:selected-view)))
  (check-equal? '("- [x] a\n" (#t)) (list (document:text (buffers:document (views:buffer (layout:selected-view)))) (boxes)))
  (for-each
    (lambda (text left)
      (check-equal? left (begin (texts text) (test-user:press! "DEL") (settle!) (markdown-test/commands:marked-text #\@))))
    '("- [ ]@ a\n" "- [ ] @Paint\n" "- x\n  * [x]  @Paint\n" "1. [ ] @a\n" "- [ ] @\n" "- [ ] a@\n" "a [ ] @b\n")
    '("- @a\n" "- @Paint\n" "- x\n  * @Paint\n" "1. @a\n" "- @\n" "- [ ] @\n" "a [ ]@b\n"))
  (check-equal? "- [ ]@Paint\n"
    (begin (texts "- [ ] @Paint\n") (views:set-option! (layout:selected-view) views:hide-markup? #f) (test-user:press! "DEL") (markdown-test/commands:marked-text #\@)))
  (check-equal? '("- [ ] @a\n" (#f))
    (begin (texts "- @a\n") (test-user:press! "[ SPC ] SPC") (markdown-test/commands:quiet (views:buffer (layout:selected-view)))
      (list (markdown-test/commands:marked-text #\@) (boxes)))))

(define (cells)
  (map (lambda (e) (cons (test-user:element-text e) (attributes e '("role" "data-align"))))
       (test-user:elements (views-test/page:element-for-no-client (layout:selected-view)) "rich-text-table-cell")))

(test "a table is drawn as one, its cells' styles and alignment with it, until a cursor is on one of its lines"
  (check-equal? 3 (length (drawn "| a | b |\n|:-:|--:|\n| *c* | `d\\|e` |\n\n@" '())))
  (check-equal? '(("a" "columnheader" "center") ("b" "columnheader" "right") ("c" "cell" "center") ("d|e" "cell" "right")) (cells))
  (check-equal? 1 (length (test-user:elements (views-test/page:element-for-no-client (layout:selected-view)) "rich-text-emphasis")))
  (check-equal? '("| a | b |" "|---|---|" "| *c* | |" "" "") (texts "| a | b |\n|---|---|\n| *c* |@ |\n\n")))

(test "one without outer pipes, with empty, missing or more cells, is drawn too; one in a quote or a list, and one too long, is text"
  (texts "a | b\n--|--\n1 |\n | 2\n1 | 2 | 3\n\n@")
  (check-equal? '("a" "b" "1" "" "2" "" "1" "2") (map car (cells)))
  (check-equal? '("| a |" "|---|" "| b |" "") (texts "> | a |\n> |---|\n> | b |\n@"))
  (check-equal? '(("• x" #f) ("" #f) ("  | a |" "fixed-pitch") ("  |---|" "fixed-pitch") ("" #f)) (line-faces "- x\n\n  | a |\n  |---|\n@"))
  (texts (string-append "| a |\n|---|\n" (apply string-append (map (lambda (i) "| b |\n") (iota 201))) "@"))
  (check-equal? '() (cells)))

(define (cell-element k) (list-ref (test-user:elements (test-user:screen (test-user:client)) "markdown-cell") k))

(test "a click on a cell shows the table's text with the cursor at the cell's"
  (define (clicked k)
    (texts "| a | *b* |\n|---|---|\n| c |  |\n\nx@\n")
    (test-user:click-element! (cell-element k))
    (list (length (cells)) (markdown-test/commands:marked-text #\@)))
  (check-equal? '(0 "| a | @*b* |\n|---|---|\n| c |  |\n\nx\n") (clicked 1))
  (check-equal? '(0 "| a | *b* |\n|---|---|\n| @c |  |\n\nx\n") (clicked 2))
  (check-equal? '(0 "| a | *b* |\n|---|---|\n| c | @ |\n\nx\n") (clicked 3)))

(test "a press on a link in a table follows it, and an edit above leaves the cells' places right"
  (texts "# To\n\n| [b](#to) | c |\n|---|---|\n\nx@\n")
  (test-user:click-element! (car (test-user:elements (test-user:screen (test-user:client)) "ui-link")))
  (test-runner:wait-until (lambda () (< (views:point (layout:selected-view)) 6)))
  (texts "@\n\n| b | c |\n|---|---|\n")
  (test-user:press! "z z")
  (test-user:click-element! (cell-element 1))
  (check-equal? "zz\n\n| b | @c |\n|---|---|\n" (markdown-test/commands:marked-text #\@)))

(test "a drawn table stays while a button is held in it, and shows its text at the release, with the cursor on the character pressed"
  (define table "| one | a **two** b\\*c |\n|---|---|\n| three |  |\n\nx@\n")
  (define (pressed piece k)
    (texts table)
    (let ([p (+ 1 k (let loop ([i 0]) (if (string=? piece (substring table i (+ i (string-length piece)))) i (loop (+ i 1)))))])
      (test-user:press-button! (layout:selected-view) p)
      (check-equal? (list 4 p) (list (length (cells)) (views:point (layout:selected-view))))
      (test-user:release-button! p)
      (check-equal? '() (cells))
      (let ([text (markdown-test/commands:marked-text #\@)])
        (substring text 0 (let loop ([i 0]) (if (char=? (string-ref text i) #\newline) i (loop (+ i 1))))))))
  (check-equal? "| on@e | a **two** b\\*c |" (pressed "one" 2))
  (check-equal? "| one | a **tw@o** b\\*c |" (pressed "two" 2))
  (check-equal? "| one | a **two** b\\*c@ |" (pressed "*c" 2)))

(define (shown-of class) (map (lambda (e) (test-user:element-attribute e "data-region"))
                              (filter (lambda (e) (pair? (test-user:elements e class)))
                                      (test-user:elements (views-test/page:element-for-no-client (layout:selected-view)) "datum"))))

(test "a table, a rule and a box that a region holds whole are marked as in it"
  (define (marks) (map (lambda (class) (and (car (shown-of class)) #t)) '("markdown-table" "markdown-rule" "markdown-box")))
  (texts "a\n\n| b |\n|---|\n\n---\n\n- [ ] c\n\nx@\n")
  (check-equal? '(#f #f #f) (marks))
  (let* ([v (layout:selected-view)] [c (car (views:cursors v))] [p (views:cursor-point c)])
    (views:set-cursor! c p 2)
    (check-equal? '(#t #t #t) (marks))
    (views:set-cursor! c p 6)
    (check-equal? '(#f #t #t) (marks))))

(test "an escape's backslash and the brackets of an address hide but where the cursor is on them"
  (check-equal? '("a *b* c" "https://x.example d" "") (texts "a \\*b\\* c\n<https://x.example> d\n@"))
  (check-equal? '("a *b\\* c" "https://x.example d" "") (texts "a \\*b\\*@ c\n<https://x.example> d\n"))
  (check-equal? '("a *b* c" "<https://x.example> d" "") (texts "a \\*b\\* c\n<https://x@.example> d\n"))
  (check-equal? '("a \\* b" "") (texts "a `\\*` b\n@")))

(define (string-search? piece text)
  (let ([n (string-length piece)])
    (exists (lambda (i) (string=? piece (substring text i (+ i n)))) (iota (max 0 (+ 1 (- (string-length text) n)))))))

(define (texts-in text) (texts text) (map car (cells)))

(test "HTML, a wiki link and a footnote's marker in a cell show as their text"
  (define (row . parts) (string-append "| h | i |\n|---|---|\n" (apply string-append parts) "\n\n@"))
  (check-equal? '("h" "i" "b<br>c" "<kbd>Ctrl</kbd> *x") (texts-in (row "| b<br>c | <kbd>Ctrl</kbd> \\*x |")))
  (check-equal? '("h" "i" "<!-- c -->" "<a title=\"t\">z</a>") (texts-in (row "| <!-- c --> | <a title=\"t\">z</a> |")))
  ;; ^ would be the mark in the text shown.
  (texts (row "| [~abc] q | H~2~O |\n\n[~abc]: note"))
  (for-each (lambda (p) (buffers:replace! (views:buffer (layout:selected-view)) p (+ p 1) "^")) '(24 48))
  (settle!)
  (check-equal? '("h" "i" "[^abc] q" "H~2~O") (map car (cells)))
  (options:set! markdown:dialect (cons 'wiki-links (filter (lambda (f) (not (eq? f 'wiki-links))) (markdown:dialect))))
  (check-equal? '("h" "i" "[[Page]]" "see [[Page\\|label]]") (texts-in (row "| [[Page]] | see [[Page\\|label]] |")))
  (options:unset! markdown:dialect)
  (texts (row "| b<br>c | d |"))
  (test-user:click! (layout:selected-view) 27)
  (check-equal? #t (and (string-search? "| b<br@>c |" (markdown-test/commands:marked-text #\@)) #t)))

(test "a table that a narrowing or a fold takes a part of is text, as far as it shows"
  (define text "a\n\n| b |\n|---|\n| cc |\n| dd |\n\nx@\n")
  (define v #f)
  (define (shown) (map test-user:element-text (lines v)))
  (texts text)
  (set! v (layout:selected-view))
  (views:narrow! v 16 34)
  (check-equal? '("| cc |" "| dd |" "" "x" "") (shown))
  (views:widen! v)
  (check-equal? 1 (length (test-user:elements (views-test/page:element-for-no-client v) "markdown-table")))
  (views:fold! v 22 32)
  (check-equal? '("a" "" "| b |" "|---|" "| cc |…" "") (shown))
  (views:unfold! v 23)
  (views:fold! v 22 29)
  (check-equal? '("a" "" "| b |" "|---|" "| cc |…" "" "x" "") (shown)))

;; The buffer's text and the last kill after KEYS on the region from the
;; first FROM of TEXT to the first TO after it, which holds point unless
;; BACK? is true.
(define (on-region text from to keys . back?)
  (define (find piece i) (if (string=? piece (substring text i (+ i (string-length piece)))) i (find piece (+ i 1))))
  (texts text)
  (test-user:press! "C-l")
  (let* ([a (+ 1 (find from 0))] [z (+ 1 (find to a))])
    (views:set-cursor! (car (views:cursors (layout:selected-view))) (if (null? back?) z a) (if (null? back?) a z)))
  (test-user:press! keys)
  (settle!)
  (list (document:text (buffers:document (views:buffer (layout:selected-view)))) (kill-ring:text (kill-ring:current))))

(define boats "| Boat | Note |\n|---|---|\n| *Kitt* | **paid** |\n| [x](u) | owes `1` |\n\nx@\n")

(define (without-mark text) (let ([n (string-length text)]) (string-append (substring text 0 (- n 2)) "\n")))

(test "a kill from outside a table into its cells leaves no symbols around nothing, and it and a copy have a tab between cells and a line break between rows"
  (check-equal? '("| Boat | Note |\n|---|---|\n| *Ki* |  |\n|  |  |\nx\n" "tt\t**paid**\n[x](u)\towes `1`\n") (on-region boats "tt*" "\nx" "C-w"))
  (check-equal? (list (without-mark boats) "tt\t**paid**\n[x](u)\towes `1`\n") (on-region boats "tt*" "\nx" "M-w"))
  (check-equal? '("y|  |  |\n|---|---|\n| *tt* | **paid** |\n| [x](u) | owes `1` |\n\nx\n" "z\n\nBoat\tNote\nKi")
    (on-region (string-append "yz\n\n" boats) "z" "tt*" "C-w" #t))
  (check-equal? '("| a | | b |\n|---|---|---|\n\nx\n" "a\t\tb\n") (on-region "| a | | b |\n|---|---|---|\n\nx@\n" "a" "\nx" "M-w"))
  (check-equal? '("| z |\n|---|\n|  |\nx\n" "![d](a.png)\\*\n") (on-region "| z |\n|---|\n| ![d](a.png)\\* |\n\nx@\n" "d]" "\nx" "C-w")))

(test "a kill of all the text of an element that hides its symbols takes them, and a yank brings them back"
  (check-equal? "a b\n\nx\n" (car (on-region "a **c** b\n\nx@\n" "c" "b" "C-w")))
  (check-equal? "a **c** b\n\nx\n" (car (on-region "a **c** b\n\nx@\n" "c" "b" "C-w C-y")))
  (check-equal? "a b\n\nx\n" (car (on-region "a ***cd*** b\n\nx@\n" "cd" "b" "C-w")))
  (check-equal? "a ***c***b\n\nx\n" (car (on-region "a ***cd*** b\n\nx@\n" "d" "b" "C-w")))
  (check-equal? "a \n\nx\n" (car (on-region "a [c d](u)\n\nx@\n" "c d" "](u)" "C-w"))))

(test "rows that are no drawn table are in the code font, in a list, a quote or a long table, and as they are typed"
  (define (row-faces text)
    (map cadr (filter (lambda (l) (string-search? "|" (car l))) (drawn text '("data-face")))))
  (define fixed "fixed-pitch")
  (check-equal? (list fixed fixed) (row-faces "> | a |\n> |---|\n\n@"))
  (check-equal? (list fixed fixed) (row-faces "- x\n\n  | a |\n  |---|\n\n@"))
  (check-equal? (list fixed fixed) (row-faces "- x\n\n  | a |\n|---|\n\n@"))
  (check-equal? (list fixed fixed) (row-faces "> x\n> | a |\n> | b |\n\n@"))
  (check-equal? (list fixed) (row-faces "| a | b |\n\n@"))
  (check (for-all (lambda (f) (equal? fixed f)) (row-faces (string-append "| a |\n|---|\n" (apply string-append (map (lambda (i) "| b |\n") (iota 201))) "\n@"))))
  (check-equal? '(#f #f) (row-faces "|x| is not\na | b\n\n@")))
