#!tuna
(import (tuna) (test) (test-user) (test-runner) (buffers) (document) (views) (layout) (commands) (modes) (syntax-highlighting)
        (options) (isearch) (replace) (undo) (ask) (markdown) (markdown-test source) (markdown-test commands) (views-test page))

(define said '())
(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(define (view) (layout:selected-view))
(define (buffer) (views:buffer (view)))

(define (show! text)
  (markdown-test/commands:show! text)
  (views:set-option! (view) views:hide-markup? #t))

(define (press! keys)
  (test-user:press! keys)
  (markdown-test/commands:quiet (buffer)))

(define (lines view)
  (map test-user:element-text
       (filter (lambda (l) (equal? "line" (test-user:element-attribute l "class")))
               (test-user:elements (views-test/page:element-for-no-client view) "line"))))

;; TEXT's lines as a rich view with its cursor at | draws them.
(define (shown text)
  (show! text)
  (reverse (cdr (reverse (lines (view))))))

(define (state)
  (let ([text (markdown-test/commands:marked-text #\|)])
    (list (substring text 0 (- (string-length text) 1)) (car (lines (view))))))

(define (after text keys)
  (show! text)
  (press! keys)
  (state))

(test "a rich view leaves out the markup of emphasis, strong, strikethrough, code spans, ATX headings and inline links"
  (check-equal? '("i i s s d c c")
    (cdr (shown "|\n*i* _i_ **s** __s__ ~~d~~ `c` ``c``\n")))
  (check-equal? '("H" "H i" "H" "• H" "H" "" "S" "===")
    (cdr (shown "|\n# H\n### H *i* ##\n## H ##\n- # H\n> # H\n\nS\n===\n")))
  (check-equal? '("a b c")
    (cdr (shown "|\n[a](x) [b](<x y> \"t\") [**c**](x)\n"))))

(test "it leaves other markup, and what would draw nothing without its markup, as they are"
  (for-each
    (lambda (line) (check-equal? (list "" line) (shown (string-append "|\n" line "\n"))))
    '("1. a" "[a][r]" "https://x.example" "#" "# #" "[](x)" "[ ](x)" "[a]()" "a * b" "<b>a</b>"))
  (check-equal? '("" "" "**a**" "") (shown "|\n```\n**a**\n```\n"))
  (check-equal? '("" "[a](x" "\"t\")") (shown "|\n[a](x\n\"t\")\n")))

(test "an element's symbols show with the cursor in it or touching either end"
  (check-equal? '("x **b**") (shown "x |**b**\n"))
  (check-equal? '("x **b**") (shown "x **|b**\n"))
  (check-equal? '("x **b**") (shown "x **b**|\n"))
  (check-equal? '("x b") (shown "x| **b**\n"))
  (check-equal? '("~~a~~ b") (shown "|~~a~~ `b`\n")))

(test "a heading's symbols show with the cursor on its line, a link's with the cursor nowhere in it"
  (check-equal? '("- # H i ##" "x") (shown "|- # H *i* ##\nx\n"))
  (check-equal? '("H i" "") (shown "# H *i* #\n|\n"))
  (check-equal? '("x a y") (shown "x |[a](u) y\n"))
  (check-equal? '("x a y") (shown "x [a](u)| y\n"))
  (check-equal? '("x a y") (shown "x [|a](u) y\n"))
  (check-equal? '("x a **b** c y") (shown "x [a **|b** c](u) y\n")))

(test "of nested elements every one that holds the cursor shows its own"
  (check-equal? '("**a b c** d") (shown "|**a *b* c** d\n"))
  (check-equal? '("**a *b* c** d") (shown "**a *|b* c** d\n"))
  (check-equal? '("a b c") (shown "[|a **b**](u) `c`\n"))
  (check-equal? '("# a **b**") (shown "# a **|b**\n")))

(test "two views of a buffer, one rich and one raw or both rich with cursors apart, each draw their own"
  (show! "**a|** _b_ [c](u)\n")
  (let ([rich (views:make (buffer))] [raw (views:make (buffer))])
    (views:set-option! rich views:hide-markup? #t)
    (views:set-point! rich 8)
    (check-equal? '("**a** b c" "a _b_ c" "**a** _b_ [c](u)") (map (lambda (v) (car (lines v))) (list (view) rich raw)))))

(test "the command switches the current view alone between raw and rich"
  (markdown-test/commands:show! "|x **a**\n")
  (views:remove-option! (view) views:hide-markup?)
  (let ([other (views:make (buffer))])
    (set! said '())
    (views:with-view (view) (commands:run markdown:toggle-rich-view))
    (check-equal? '("x a" "x **a**") (list (car (lines (view))) (car (lines other))))
    (views:with-view (view) (commands:run markdown:toggle-rich-view))
    (check-equal? "x **a**" (car (lines (view))))
    (check-equal? '("Rich view" "Raw view") (reverse said))))

(test "Left and Right pass a link's hidden symbols with the character beyond them, and step through symbols the cursor has shown"
  (check-equal? '("x |[ab](u) y" "x ab y") (after "x| [ab](u) y\n" "<right>"))
  (check-equal? '("x [a|b](u) y" "x ab y") (after "x| [ab](u) y\n" "<right> <right>"))
  (check-equal? '("x [ab|](u) y" "x ab y") (after "x| [ab](u) y\n" "<right> <right> <right>"))
  (check-equal? '("x [ab](u) |y" "x ab y") (after "x| [ab](u) y\n" "<right> <right> <right> <right>"))
  (check-equal? '("x [ab](u)| y" "x ab y") (after "x [ab](u) |y\n" "<left>"))
  (check-equal? '("x [a|b](u) y" "x ab y") (after "x [ab](u) |y\n" "<left> <left>"))
  (check-equal? '("x [|ab](u) y" "x ab y") (after "x [ab](u) |y\n" "<left> <left> <left>"))
  (check-equal? '("x *|*b** y" "x **b** y") (after "x| **b** y\n" "<right> <right>"))
  (check-equal? '("x **b*|* y" "x **b** y") (after "x **b** |y\n" "<left> <left>")))

(test "typing, RET and undo work at and in hidden symbols"
  (check-equal? '("x z|[a](u) y" "x za y") (after "x |[a](u) y\n" "z"))
  (check-equal? '("x [z|a](u) y" "x za y") (after "x [|a](u) y\n" "z"))
  (check-equal? '("x [az|](u) y" "x az y") (after "x [a|](u) y\n" "z"))
  (check-equal? '("x [a](u)z| y" "x az y") (after "x [a](u)| y\n" "z"))
  (check-equal? '("x **bz|** y" "x **bz** y") (after "x **b|** y\n" "z"))
  (check-equal? '("x [a](u)\n|y" "x a") (after "x [a](u)| y\n" "RET"))
  (check-equal? '("x [a](u)| y" "x a y") (after "x [a](u)| y\n" "DEL C-/")))

(test "DEL and C-d beside a link delete the character of its text next to the cursor"
  (check-equal? '("x [a|](u) y" "x a y") (after "x [ab](u)| y\n" "DEL"))
  (check-equal? '("x |[b](u) y" "x b y") (after "x |[ab](u) y\n" "C-d"))
  (check-equal? '("x **b*| y" "x **b* y") (after "x **b**| y\n" "DEL")))

(test "a cursor at a line's indentation does not make DEL at another take a hidden symbol"
  (show! "- x\n    |y\n\n[a](u) z\n")
  (views:add-cursor! (view) 18)
  (press! "DEL")
  (check-equal? "[](u) z" (cadddr (let split ([cs (string->list (document:text (buffers:document (buffer))))] [line '()] [acc '()])
                                     (cond
                                       [(null? cs) (reverse acc)]
                                       [(char=? (car cs) #\newline) (split (cdr cs) '() (cons (list->string (reverse line)) acc))]
                                       [else (split (cdr cs) (cons (car cs) line) acc)])))))

(test "a region across hidden symbols takes them with it"
  (check-equal? '("x| z" "x z") (after "x| **b** [a](u) z\n" "C-SPC M-f M-f C-e M-b C-b C-w")))

(test "a search shows a match in hidden symbols while it is at it, one at a link's end too"
  (show! "|x [a](uv) y\n")
  (press! "C-s u v")
  (check-equal? "x [a](uv) y" (car (lines (view))))
  (press! "C-g")
  (check-equal? "x a y" (car (lines (view))))
  (press! "C-s v )")
  (check-equal? '("x [a](uv)| y" "x [a](uv) y") (state))
  (press! "RET")
  (check-equal? "x a y" (car (lines (view)))))

(test "a search that ends in a link's address leaves it shown until the cursor leaves the address"
  (show! "|x [a](uv) y\n")
  (press! "C-s u RET")
  (check-equal? '("x [a](u|v) y" "x [a](uv) y") (state))
  (press! "<left> <left> <left>")
  (check-equal? '("x [a|](uv) y" "x a y") (state)))

(test "query-replace shows the hidden symbols it asks about"
  (show! "|x [a](uv) y\n")
  (test-user:press! "M-% ) RET > RET")
  (check-equal? "x [a](uv) y" (car (lines (view))))
  (press! "n")
  (check-equal? "x a y" (car (lines (view)))))

;; The answers of the parse are dropped, so what a view hides is only what
;; the edits made of the marks of the last one.
(define (before-parse text keys)
  (define (drop next . args) (void))
  (show! text)
  (let ([other (views:make (buffer))])
    (views:set-option! other views:hide-markup? #t)
    (views:set-point! other (- (document:length (buffers:document (buffer))) 1))
    (advice-add! buffers:set-spans! drop)
    (test-user:press! keys)
    (test-user:settle)
    (let ([drawn (lines other)])
      (advice-remove! buffers:set-spans! drop)
      (syntax-highlighting:update! (buffer))
      drawn)))

(test "the text after a link at a line's end is typed from End, and after one in a line from Right and Left"
  (check-equal? '("x [a](u)z|" "x az") (after "x [a|](u)\n" "C-e z"))
  (check-equal? '("x [a](u)z| y" "x az y") (after "x [a|](u) y\n" "C-f C-b z")))

(test "a link typed by hand shows until the cursor is past it, its brackets paired or not"
  (check-equal? '("[ab](cd|)" "[ab](cd)") (after "|\n" "[ a b ] ( ) C-b c d"))
  (check-equal? '("[ab](cd)|" "ab") (after "|\n" "[ a b ] ( c d )")))

(test "C-c C-l from within a link asks for its address, text and title, and writes it back"
  (define (asked text answers)
    (let ([answer (markdown-test/commands:run text "C-c C-l" answers (list (cons views:hide-markup? #t)))])
      (list answer (car (lines (view))))))
  (for-each
    (lambda (text)
      (check-equal? '(("x [new](v \"T\")| y\n" ("u" "ab" "T") none #f) "x new y") (asked text '("v" "new" keep))))
    '("x [a|b](u \"T\") y\n" "x |[ab](u \"T\") y\n" "x [|ab](u \"T\") y\n" "x [ab|](u \"T\") y\n" "x [ab](u \"T\")| y\n")))

(test "a link's text tells its address where it is pointed at, with the brackets and address hidden"
  (show! "|x [ab](https://x.example/a \"T\") y\n")
  (check-equal? '(("T\nhttps://x.example/a" "ab"))
    (filter (lambda (told) (not (string=? (cadr told) "")))
      (map (lambda (e) (list (test-user:element-attribute e "title") (test-user:element-text e)))
           (test-user:elements-with (car (test-user:elements (views-test/page:element-for-no-client (view)) "line")) "title")))))

(define every-element
  (string-append "# To *it*\n\nSetext\n======\n\na *b* **cd** ~~e~~ `f` ***gh*** \\* <https://x.example> i\n[jk **l**](u \"t\") m [[n]] <br> o ![p](q.png) r\n\n"
    "```scheme\n(s)\n```\n\n> t **u**\n>> v\n\n> [!NOTE]\n> w\n\n- x\n  * y\n- [ ] *z* a\n1. [x] b\n\n***\n\n"
    "| c | *d* |\n|---|:-:|\n| [e](u) `f` | \\* |\n\n> | g |\n> |---|\n\n![h](i.png)\n\nend\n"))

;; A line that comes back takes an id of its own.
(define (screen)
  (let without ([x (test-user:elements (views-test/page:element-for-no-client (view)) "line")])
    (if (pair? x) (map without (filter (lambda (e) (not (and (pair? e) (eq? (car e) 'id)))) x)) x)))

(test "in and out of every kind of element, a click leaves the screen that keys to the same place leave"
  (define screens (make-eqv-hashtable))
  (define lines-clicked '())
  (options:set! markdown:mouse-follow-link #f)
  (options:set! markdown:make-gfm-checkboxes-buttons #f)
  (markdown-test/commands:show! (string-append "@" every-element) #\@)
  (views:set-option! (view) views:hide-markup? #t)
  (press! "C-l")
  (let ([last (- (document:length (buffers:document (buffer))) 1)])
    (let walk ()
      (hashtable-set! screens (views:point (view)) (screen))
      (when (< (views:point (view)) last) (press! "<right>") (walk)))
    (vector-for-each
      (lambda (p)
        (press! "M->")
        (when (guard (c [#t #f]) (test-user:click! (view) p) #t)
          (set! lines-clicked (cons (document:line (buffers:document (buffer)) p) lines-clicked))
          (check-equal? p (views:point (view)))
          (check-equal? (list p #t) (list p (equal? (hashtable-ref screens p #f) (screen))))
          (let ([end (- last 2)])
            (test-user:click! (view) end)
            (check-equal? (list p 'out #t) (list p 'out (equal? (hashtable-ref screens end #f) (screen)))))))
      (vector-sort < (hashtable-keys screens))))
  ;; Two fences, a callout's tag, a rule, a table's second row and a
  ;; picture are drawn with none of their characters.
  (check-equal? '(9 11 16 24 27 33) (filter (lambda (l) (not (memv l lines-clicked))) (map (lambda (i) (+ i 1)) (iota 36))))
  (for-each
    (lambda (class count)
      (let each ([k 0])
        (press! "M->")
        (let ([found (test-user:elements (test-user:screen (test-user:client)) class)])
          (when (= k 0) (check-equal? (list class count) (list class (length found))))
          (when (< k (length found))
            (test-user:click-element! (list-ref found k))
            (check-equal? (list class k #t) (list class k (equal? (hashtable-ref screens (views:point (view)) #f) (screen))))
            (each (+ k 1))))))
    '("markdown-rule" "markdown-picture" "markdown-box" "markdown-bullet" "markdown-cell" "datum") '(1 2 2 2 4 44))
  (options:unset! markdown:mouse-follow-link)
  (options:unset! markdown:make-gfm-checkboxes-buttons))

(test "a click on a task's box checks it and shows none of its symbols, and one on a link follows it"
  (show! "# To\n\n- [ ] a **b|** [c](#to)\n")
  (let ([third (lambda () (caddr (lines (view))))])
    (check-equal? " a **b** c" (third))
    (test-user:click-element! (car (test-user:elements (test-user:screen (test-user:client)) "markdown-box")))
    (markdown-test/commands:quiet (buffer))
    (check-equal? '("- [x] a **b** [c](#to)" " a b c") (list (document:text (buffers:document (buffer)) 7 29) (third)))
    (test-user:click! (view) 22)
    (test-runner:wait-until (lambda () (< (views:point (view)) 6)))
    (check-equal? '("# To" " a b c") (list (car (lines (view))) (third)))))

(test "C-c C-x C-m switches the selected view between raw and rich"
  (markdown-test/commands:show! "|x **a**\n")
  (views:remove-option! (view) views:hide-markup?)
  (test-user:press! "C-c C-x C-m")
  (check-equal? "x a" (car (lines (view))))
  (test-user:press! "C-c C-x C-m")
  (check-equal? "x **a**" (car (lines (view)))))

(test "before the parse of what was typed comes back, marks have moved with the text"
  (check-equal? '("zz a b" "") (before-parse "|*a* `b`\n" "z z SPC"))
  (check-equal? '("azz b" "") (before-parse "*a|* `b`\n" "z z"))
  (check-equal? '("azz b" "") (before-parse "*a*| `b`\n" "z z"))
  (check-equal? '("zza b" "") (before-parse "*|a* `b`\n" "z z"))
  (check-equal? '("a b" "") (before-parse "[a](u|v) `b`\n" "z z DEL DEL DEL"))
  (check-equal? '("a" "b c" "") (before-parse "**a| b** `c`\n" "RET DEL RET"))
  (check-equal? '("Hz" "a" "") (before-parse "# H|\n*a*\n" "z")))

(test "after each edit in nested elements the marks and the links are those a fresh parse gives"
  (let ([b (markdown-test/source:markdown-buffer "nested.md" "# a **b *c* d** [e ![f](g) *h*](i) j\n")])
    (define (marks b) (map (lambda (layer) (markdown-test/source:spans b layer)) (list views:markup markdown:source-links)))
    (for-each
      (lambda (edit)
        (markdown-test/source:settled b)
        (buffers:replace! b (car edit) (cadr edit) (caddr edit))
        (markdown-test/source:settled b)
        (let ([fresh (markdown-test/source:markdown-buffer "fresh.md" (document:text (buffers:document b)))])
          (markdown-test/source:settled fresh)
          (check-equal? (marks fresh) (marks b))
          (buffers:kill! fresh)))
      '((8 8 "x") (14 14 "y") (20 20 "z") (5 6 "") (5 5 "*") (31 31 "*") (17 22 "") (1 3 "") (1 1 "# ") (24 24 "\n\n")))))

(define (after-all text . keys)
  (show! text)
  (for-each press! keys)
  (car (state)))

(test "C-k at the end of a link that ends a line takes the line break"
  (check-equal? "see [docs](http://x.example/a)|next" (after-all "see |[docs](http://x.example/a)\nnext\n" "M-f" "C-k"))
  (check-equal? "see [do](x)|" (after-all "see [do|cs](x)  \n\n" "C-k" "C-k")))

(test "a style goes around what the region shows of a link, and around each part the link's symbols divide"
  (define (styled text keys command) (after-all text "C-SPC" keys command))
  (check-equal? "x [**ab**](u) |y" (styled "x [|ab](u) y\n" "<right> <right> <right>" "C-c C-s b"))
  (check-equal? "x [**ab**](u) **y|**" (styled "x [|ab](u) y\n" "C-e" "C-c C-s b"))
  (check-equal? "x **[ab](u)*|* y" (styled "x |[ab](u) y\n" "<right> <right> <right>" "C-c C-s b"))
  (check-equal? "x [<kbd>ab</kbd>](u) |y" (styled "x [|ab](u) y\n" "<right> <right> <right>" "C-c C-s k")))

(test "DEL with several cursors, one at an indentation's end, takes what one alone would at each"
  (define (after-two text)
    (show! text)
    (let* ([v (view)] [t (document:text (buffers:document (views:buffer v)))])
      (views:add-cursor! v (string-length t))
      (press! "DEL")
      (document:text (buffers:document (views:buffer v)))))
  (check-equal? "see [a](u) x\ny" (after-two "see [ab](u)| x\n  y"))
  (check-equal? "a ![b](u x\ny" (after-two "a ![b](u)| x\n  y")))
