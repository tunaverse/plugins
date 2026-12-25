#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (tables) (keys) (commands) (haml) (test-user) (views-test page) (views-test own))

(define of views-test/own:of)
(define boxes views-test/own:boxes)
(define grid views-test/own:grid)
(define text views-test/own:text)
(define run views-test/own:run)
(define atom views-test/own:atom)

(define (shown . content)
  (views:make (buffers:make (buffers:free-name "own") (apply views-test/own:page '() content))))

(define (drawn v) (views-test/page:element-for-no-client v))

(define (markup v) (html->string (haml (:div (views:draw v #f)))))

(define (attribute e name) (test-user:element-attribute e name))

(define (holds? s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length s))
           (or (string=? part (substring s i (+ i n))) (loop (+ i 1)))))))

(define (tree e)
  (define (children e) (filter (lambda (c) (not (and (pair? c) (eq? (car c) '@)))) (cdr e)))
  (define (walk e)
    (cond
      [(string? e) (list e)]
      [(not (pair? e)) '()]
      [(equal? "line" (attribute e "class")) (list (string-append (symbol->string (car e)) ":" (test-user:element-text e)))]
      [else (list (cons (car e) (apply append (map walk (children e)))))]))
  (apply append (map walk (children (car (test-user:elements e "view-lines"))))))

(define (marks e names) (map (lambda (n) (attribute e n)) names))

(test "a kind's own element stands where a node's wrapper would, with the marks the wrapper has, and its lines are spans"
  (let* ([v (shown (of boxes "ul" '(("class" . "fruit"))
                       (of text "li" '() "one\n") (of text "li" '() "two\n"))
                   (of text "p" '(("title" . "last")) "three " (of run "b" '() "four") "\n"))]
         [e (drawn v)] [ul (car (test-user:elements e "fruit"))] [p (car (test-user:elements-with e "title"))])
    (check-equal? '((ul (li "span:one") (li "span:two")) (p "span:three four")) (tree e))
    (check-equal? '("n1" "15" #f) (marks ul '("data-tuna-at" "data-to" "data-tuna-row")))
    (check-equal? '("n15" "30" #f) (marks p '("data-tuna-at" "data-to" "data-tuna-row")))
    (check (attribute ul "id"))
    (check-equal? '("0" "1" "2")
      (map (lambda (l) (attribute l "data-tuna-row")) (test-user:elements e "line")))
    (check (holds? (markup v) "<b data-to=\"28\" data-tuna-at=\"n22\"><span data-tuna-at=\"t23\">four</span></b>"))
    (check-equal? '() (test-user:elements e "node"))))

(test "lines outside such an element, before it and after it, keep the elements they have"
  (let ([v (shown (views-test/own:page '() (views-test/own:plain '() "a\n")) (of text "p" '() "b\n") (views-test/own:plain '() "c\n"))])
    (check-equal? '((div (div "div:a")) (p "span:b") (div "div:c")) (tree (drawn v)))))

(test "a node drawn whole as an element of its own is one row, and what it holds is none"
  (let* ([v (shown (of grid "table" '() (of boxes "tr" '() (of text "td" '() "a\n") (of text "td" '() "b\n"))))] [e (drawn v)]
         [table (car (test-user:elements e "whole"))])
    (check-equal? '((table (tr (td "span:a") (td "span:b")))) (tree e))
    (check-equal? "0" (attribute table "data-tuna-row"))
    (check-equal? '(#f #f) (map (lambda (l) (attribute l "data-tuna-row")) (test-user:elements e "line")))))

(test "among the elements of a node drawn whole nothing has an id but the row point is in, or the atom it is at"
  (let* ([v (shown (of grid "table" '() (of boxes "tr" '() (of text "td" '() "a\n") (of text "td" '() "b\n") (of text "td" '() (of atom "img" '()) "\n"))
                       (of boxes "tr" '() (of boxes "td" '() (of atom "img" '())))))]
         [ids-at (lambda (p)
                   (views:set-point! v p)
                   (let ([table (car (test-user:elements (drawn v) "whole"))])
                     (check (attribute table "id"))
                     (map (lambda (e) (or (attribute e "class") (attribute e "data-tuna-at")))
                          (filter (lambda (e) (not (eq? e table))) (test-user:elements-with table "id")))))])
    (check-equal? '("line") (ids-at 4))
    (check-equal? '("line") (ids-at 9))
    (check-equal? (list "whole at-cursor primary") (ids-at 21))
    (views:set-cursor! (views:add-cursor! v 4) 4 #f)
    (check-equal? (list "whole at-cursor primary") (ids-at 21))))

(commands:define-command (act) "Does nothing." (void))
(tables:define-table link-keys)
(keys:bind! link-keys "<mouse-1>" act)

(define (draw-link node view) (views:draw-element view node "a" '()))
(buffers:define-kind link (inline) (keymap link-keys) (draw draw-link))
(buffers:define-kind link-box (keymap link-keys) (draw draw-link))

(define (draw-item node view)
  (views:draw-element view node "li" '() (lambda () (list (haml (:b "1.")) (views:draw-children view node)))))
(buffers:define-kind item (draw draw-item))

(test "what a click does is marked on the element itself, in a line and alone"
  (let ([links (test-user:elements-with (drawn (shown (views-test/own:plain '() "x " (link '() "y") "\n") (link-box '() "z\n"))) "data-click")])
    (check-equal? '(a a) (map car links))
    (check-equal? '("clickable" "clickable") (map (lambda (l) (attribute l "data-click")) links))))

(test "a draw procedure may draw more in the element than the node's content"
  (check-equal? '((li (b "1.") "span:one")) (tree (drawn (shown (item '() "one\n"))))))

(buffers:define-layer looks)
(tables:set! views:span-properties 'tint
  (lambda (v) (list (cons "class" "tinted") (cons "style" (string-append "--tint: " v)) (cons "title" "a span's"))))

(test "an atom alone carries the cursor, the region and what the spans over it give, a style of theirs after its own"
  (let* ([v (shown (views-test/own:plain '() "a\n")
                   (of atom "img" '(("class" . "photo") ("style" . "inline-size: 9px") ("title" . "the kind's")))
                   (views-test/own:plain '() "b\n"))]
         [photo (lambda () (car (test-user:elements (drawn v) "photo")))])
    (buffers:add-span! (buffers:layer (views:buffer v) looks) 5 6 '((tint . "red")))
    (check-equal? '("whole photo tinted" "inline-size: 9px; --tint: red" "a span's" "false" "n5" "6" #f)
      (marks (photo) '("class" "style" "title" "contenteditable" "data-tuna-at" "data-to" "data-region")))
    (views:set-point! v 5)
    (check-equal? "whole at-cursor primary photo tinted" (attribute (photo) "class"))
    (views:set-point! v 2)
    (views:set-mark! v 8)
    (check (attribute (photo) "data-region"))))

(test "a line that holds a picture alone has no break after it, and one that holds nothing has one"
  (define (broken? . content) (holds? (markup (apply shown content)) "<br>"))
  (check (not (broken? (of text "p" '() (of atom "img" '()) "\n"))))
  (check (not (broken? (of text "p" '() (of run "a" '() (of atom "img" '())) "\n"))))
  (check (broken? (of text "p" '() (of run "b" '()) "\n")))
  (check (broken? (of text "p" '() (of run "a" '() (of run "b" '())) (of run "i" '()) "\n")))
  (check (not (broken? (of text "p" '() (of run "a" '() (of run "b" '() (of atom "img" '()))) "\n"))))
  (check (broken? (views-test/own:plain '() (of atom "img" '()) "\n"))))

(define (table . rows) (apply of boxes "table" '() rows))
(define (row . cells) (apply of boxes "tr" '() cells))
(define (cell s) (of text "td" '() (string-append s "\n")))

(test "in a table, the line of a fold and a node drawn as no part of a table get a row and a cell"
  (let* ([v (shown (table (row (cell "a") (cell "b")) (row (cell "c")) (of boxes "tbody" '() (row (cell "d")) (row (cell "e")))
                          (views-test/own:plain '() "f\n")))]
         [doc (buffers:document (views:buffer v))]
         [start (lambda (s) (let loop ([p 0]) (if (eqv? (document:token doc p) (string-ref s 0)) (document:node-start (document:enclosing doc p)) (loop (+ p 1)))))]
         [row-of (lambda (s) (document:enclosing doc (start s)))])
    (check-equal? '((table (tr (td "span:a") (td "span:b")) (tr (td "span:c"))
                           (tbody (tr (td "span:d")) (tr (td "span:e")))
                           (tr (td (div "span:f")))))
      (tree (drawn v)))
    (views:fold! v (document:node-start (row-of "c")) (document:node-end (row-of "c")))
    (views:fold! v (document:node-start (row-of "e")) (document:node-end (row-of "e")))
    (views:fold! v (start "b") (document:node-end (document:token doc (start "b"))))
    (check-equal? '((table (tr (td "span:a") (td "span:…")) (tr (td "span:…"))
                           (tbody (tr (td "span:d")) (tr (td "span:…")))
                           (tr (td (div "span:f")))))
      (tree (drawn v)))))

(test "an anchor between the rows of a table, and the line of one in a table with none, get a row and a cell"
  (let* ([v (shown (table (row (cell "a")) (row (cell "b"))))] [e (lambda () (car (test-user:elements-with (drawn v) "data-to")))]
         [between (document:node-end (document:token (buffers:document (views:buffer v)) 2))]
         [end (- (document:node-end (document:token (buffers:document (views:buffer v)) 1)) 1)])
    (views:add-anchor! v between)
    (views:add-anchor! v end)
    (check (holds? (markup v) "</tr><tr><td><span class=\"view-anchor\""))
    (check-equal? '(tr tr tr tr) (map car (filter pair? (cddr (e))))))
  (let ([v (shown (views-test/own:plain '() "a\n") (table) (views-test/own:plain '() "b\n"))])
    (views:add-anchor! v 6)
    (check (holds? (markup v) "><tr><td><span class=\"line\""))))

(test "a table's col, which the parser gives a colgroup, gets no row"
  (check-equal? '((table (col) (tr (td "span:a")))) (tree (drawn (shown (table (of atom "col" '()) (row (cell "a"))))))))

(define (draw-table node view) (views:draw-element view node "table" '()))
(buffers:define-kind open-table (content nodes) (draw draw-table))

(test "in a table's element, the row of a cell drawn by a kind with no element of its own holds the cell's lines once"
  (check-equal? '((table (tr (td (div "span:a"))))) (tree (drawn (shown (open-table '() (views-test/own:plain '() "a\n")))))))

(test "a value's marks are escaped, and one that is #f gives no attribute"
  (let* ([given "\"><script>x</script></body>&\r\n' onclick=x"]
         [v (shown (of text "p" (list (cons "title" given) '("hidden" . #t) '("lang" . #f) '("tabindex" . 3)) "a\n"))]
         [p (car (test-user:elements-with (drawn v) "title"))])
    (check-equal? given (attribute p "title"))
    (check-equal? '("" #f "3") (marks p '("hidden" "lang" "tabindex")))
    (check-equal? '() (test-user:elements-with p "onclick"))
    (check (holds? (markup v) "title=\"&quot;&gt;&lt;script&gt;x&lt;/script&gt;&lt;/body&gt;&amp;"))))

(define (refusal . content)
  (let* ([e #f]
         [reports (map condition-message (test-runner:reports-during (lambda () (set! e (drawn (apply shown content))))))])
    (check-equal? 1 (length (test-user:elements e "undefined-kind")))
    (and (= 1 (length reports)) (car reports))))

(test "no attribute given is taken that is an id or a name, a handler, a mark, or code of the page's scripts, however it is spelled"
  (for-each
    (lambda (name)
      (check-equal? "not an attribute a kind may give" (refusal (of text "p" (list (cons name "n1")) "a\n"))))
    '("id" "ID" "name" "contenteditable" "onclick" "OnClick" "onfocus" "data-tuna-at" "data-tuna-row" "Data-Tuna-At" "data-to" "data-click"
      "data-region" "data-init" "data-on-interval" "data-text" "data-ignore-morph" "data-on:click" "" " id" "x id" "x=1 id" "a/id" "a>b" "a\"b" "é" "ıd")))

(test "no class is taken that a view's scripts and styles know its own elements by"
  (for-each
    (lambda (class)
      (check-equal? "a class only views gives" (refusal (of text "p" (list (cons "class" class)) "a\n"))))
    '("line" "x\tnode" "a view" "view-gutter\n" "at-cursor" "\fpiece"))
  (check-equal? "p-1 lines" (attribute (car (test-user:elements (drawn (shown (of text "p" '(("class" . " p-1\n lines ")) "a\n"))) "lines")) "class")))

(test "no address is taken that runs code"
  (for-each
    (lambda (address) (check-equal? "an address that runs code" (refusal (of text "a" (list (cons "href" address)) "a\n"))))
    '("javascript:x" " JavaScript:x" "java\nscript:x" "\x1;java\tscript\r:x"))
  (check-equal? "https://a.test/?javascript:"
    (attribute (car (test-user:elements-with (drawn (shown (of text "a" '(("href" . "https://a.test/?javascript:")) "a\n"))) "href")) "href")))

(test "an attribute given twice, one that is no pair and a value that is no text are refused"
  (check-equal? "an attribute given twice" (refusal (of text "p" '(("title" . "a") ("title" . "b")) "a\n")))
  (check-equal? "not an attribute a kind may give" (refusal (of text "p" '("title") "a\n")))
  (check-equal? "not a list of attributes" (refusal (of text "p" "title" "a\n")))
  (check-equal? "not an attribute's value" (refusal (of text "p" '(("title" . #(1))) "a\n")))
  (check-equal? "not an attribute's value" (refusal (of text "p" '(("class" . #t)) "a\n"))))

(test "no tag is taken that the parser reads otherwise, that a script defines, or that runs, frames or sends what it names"
  (for-each
    (lambda (tag) (check-equal? "not a tag a kind may draw" (refusal (of text tag '() "a\n"))))
    '("script" "SCRIPT" "style" "body" "html" "head" "template" "textarea" "plaintext" "iframe" "form" "svg" "select" "tuna-scroller" "p x" "p>" "" "1p" "p\n"))
  (check-equal? "an element that holds nothing, for a node that is no atom" (refusal (of text "img" '() "a\n"))))

(define (draw-nested node view)
  (views:draw-element view node "pre" '() (lambda () (views:draw-element view node "code" '()))))
(define (draw-listed node view) (list "x" (views:draw-element view node "pre" '())))
(define (draw-around node view) (haml (:div (views:draw-element view node "pre" '()))))
(buffers:define-kind nested (draw draw-nested))
(buffers:define-kind listed (draw draw-listed))
(buffers:define-kind around (draw draw-around))

(test "an element drawn inside other markup fails its own node's draw, and what is beside it is drawn"
  (for-each
    (lambda (kind)
      (let* ([e #f] [reports (test-runner:reports-during (lambda () (set! e (drawn (shown (kind '() "a\n") (of text "p" '() "b\n"))))))])
        (check-equal? 1 (length reports))
        (check-equal? '((div (div "div:a")) (p "span:b")) (tree e))))
    (list nested listed around)))

(define (draw-root node view) (views:draw-element view node "article" '(("class" . "root"))))
(buffers:define-kind rooted (content nodes) (draw draw-root))

(test "a buffer's root and a span's datum, which have no marks, are drawn as their own elements with none"
  (let ([v (views:make (buffers:make (buffers:free-name "root") (rooted '() (of text "p" '() "a\n"))))])
    (check (holds? (markup v) "<article class=\"root\"><p id="))
    (tables:set! views:span-properties 'none (lambda (v) '()))
    (buffers:add-span! (buffers:layer (views:buffer v) looks) 2 2 (list (cons 'before (of run "b" '() "!"))))
    (check (holds? (markup v) "<b>!</b>"))))

(test "a view drawn in a kind's own element draws its lines as any view's"
  (let* ([inner (buffers:make (buffers:free-name "inner") "in\n")]
         [v (shown (of boxes "section" '() (views:view (list (cons 'buffer (buffers:name inner))))))]
         [lines (test-user:elements (drawn v) "line")])
    (check-equal? '(div div) (map car lines))))
