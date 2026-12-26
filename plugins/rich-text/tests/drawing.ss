#!tuna
(import (tuna) (test) (test-user) (buffers) (document) (views) (layout) (tables) (web) (undo) (kill-ring) (echo-area) (rich-text) (rich-text-test page))

(define (view) (layout:selected-view))

(define (show! b)
  (views:set-buffer! (view) b)
  (views:set-point! (view) 1)
  (test-user:settle)
  b)

(define (datums b) (cddr (car (document:datums (buffers:document b)))))

(define (text b) (document:text (buffers:document b)))

(define (shown class) (test-user:elements (test-user:screen) class))

(define (attributes class name) (map (lambda (e) (test-user:element-attribute e name)) (shown class)))

(define (texts class) (map test-user:element-text (shown class)))

;; A datum keeps the line break that ends a block, which a buffer draws as
;; the end of a line.
(define (text-of e)
  (let* ([s (test-user:element-text e)] [n (string-length s)])
    (if (and (> n 0) (char=? (string-ref s (- n 1)) #\newline)) (substring s 0 (- n 1)) s)))

(define (drawn class . names)
  (map (lambda (e) (cons* (car e) (text-of e) (map (lambda (name) (test-user:element-attribute e name)) names))) (shown class)))

(define (line . content) (apply rich-text:paragraph '() (append content '("\n"))))

(define content
  (list
    (rich-text:heading '((level . 2) (align . center)) "Title\n")
    (rich-text:paragraph '() "A " (rich-text:strong '() "b") (rich-text:emphasis '() "c") (rich-text:strikethrough '() "d")
      (rich-text:underline '() "e") (rich-text:code '() "f")
      (rich-text:link '((href . "https://l.example/") (title . "a link")) "g") (rich-text:image '((src . "https://p.example/h.png") (alt . "h"))) "\n")
    (rich-text:paragraph '((tight . #t) (align . right)) "tight\n")
    (rich-text:code-block '((language . "scheme")) "(define x 1)\n")
    (rich-text:code-block '((language . "")) "plain\n")
    (rich-text:quote '() (line "quote"))
    (rich-text:list '((tight . #t)) (rich-text:item '((task . unchecked)) (line "one")) (rich-text:item '((task . checked)) (line "two")))
    (rich-text:list '() (rich-text:item '((marker . "7.")) (line "a")) (rich-text:item '() (line "b")))
    (rich-text:table '((columns . 3))
      (rich-text:table-row '()
        (rich-text:table-cell '((header . #t)) "a\n") (rich-text:table-cell '((header . #t) (align . center)) "b\n")
        (rich-text:table-cell '((header . #t) (align . right)) "c\n"))
      (rich-text:table-row '() (rich-text:table-cell '((colspan . 2)) "Total\n") (rich-text:table-cell '() "9\n")))
    (rich-text:rule '())))

;; BUTTON is what a copy button's icon draws with no icon set loaded.
(define (check-kinds button)
  (check-equal? '((div "Title" "heading" "2" "center")) (drawn "rich-text-heading" "role" "aria-level" "data-align"))
  (check-equal? '((strong "b") (em "c") (del "d") (u "e") (code "f" "markup.raw"))
                (append (drawn "rich-text-strong") (drawn "rich-text-emphasis") (drawn "rich-text-strikethrough")
                        (drawn "rich-text-underline") (drawn "rich-text-code" "data-face")))
  (check-equal? '((a "g" "link" "a link")) (filter cadddr (drawn "ui-link" "role" "title")))
  (check-equal? '((img "" "https://p.example/h.png" "h")) (drawn "rich-text-image" "src" "alt"))
  (check-equal? '((div "tight" "" "right")) (filter caddr (drawn "rich-text-paragraph" "data-tight" "data-align")))
  (check-equal? (list (list 'div (string-append "(define x 1)" button) "scheme" #f) (list 'div (string-append "plain" button) #f "markup.raw"))
                (drawn "rich-text-code-block" "data-language" "data-face"))
  (check-equal? '((blockquote "quote")) (drawn "rich-text-quote"))
  (check-equal? '(("list" "") ("list" #f)) (map cddr (drawn "rich-text-list" "role" "data-tight")))
  (check-equal? '("listitem" "listitem" "listitem" "listitem") (attributes "rich-text-item" "role"))
  (check-equal? '(#f "") (attributes "rich-text-item-box" "checked"))
  (check-equal? '("7." "•") (texts "rich-text-item-marker"))
  (check-equal? '("--rich-text-table-columns:3") (attributes "rich-text-table" "style"))
  (check-equal? '("row" "row") (attributes "rich-text-table-row" "role"))
  (check-equal? '((div "a" "columnheader" #f #f #f) (div "b" "columnheader" "center" #f #f) (div "c" "columnheader" "right" #f #f)
                  (div "Total" "cell" #f "2" "--rich-text-table-cell-columns:2") (div "9" "cell" #f #f #f))
                (drawn "rich-text-table-cell" "role" "data-align" "aria-colspan" "style"))
  (check-equal? '(hr) (map car (shown "rich-text-rule"))))

(define b (show! (apply rich-text-test/page:make "*kinds*" content)))

(test "in a buffer each kind draws its element, with its role and attributes, a code block its copy button too"
  (check-kinds "⧉"))

(test "a table and a rule are whole, so a view never cuts them; a code block is not"
  (let ([holding (lambda (class) (length (filter (lambda (e) (pair? (test-user:elements e class))) (shown "whole"))))])
    (check-equal? '(1 1 0) (map holding '("rich-text-table" "rich-text-rule" "rich-text-code-block")))))

(buffers:define-layer shown-instead)

(test "drawn as the datums of a view's spans, each kind draws the element it draws in a buffer, numbers and header cells with it, and no button, which no click would find"
  (let ([holder (buffers:make "*spans*" (buffers:text '() (make-string (length content) #\x) "\n"))])
    (let loop ([ds content] [p 1])
      (unless (null? ds)
        (buffers:add-span! (buffers:layer holder shown-instead) p (+ p 1) (list (cons 'replace (car ds))))
        (loop (cdr ds) (+ p 1))))
    (show! holder)
    (check-equal? (length content) (length (shown "datum")))
    (check-kinds "")))

(test "a picture draws its address, description and size, asks its server without naming Tuna, and loads as it comes near"
  (show! (rich-text-test/page:make "*picture*"
           (line "See " (rich-text:image '((src . "https://p.example/a.png") (alt . "A plot") (width . 640) (height . 480))) ".")))
  (check-equal? '(("https://p.example/a.png" "A plot" "640" "480" "lazy" "low" "no-referrer" "false" "--rich-text-image-ratio:640/480"))
                (map cddr (drawn "rich-text-image" "src" "alt" "width" "height" "loading" "fetchpriority" "referrerpolicy" "draggable" "style"))))

(test "a picture with no address is its description in a box, or the word picture"
  (show! (rich-text-test/page:make "*blocked*" (line (rich-text:image '((alt . "A plot"))) (rich-text:image '((alt . ""))) (rich-text:image '()))))
  (check-equal? '() (shown "rich-text-image"))
  (check-equal? '((span "A plot") (span "picture") (span "picture")) (drawn "rich-text-image-label")))

(test "a copy is the text seen, a picture's its description"
  (show! (rich-text-test/page:make "*copy*"
           (line "Some " (rich-text:strong '() "bold") " " (rich-text:link '((href . "https://l.example")) "link") " and "
                 (rich-text:image '((alt . "a plot"))) ".")))
  (views:set-point! (view) 2)
  (test-user:press! "C-SPC C-e M-w")
  (check-equal? "Some bold link and a plot." (kill-ring:text (kill-ring:current))))

(test "an attribute the plugin does not name stays on its node and is not drawn"
  (let ([block (rich-text:paragraph '((source . (12 . 40)) (cited . "hidden-value")) "kept\n")])
    (check-equal? (list block) (datums (show! (rich-text-test/page:make "*kept*" block))))
    (check-equal? '("rich-text-paragraph") (attributes "rich-text-paragraph" "class"))
    (check-equal? #f (memq 'cited (map car (cdadr (car (shown "rich-text-paragraph"))))))))

(test "the kinds accept edits as text does"
  (let ([b (show! (rich-text-test/page:make "*edited*" (rich-text:heading '((level . 1)) "Title\n")))])
    (views:set-point! (view) 2)
    (test-user:type! "New ")
    (check-equal? '((rich-text:heading ((level . 1)) "New Title\n")) (datums b))))

(test "line motion reaches each block, the one after a list and after a quote included; at the end text goes before the last block's line break"
  (let ([stops (show! (rich-text-test/page:make "*stops*"
                        (rich-text:list '((tight . #t)) (rich-text:item '() (line "item one")) (rich-text:item '() (line "item two")))
                        (line "After the list.") (rich-text:quote '() (line "quoted")) (line "End.")))]
        [walk (lambda (key n)
                (let loop ([k n] [at (list (views:point (view)))])
                  (if (= k 0) (reverse at) (begin (test-user:press! key) (loop (- k 1) (cons (views:point (view)) at))))))])
    (check-equal? '(4 17 30 49 59) (walk "C-n" 4))
    (check-equal? '(59 49 30 17 4) (walk "C-p" 4))
    (test-user:press! "M-> x C-p C-e !")
    (check-equal? "item one\nitem two\nAfter the list.\nquoted!\nEnd.x\n" (text stops))))

(test "the stylesheet is rich-text in web:stylesheets"
  (check-equal? "rich-text/rich-text.css" (tables:ref web:stylesheets 'rich-text #f)))
