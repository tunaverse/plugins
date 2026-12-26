#!tuna
(import (tuna) (test) (test-user) (options) (ask) (buffers) (views) (layout) (markdown) (markdown-test page) (rich-text-test page))

(define (view) (layout:selected-view))

(define (show! text)
  (views:set-buffer! (view) (markdown-test/page:make (buffers:free-name "drawing") text))
  (views:set-point! (view) 1)
  (test-user:settle))

(define (shown class) (test-user:elements (test-user:screen) class))

(define (attributes class name) (map (lambda (e) (test-user:element-attribute e name)) (shown class)))

(define (texts class) (map rich-text-test/page:text (shown class)))

(define (browsed) (map cdr (filter (lambda (call) (equal? "tunaOpen" (car call))) (test-user:take-page-calls!))))

(define sample
  "# Title\n\nA *b* ~~c~~ `d` **e**.\n\n```scheme extra\n(define x 1)\n```\n\n```\nplain\n```\n\n> quote\n\n- [ ] one\n- [x] two\n\n* loose\n\n* list\n\n3. a\n4. b\n\n| a | b | c |\n|:-|:-:|-:|\n| 1 | 2 |\n\n---\n")

(test "each construct is drawn as rich text, with its level, language, spacing, markers, boxes, header row and alignment"
  (show! sample)
  (check-equal? '(("Title") ("1")) (list (texts "rich-text-heading") (attributes "rich-text-heading" "aria-level")))
  (check-equal? '("b" "c" "d" "e") (apply append (map texts '("rich-text-emphasis" "rich-text-strikethrough" "rich-text-code" "rich-text-strong"))))
  (check-equal? '(("(define x 1)" "plain") ("scheme" #f)) (list (texts "rich-text-code-block") (attributes "rich-text-code-block" "data-language")))
  (check-equal? '("quote") (texts "rich-text-quote"))
  (check-equal? '("" #f "") (attributes "rich-text-list" "data-tight"))
  (check-equal? '(#f "") (attributes "rich-text-item-box" "checked"))
  (check-equal? '("•" "•" "3." "4.") (texts "rich-text-item-marker"))
  (check-equal? '("--rich-text-table-columns:3") (attributes "rich-text-table" "style"))
  (check-equal? '("columnheader" "columnheader" "columnheader" "cell" "cell" "cell") (attributes "rich-text-table-cell" "role"))
  (check-equal? '("left" "center" "right" "left" "center" "right") (attributes "rich-text-table-cell" "data-align"))
  (check-equal? '(hr) (map car (shown "rich-text-rule"))))

(define (asked text)
  (let ([question #f])
    (show! text)
    (views:set-point! (view) 3)
    (options:set! ask:y-or-n-reader (lambda (q) (set! question q) #f))
    (test-user:press! "RET")
    (options:unset! ask:y-or-n-reader)
    question))

(test "RET on a link opens its address; on one that names one site and goes to another it asks first"
  (check-equal? #f (asked "[the guide](https://tuna.example/guide)"))
  (check-equal? '("https://tuna.example/guide") (browsed))
  (check-equal? "The link says www.yourbank.example but goes to login.attacker.test. Open login.attacker.test? "
                (asked "[www.yourbank.example](https://login.attacker.test/)"))
  (check-equal? '() (browsed)))
