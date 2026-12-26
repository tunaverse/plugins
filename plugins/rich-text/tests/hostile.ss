#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (views) (layout) (haml) (rich-text) (rich-text-test page))

(define (view) (layout:selected-view))

(define (show! . blocks)
  (views:set-buffer! (view) (apply rich-text-test/page:make (buffers:free-name "hostile") blocks))
  (views:set-point! (view) 1)
  (test-user:settle))

(define (shown class) (test-user:elements (test-user:screen) class))

(define (reported thunk) (map condition-message (test-runner:reports-during thunk)))

(define break-out "\"><script>tuna()</script><b style='x' onclick=\"tuna()")

(define odd-values
  (list break-out "1;position:fixed;inset:0" "" "7" 'center 'x -1 0 2.5 1/2 10000000000 (expt 10 60) #\a #t '() '(1 2) '(a . b)))

(define names '(tight align level language task marker columns header colspan src alt width height href title disabled onclick style class))

(define (every-kind attributes)
  (list
    (rich-text:heading attributes "h\n")
    (rich-text:paragraph attributes "p" (rich-text:strong attributes "s") (rich-text:emphasis attributes "e") (rich-text:underline attributes "u")
      (rich-text:strikethrough attributes "d") (rich-text:code attributes "c") (rich-text:link attributes "l") (rich-text:image attributes) "\n")
    (rich-text:code-block attributes "x\n")
    (rich-text:quote attributes (rich-text:paragraph attributes "q\n"))
    (rich-text:list attributes (rich-text:item attributes (rich-text:paragraph attributes "i\n")))
    (rich-text:table attributes (rich-text:table-row attributes (rich-text:table-cell attributes "a\n") (rich-text:table-cell attributes "b\n")))
    (rich-text:rule attributes)))

(define drawn-elements '(div span a button blockquote strong em u del code img input hr br))

(define drawn-attributes
  '(class id role title style aria-label data-copies data-at-point aria-level aria-colspan aria-disabled data-tight data-align data-language data-face src alt width height
    contenteditable spellcheck data-input loading fetchpriority referrerpolicy draggable type tabindex disabled checked data-to data-tuna-at data-tuna-row data-region data-click data-keymap))

(define (page-element) (car (filter (lambda (e) (pair? (test-user:elements e "rich-text-heading"))) (shown "view-lines"))))

(define (foreign sxml)
  (if (pair? sxml)
      (let* ([attributes (if (and (pair? (cdr sxml)) (pair? (cadr sxml)) (eq? (caadr sxml) (string->symbol "@"))) (cdadr sxml) '())]
             [children (if (null? attributes) (cdr sxml) (cddr sxml))])
        (append (if (memq (car sxml) drawn-elements) '() (list (car sxml)))
                (filter (lambda (a) (not (memq (car a) drawn-attributes))) attributes)
                (filter (lambda (a) (and (eq? (car a) 'style) (not (own-style? (cadr a))))) attributes)
                (apply append (map foreign (filter pair? children)))))
      '()))

(define (own-style? s)
  (exists (lambda (prefix)
            (let ([n (string-length prefix)])
              (and (> (string-length s) n) (string=? prefix (substring s 0 n)) (for-all char-numeric? (string->list (substring s n (string-length s)))))))
          '("--rich-text-table-columns:" "--rich-text-table-cell-columns:" "--rich-text-code-columns:")))

(test "no value of an attribute raises out of a draw, or draws an element, attribute or style that is not the kind's own"
  (for-each
    (lambda (value)
      (check-equal? '() (reported (lambda () (apply show! (every-kind (map (lambda (name) (cons name value)) names))))))
      (check-equal? '() (foreign (page-element))))
    odd-values))

(test "a task that is neither checked nor unchecked draws no box, and only #t is tight or a heading"
  (for-each
    (lambda (value)
      (show! (rich-text:paragraph `((tight . ,value)) "p\n")
             (rich-text:list `((tight . ,value)) (rich-text:item `((task . ,value)) (rich-text:paragraph '() "i\n")))
             (rich-text:table '((columns . 1)) (rich-text:table-row '() (rich-text:table-cell `((header . ,value)) "a\n"))))
      (check-equal? '() (shown "rich-text-item-box"))
      (check-equal? '(#f #f #f "cell")
                    (append (map (lambda (e) (test-user:element-attribute e "data-tight")) (append (shown "rich-text-paragraph") (shown "rich-text-list")))
                            (map (lambda (e) (test-user:element-attribute e "role")) (shown "rich-text-table-cell"))))
      (views:set-point! (view) (- (document:length (buffers:document (views:buffer (view)))) 5))
      (check-equal? "row 1, column 1" (views:with-view (view) (views:describe-at-point (view)))))
    '("yes" true 1 (#t))))

(test "a table's columns and a cell's stay between 1 and 1000, and a heading's level between 1 and 6"
  (for-each
    (lambda (case)
      (show! (rich-text:heading `((level . ,(car case))) "h\n")
             (rich-text:table `((columns . ,(car case))) (rich-text:table-row '() (rich-text:table-cell `((colspan . ,(car case))) "a\n"))))
      (check-equal? (cdr case)
                    (map (lambda (class name) (test-user:element-attribute (car (shown class)) name))
                         '("rich-text-table" "rich-text-table-cell" "rich-text-heading") '("style" "style" "aria-level"))))
    '((3 "--rich-text-table-columns:3" "--rich-text-table-cell-columns:3" "3")
      (1000 "--rich-text-table-columns:1000" "--rich-text-table-cell-columns:1000" "6")
      (1001 "--rich-text-table-columns:1" #f "6")
      (0 "--rich-text-table-columns:1" #f "6")
      (1000000000 "--rich-text-table-columns:1" #f "6"))))

(test "a description, a language and a marker of any length are drawn cut, and a picture's size stays below 10,001"
  (let ([long (make-string 1000000 #\a)] [cut (string-append (make-string 500 #\a) "…")])
    (show! (rich-text:heading '() "h\n") (rich-text:paragraph '() (rich-text:image `((alt . ,long))) "\n")
           (rich-text:paragraph '() (rich-text:image `((src . "https://p.example/a") (alt . ,long) (width . 1) (height . 10001))) "\n")
           (rich-text:code-block `((language . ,long)) "x\n")
           (rich-text:list '() (rich-text:item `((marker . ,long)) (rich-text:paragraph '() "a\n"))))
    (check-equal? (list cut cut) (map (lambda (class) (test-user:element-text (car (shown class)))) '("rich-text-image-label" "rich-text-item-marker")))
    (check-equal? (list cut "1" #f) (map (lambda (name) (test-user:element-attribute (car (shown "rich-text-image")) name)) '("alt" "width" "height")))
    (check-equal? cut (test-user:element-attribute (car (shown "rich-text-code-block")) "data-language"))))

(test "kinds out of their places draw, tell where point is and take row motion as line motion"
  (check-equal? '()
    (reported
      (lambda ()
        (show! (rich-text:table-cell '((header . #t)) "lone cell\n")
               (rich-text:table-row '() (rich-text:table-cell '() "row with no table\n"))
               (rich-text:item '() (rich-text:paragraph '() "item with no list\n"))
               (rich-text:table '() (rich-text:rule '()) (rich-text:paragraph '() "paragraph for a row\n")
                 (rich-text:table-row '()) (rich-text:table-row '() (rich-text:paragraph '() "paragraph for a cell\n"))
                 (rich-text:table-row '() (rich-text:table-cell '((colspan . 1000)) "cell\n") (rich-text:table-cell '((colspan . -5)) "last\n")))
               (rich-text:paragraph '() "End\n"))
        (views:set-point! (view) 2)
        (views:with-view (view)
          (check-equal? "L1" (views:describe-at-point (view)))
          (let down ([last 0])
            (let ([p (views:point (view))])
              (views:describe-at-point (view))
              (unless (= p last) (rich-text:next-row 1) (test-user:settle) (when (< p (- (document:length (buffers:document (views:buffer (view)))) 6)) (down p)))))
          (rich-text:previous-row 3))))))
