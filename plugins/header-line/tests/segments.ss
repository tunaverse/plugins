#!tuna
(import (ui) (tuna) (test) (test-runner) (test-user) (web) (layout) (layout-split) (views) (buffers) (document) (keys)
        (commands) (modes) (options) (tables) (haml) (header-line))

(define (view) (layout:selected-view))

(define notes (buffers:make "notes" "one\ntwo\n"))
(define other (buffers:make "other" "three\n"))

(views:set-buffer! (view) notes)

(define (window-element client window)
  (let ([at (number->string (document:node-start (layout:view-node window)))])
    (find (lambda (e) (equal? at (test-user:element-attribute e "data-at")))
          (test-user:elements (test-user:screen client) "layout-view"))))

(define (line-of window)
  (test-user:settle)
  (let ([lines (test-user:elements (window-element (test-user:client) window) "header-line")])
    (and (pair? lines) (car lines))))

(define (segments-of window)
  (let ([line (line-of window)])
    (and line
         (map (lambda (e) (cons (test-user:element-attribute e "data-segment") (test-user:element-text e)))
              (test-user:elements line "header-line-segment")))))

(define (in-notes text)
  (lambda (v) (and (eq? (views:buffer v) notes) text)))

(ui:define-segment columns (show (in-notes "Name  Size")))
(ui:define-segment crumbs (show (in-notes "notes > top")))

(define columns-name (symbol->string columns))
(define crumbs-name (symbol->string crumbs))

(test "defining a segment shows nothing until it is placed in header-line:segments"
  (check-equal? #f (line-of (view))))

(test "a placed segment that shows draws a line above the view inside the view atom's element, before the view"
  (tables:set! header-line:segments columns (header-line:moving 10))
  (check-equal? (list (cons columns-name "Name  Size")) (segments-of (view)))
  (let* ([e (window-element (test-user:client) (view))]
         [classes (map (lambda (child) (test-user:element-attribute child "class")) (filter pair? (cddr e)))])
    (check-equal? "header-line" (car classes))
    (check (member "view" classes))))

(test "two placed segments draw in order of their numbers; removing one's key leaves the other"
  (tables:set! header-line:segments crumbs (header-line:moving 5))
  (check-equal? (list crumbs-name columns-name) (map car (segments-of (view))))
  (tables:set! header-line:segments crumbs (header-line:moving 20))
  (check-equal? (list columns-name crumbs-name) (map car (segments-of (view))))
  (tables:remove! header-line:segments crumbs)
  (check-equal? (list columns-name) (map car (segments-of (view)))))

(test "a view where every placed segment shows #f has no line; every view of a buffer where one shows has one"
  (views:set-buffer! (view) other)
  (check-equal? #f (line-of (view)))
  (views:set-buffer! (view) notes)
  (layout-split:split-view! (view) (layout-split:direction row))
  (check-equal? '(#t #t) (map (lambda (w) (and (line-of w) #t)) (layout:views)))
  (layout:reset-layout))

(ui:define-segment everywhere (show (lambda (v) "all")))

(test "a locked part has no line"
  (tables:set! header-line:segments everywhere (header-line:moving 30))
  (let ([bar ((layout-split:display-at-side (layout:direction down) 50 'content '((locked . #t))) (buffers:make "*bar*" ""))])
    (check (layout:locked? (layout:view-node bar)))
    (check-equal? #f (line-of bar))
    (check (line-of (view)))
    (layout:delete-part! (layout:region-of bar)))
  (tables:remove! header-line:segments everywhere))

(test "the line carries the gutter views drew for the client, and the view's text scale as a factor"
  (let ([line (line-of (view))])
    (check-equal? "--header-line-gutter: 0ch" (test-user:element-attribute line "style"))
    (check-equal? #f (test-user:element-attribute line "data-text-scale")))
  (let ([numbers (lambda (v c start end) (and (eq? (views:buffer v) notes) (list (list 1 "1"))))])
    (tables:set! views:gutter-sources numbers (views:gutter-column 1 "numbers" 3))
    (views:set-option! (view) views:text-scale 1)
    (let ([line (line-of (view))])
      (check-equal? "--header-line-gutter: 5ch; --header-line-text-scale: 1.2" (test-user:element-attribute line "style"))
      (check-equal? "" (test-user:element-attribute line "data-text-scale")))
    (views:set-option! (view) views:text-scale 0)
    (tables:remove! views:gutter-sources numbers)))

(define (lines-of window)
  (test-user:settle)
  (map (lambda (line)
         (cons (test-user:element-attribute line "style")
               (map (lambda (part)
                      (cons (test-user:element-attribute part "class")
                            (map test-user:element-text (test-user:elements part "header-line-segment"))))
                    (filter pair? (remp (lambda (c) (and (pair? c) (eq? (car c) '@))) (cdr line))))))
       (test-user:elements (window-element (test-user:client) window) "header-line")))

(test "segments placed at different lines draw a line each, the smaller number higher, and in one line what stays is apart from what moves"
  (tables:set! header-line:segments crumbs (header-line:staying 5 -1))
  (tables:set! header-line:segments columns (header-line:moving 10))
  (tables:set! header-line:segments everywhere (header-line:staying 1))
  (check-equal? '(("--header-line-gutter: 0ch" ("header-line-staying" "notes > top"))
                  ("--header-line-gutter: 0ch" ("header-line-content" "Name  Size") ("header-line-staying" "all")))
    (lines-of (view)))
  (tables:remove! header-line:segments everywhere)
  (tables:remove! header-line:segments crumbs))

(test "a line is as high as the highest of its segments that show"
  (tables:set! header-line:segments columns (header-line:moving 10 0 2.5))
  (tables:set! header-line:segments crumbs (header-line:moving 20 0 2))
  (check-equal? "--header-line-gutter: 0ch; --header-line-height: 2.5" (caar (lines-of (view))))
  (tables:remove! header-line:segments crumbs)
  (tables:set! header-line:segments columns (header-line:moving 10)))

(test "a place takes a real order and line and a positive height"
  (check-raises (test-runner:raised-with 'header-line:moving "not a real number") (header-line:moving 'first))
  (check-raises (test-runner:raised-with 'header-line:staying "not a real number") (header-line:staying 1 'top))
  (check-raises (test-runner:raised-with 'header-line:moving "not a real number") (header-line:moving 1 +nan.0))
  (check-raises (test-runner:raised-with 'header-line:staying "not a real number") (header-line:staying +nan.0))
  (check-raises (test-runner:raised-with 'header-line:staying "not a positive real number") (header-line:staying 1 0 0)))

(define clicked '())

(commands:define-command (note-click [event (keys:command-event)])
  "Notes the view whose header line was clicked and the part the click named."
  (let ([posn (keys:event-start event)])
    (set! clicked (list (eq? (views:current) layout:screen-view)
                        (layout:part-view (views:posn-node posn))
                        (views:posn-part posn)))))

(tables:define-table name-keys "Clicks on a name in the header line.")

(keys:bind! name-keys "<mouse-1>" note-click)
(keys:bind! name-keys "<down-mouse-1>" keys:ignore)

(define (show-names v)
  (and (eq? (views:buffer v) notes)
       (haml (:span ([data-tuna-at (views:keymap-mark name-keys "size")]) "Size"))))

(ui:define-segment names (show show-names))

(test "a click on a marked element of the line runs its keymap's command in layout:screen-view, which finds the view and the part"
  (tables:remove! header-line:segments columns)
  (tables:set! header-line:segments names (header-line:moving 10))
  (let ([name (car (test-user:elements-with (line-of (view)) "data-tuna-at"))])
    (test-user:click-element! name)
    (check-equal? (list #t (view) "size") clicked)))

(ui:define-segment broken (show (lambda (v) (error 'broken "no header here"))))
(ui:define-segment wrong (show (lambda (v) 42)))

(test "a show procedure that raises, or returns what is not HTML, a string or #f, is reported once for its view and shows nothing"
  (tables:set! header-line:segments broken (header-line:moving 1))
  (tables:set! header-line:segments wrong (header-line:moving 2))
  (check-equal? '("no header here" "a show procedure returned what is not HTML, a string or #f")
    (map condition-message (test-runner:reports-during (lambda () (line-of (view)) (line-of (view))))))
  (check-equal? (list (symbol->string names)) (map car (segments-of (view))))
  (tables:remove! header-line:segments broken)
  (tables:remove! header-line:segments wrong))

(test "a place made by neither header-line:moving nor header-line:staying is reported once and its segment not shown"
  (tables:set! header-line:segments columns 10)
  (check-equal? '("not a place") (map condition-message (test-runner:reports-during (lambda () (line-of (view)) (line-of (view))))))
  (check-equal? (list (symbol->string names)) (map car (segments-of (view))))
  (tables:remove! header-line:segments columns))
