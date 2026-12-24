#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (layout) (test-user)
        (views-test page) (views-test text))

(define desktop (views-test/page:open 400))

(define v (layout:selected-view))
(define b (buffers:make (buffers:free-name "long") (views-test/text:lines 300)))
(views:set-buffer! v b)

(define (line-start n) (views-test/text:line-start v n))

(define (start) (buffers:stop b 0))

(define (end) (line-start 301))

(define (field value key) (cdr (assoc key value)))

(define (asking keys answer)
  (let ([asked '()])
    (views-test/page:set-answer! desktop
      (lambda (name value)
        (when (equal? name "settled") (set! asked (cons value asked)))
        (answer name value)))
    (test-user:press! (views-test/page:client desktop) keys)
    (reverse asked)))

(define (line-of p) (views-test/text:line-of v p))

;; A step that meets the text's end leaves the page where it was.
(define (limit name value)
  ((views-test/page:report-answer desktop v (line-of (views:edges-start (views:edges v (views-test/page:client desktop))))
                                  (cons "state" "end"))
   name value))

(define (scrolled top) (views-test/page:report-answer desktop v top))

(define (reports-during thunk)
  (map (lambda (c) (list (condition-who c) (condition-message c))) (test-runner:reports-during thunk)))

(test "C-v and M-v ask the page to keep views:page-overlap rows in view, as the view reads it, a count not below 0"
  (let ([overlaps (lambda (keys) (map (lambda (a) (field a "off")) (asking keys (scrolled 1))))])
    (check-equal? '(2) (overlaps "C-v"))
    (options:set! views:page-overlap 0)
    (check-equal? '(0) (overlaps "M-v"))
    (views:set-option! v views:page-overlap 5)
    (check-equal? '(5) (overlaps "C-v"))
    (views:remove-option! v views:page-overlap)
    (for-each (lambda (bad) (check-raises message-condition? (options:set! views:page-overlap bad)))
              (list -1 1.5 'two))
    (check-equal? 0 (views:page-overlap))
    (options:set! views:page-overlap 2)))

(test "with views:page-scroll-to-ends off, C-v where the view can go no further raises end of buffer and leaves point"
  (views:set-point! v (line-start 290))
  (check-equal? '((views:scroll-up "end of buffer")) (reports-during (lambda () (asking "C-v" limit))))
  (check-equal? (line-start 290) (views:point v)))

(test "with views:page-scroll-to-ends on, C-v where the view can go no further moves point to the end, and raises only from there; M-v the same at the start"
  (options:set! views:page-scroll-to-ends #t)
  (views:set-point! v (line-start 290))
  (check-equal? '() (reports-during (lambda () (asking "C-v" limit))))
  (check-equal? (end) (views:point v))
  (check-equal? '((views:scroll-up "end of buffer")) (reports-during (lambda () (asking "C-v" limit))))
  (views:set-point! v (line-start 5))
  (check-equal? '() (reports-during (lambda () (asking "M-v" limit))))
  (check-equal? (start) (views:point v))
  (check-equal? '((views:scroll-down "beginning of buffer")) (reports-during (lambda () (asking "M-v" limit))))
  (options:set! views:page-scroll-to-ends #f))

(test "with views:page-scroll-to-ends on, the ends of a narrowed view are its narrowing's"
  (options:set! views:page-scroll-to-ends #t)
  (views:narrow! v (line-start 10) (line-start 20))
  (views:set-point! v (line-start 12))
  (asking "C-v" limit)
  (check-equal? (line-start 20) (views:point v))
  (asking "M-v" limit)
  (check-equal? (line-start 10) (views:point v))
  (views:widen! v)
  (options:set! views:page-scroll-to-ends #f))

(test "with views:page-scroll-to-ends on and a count, C-v where the view can go no further moves point that many lines, as forward-line does"
  (options:set! views:page-scroll-to-ends #t)
  (views:set-point! v (+ (line-start 100) 2))
  (asking "C-u 3 C-v" limit)
  (check-equal? (line-start 103) (views:point v))
  (asking "C-u 3 M-v" limit)
  (check-equal? (line-start 100) (views:point v))
  (views:set-point! v (line-start 299))
  (asking "C-u 5 C-v" limit)
  (check-equal? (end) (views:point v))
  (options:set! views:page-scroll-to-ends #f))

(test "with views:page-scroll-keeps-row off, point that C-v leaves above the view goes to the first row wholly in it"
  (views:set-point! v (+ (line-start 10) 2))
  (asking "C-v" (scrolled 20))
  (check-equal? (line-start 20) (views:point v)))

(test "with views:page-scroll-keeps-row on, C-v moves point as many rows as the top row moved, at its place in its row"
  (views:set-point! v (+ (line-start 10) 2))
  (asking "M-v" (scrolled 1))
  (options:set! views:page-scroll-keeps-row #t)
  (asking "C-v" (scrolled 19))
  (check-equal? (+ (line-start 28) 2) (views:point v))
  (options:set! views:page-scroll-keeps-row #f))

(test "with views:page-scroll-keeps-row on, M-v after C-v brings point back, and after another command C-v moves it again"
  (views:set-point! v (+ (line-start 10) 2))
  (asking "M-v" (scrolled 1))
  (options:set! views:page-scroll-keeps-row #t)
  (asking "C-v" (scrolled 19))
  (asking "M-v" (scrolled 1))
  (check-equal? (+ (line-start 10) 2) (views:point v))
  (asking "C-l" (scrolled 1))
  (asking "C-v" (scrolled 19))
  (check-equal? (+ (line-start 28) 2) (views:point v))
  (options:set! views:page-scroll-keeps-row #f))

(test "views:page steps forward, backward, left and right by a page or a count, and raises at once at the limit even with views:page-scroll-to-ends on"
  (options:set! views:page-scroll-to-ends #t)
  (let ([asked '()])
    (views-test/page:set-answer! desktop
      (lambda (name value)
        (set! asked (cons (let ([by (assoc "by" value)]) (if by (list 'by (cdr by)) (list 'cells (field value "cells")))) asked))
        (limit name value)))
    (views:set-point! v (line-start 290))
    (check-raises views:scroll-limit? (views:page! v (views:direction forward)))
    (check-raises views:scroll-limit? (views:page! v (views:direction backward) 3))
    (check-raises views:scroll-limit? (views:page! v (views:direction forward) -2))
    (check-raises views:scroll-limit? (views:page! v (views:direction backward) -2))
    (check-equal? '((by #(0 1)) (cells #(0 -3)) (cells #(0 -2)) (cells #(0 2))) (reverse asked))
    (check-equal? (line-start 290) (views:point v))
    (check-raises (test-runner:raised-with 'views:page! "not a count or #f") (views:page! v (views:direction forward) 'page))
    (check-raises (test-runner:raised-with 'views:page! "not a direction") (views:page! v 'up)))
  (options:set! views:page-scroll-to-ends #f))

(test "C-u 0 C-v asks the page nothing, moves nothing and raises nothing, as Emacs's scroll-up by 0"
  (views:set-point! v (line-start 100))
  (let ([asked #f])
    (check-equal? '() (reports-during (lambda () (set! asked (asking "C-u 0 C-v" limit)))))
    (check-equal? '() asked))
  (check-equal? (line-start 100) (views:point v)))
