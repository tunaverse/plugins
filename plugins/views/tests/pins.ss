#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (layout) (web) (tables) (test-user)
        (views rows) (views-test page) (views-test text))

(options:set! views:scroll-margin 0 views:wrap-lines #t)

(define page (views-test/page:open 400))

(define (client) (views-test/page:client page))
(define report! views-test/page:report!)
(define (line-of v p) (views-test/text:line-of v p))
(define (line-start v n) (views-test/text:line-start v n))

(define v (layout:selected-view))
(define b (buffers:make (buffers:free-name "pinned") (views-test/text:lines 300)))
(views:set-buffer! v b)

(define (element) (views-test/page:view-element page v))

;; The mark a page reads off the view's element: the view, its showing
;; and the version of the text its positions are counted at.
(define (mark) (test-user:element-attribute (views-test/page:scroller (element)) "data-tuna-at"))

(define (pin n at first last end)
  (cons "pin" (list (cons "n" n) (cons "at" at) (cons "rows" (vector first last end)))))

(define (given) (views-test/page:prop (element) "pin"))

(define (field alist key) (and alist (views-test/page:field alist key)))

;; The page rests showing lines 10 to 29, and says so by their text.
(define (rest-at-ten! n)
  (report! page v 10 0 #t (pin n (mark) (line-start v 10) (line-start v 29) (- (line-start v 30) 1))))

(test "a page is given its pin back only once the text has changed since it read it: by the number it told, at where the first of that text is now"
  (rest-at-ten! 7)
  (check-equal? #f (given))
  (let ([at (line-start v 10)])
    (buffers:insert! b 1 "xy")
    (check-equal? (list 7 (vector (+ at 2) 1)) (list (field (given) "n") (field (given) "to")))
    (buffers:insert! b (+ at 20) "after")
    (check-equal? (vector (+ at 2) 1) (field (given) "to"))
    (buffers:replace! b 1 3 "")
    (check-equal? (vector at 1) (field (given) "to"))
    (rest-at-ten! 8)
    (check-equal? #f (given))))

(test "where the text a pin names is taken out, the pin stands where that text was"
  (rest-at-ten! 9)
  (let ([from (line-start v 8)] [to (line-start v 12)])
    (buffers:replace! b from to "")
    (check-equal? (list 9 (vector from 1)) (list (field (given) "n") (field (given) "to")))
    (buffers:insert! b from (views-test/text:lines 4))))

(test "a pin read a version behind, told after the edit it missed, is carried through that edit"
  (let ([then (mark)] [at (line-start v 10)])
    (buffers:insert! b 1 "abc")
    (report! page v 10 0 #t (pin 11 then at (+ at 100) (+ at 107)))
    (check-equal? (list 11 (vector (+ at 3) 1)) (list (field (given) "n") (field (given) "to")))
    (buffers:replace! b 1 4 "")))

(test "a pin that names another showing of the view is dropped, and no pin is given back"
  (let* ([now (mark)] [dot (let loop ([i 0]) (if (char=? (string-ref now i) #\.) i (loop (+ i 1))))]
         [other (string-append (substring now 0 dot) ".999999" (let loop ([i (+ dot 1)]) (if (char=? (string-ref now i) #\.) (substring now i (string-length now)) (loop (+ i 1)))))])
    (report! page v 10 0 #t (pin 12 other (line-start v 10) (line-start v 29) (line-start v 29)))
    (buffers:insert! b 1 "x")
    (check-equal? #f (given))
    (buffers:replace! b 1 2 "")))

(test "a pin whose first text is not among the rows the page is drawn is not given back"
  (report! page v 10 0 #t (pin 13 (mark) (line-start v 250) (line-start v 260) (line-start v 260)))
  (buffers:insert! b 1 "x")
  (check-equal? #f (given))
  (buffers:replace! b 1 2 ""))

(define (refused post!)
  (let* ([reported '()] [keep (lambda (next c) (set! reported (cons c reported)))])
    (advice-add! report keep)
    (post!)
    (advice-remove! report keep)
    (map (lambda (c) (list (condition-who c) (condition-message c))) reported)))

(test "a pin that is not one is refused with its whole report, which changes nothing: rows out of order, no number, a position past the text, a version the buffer has not reached"
  (rest-at-ten! 14)
  (let ([end (document:length (buffers:document b))] [now (mark)])
    (for-each
      (lambda (bad)
        (check-equal? '((views "not a view's facts")) (refused (lambda () (report! page v 150 0 #t bad)))))
      (list (pin 15 now 30 20 40) (pin -1 now 20 30 40) (pin 15 7 20 30 40) (pin 15 now 20 30 (+ end 5))
            (pin 15 (string-append now "9") 20 30 40)
            (cons "pin" (list (cons "n" 15) (cons "at" now) (cons "rows" (vector 20 30))))))
    (check-equal? 10 (line-of v (views:edges-start (views:edges v (client)))))
    (buffers:insert! b 1 "x")
    (check-equal? 14 (field (given) "n"))
    (buffers:replace! b 1 2 "")))

;; A row of the view that is many rows of text: the page shows the
;; middle of it, and tells the rows of text it shows whole.
(define tall (buffers:make (buffers:free-name "tall") (string-append "first\n" (make-string 4000 #\x) "\nlast\n")))

(assert (< 4000 wrap-whole-length))

(define (rest-inside! n first last end)
  (report! page v 2 0 #t (cons "top" '#(1 0.4)) (cons "bottom" '#(1 0.6)) (pin n (mark) first last end)))

(test "at a hand's rest inside a row taller than the view, point in the text the page shows stays, point before it goes to the first row of that text and point after it to the last"
  (views:set-buffer! v tall)
  (buffers:with-buffer tall (options:set-local! views:hand-scroll-moves-point #t))
  (let* ([start (line-start v 2)] [first (+ start 1600)] [last (+ start 2300)] [end (+ start 2400)]
         [rested (lambda (point n)
                   (views:set-point! v point)
                   (rest-inside! n first last end)
                   (views:point v))])
    (check-equal? (+ start 2000) (rested (+ start 2000) 20))
    (check-equal? (+ start 2350) (rested (+ start 2350) 21))
    (check-equal? first (rested first 22))
    (check-equal? end (rested end 23))
    (check-equal? first (rested (+ start 100) 24))
    (check-equal? first (rested 2 25))
    (check-equal? last (rested (+ start 3500) 26))
    (check-equal? last (rested (+ (line-start v 3) 2) 27))))

(test "a page that tells no pin moves point by the view's rows, and so does a view that does not wrap, whatever pin its page tells"
  (let ([start (line-start v 2)])
    (views:set-point! v 2)
    (report! page v 2 0 #t (cons "top" '#(1 0.4)) (cons "bottom" '#(1 0.6)))
    (check-equal? (line-start v 3) (views:point v))
    (views:set-option! v views:wrap-lines #f)
    (views:set-point! v (+ start 100))
    (report! page v 1 0 #t (pin 30 (mark) (+ start 1600) (+ start 2300) (+ start 2400)))
    (check-equal? (+ start 100) (views:point v))
    (views:remove-option! v views:wrap-lines)))

(test "a wrap switch keeps in view a cursor in the text the page told it showed, and brings no view to one elsewhere in the same tall row"
  (buffers:with-buffer tall (options:set-local! views:hand-scroll-moves-point #f))
  (let* ([start (line-start v 2)]
         [switched (lambda (point n)
                     (views:set-point! v point)
                     (report! page v 1 0 #t)
                     (rest-inside! n (+ start 1600) (+ start 2300) (+ start 2400))
                     (views:set-option! v views:wrap-lines #f)
                     (let ([kept (field (views-test/page:prop (element) "keep") "to")])
                       (views:remove-option! v views:wrap-lines)
                       kept))])
    (check-equal? #t (switched (+ start 2000) 40))
    (check-equal? #f (switched (+ start 100) 41))
    (check-equal? #f (switched (+ start 3500) 42)))
  (views:set-buffer! v b))

(test "a pin all of whose text an edit took is given back nowhere: a rewrite of the whole text leaves none of what the page read"
  (let ([rewritten (buffers:make (buffers:free-name "rewritten") (views-test/text:lines 300))])
    (views:set-buffer! v rewritten)
    (report! page v 1 0 #t)
    (report! page v 10 0 #t (pin 21 (mark) (line-start v 10) (line-start v 29) (- (line-start v 30) 1)))
    (buffers:replace! rewritten 1 (- (document:length (buffers:document rewritten)) 1)
      (apply string-append (map (lambda (i) (format "rows ~a\n" (+ i 1))) (iota 300))))
    (test-user:settle)
    (check-equal? #f (given))
    (views:set-buffer! v b)))

(test "a pin whose two ends two edits took, with text of it left between them, is still given back, at where its first text was"
  (let ([twice (buffers:make (buffers:free-name "twice") (views-test/text:lines 300))])
    (views:set-buffer! v twice)
    (report! page v 1 0 #t)
    (let ([first (line-start v 10)] [end (- (line-start v 30) 1)])
      (report! page v 10 0 #t (pin 22 (mark) first (line-start v 29) end))
      (buffers:replace! twice (- end 3) (+ end 5) "")
      (buffers:replace! twice (- first 4) (+ first 2) "")
      (test-user:settle)
      (check-equal? (list 22 (vector (- first 4) 1)) (list (field (given) "n") (field (given) "to"))))
    (views:set-buffer! v b)))
