#!tuna
(import (tuna) (test) (views) (buffers) (options) (layout) (editing) (web) (test-user)
        (views-test page) (views-test text) (views-test md))

(options:set! views:scroll-margin 2 views:wrap-lines #f)

(buffers:define-kind rows (content nodes))
(buffers:define-kind row (content atom))

(define (paras from n)
  (map (lambda (i) (views-test/md:para '() (format "line ~a\n" (+ from i)))) (iota n)))

(define b
  (buffers:make (buffers:free-name "tall")
    (apply views-test/md:doc '()
      (append (paras 1 100)
              (list (views-test/md:heading '() "Rows\n") (apply rows '() (map (lambda (i) (row '())) (iota 200)))
                    (views-test/md:para '() "after\n"))
              (paras 103 100)))))

(define v (layout:selected-view))
(views:set-buffer! v b)

(define desktop (views-test/page:open 400))
(define c (views-test/page:client desktop))
(define height 400)

(define (line-of p) (views-test/text:line-of v p))
(define (line-start n) (views-test/text:line-start v n))

;; The page lays out lines 20 px high and atoms 30, what a stand-in
;; stands for 20 a row. Every redraw keeps the row at the top edge still;
;; then the page lays a place whose number it has not seen, and keeps the
;; element its keep names in view by the least move inside the margins.
(define-record-type item-box (fields row element top height))

(define (item-box-bottom b) (+ (item-box-top b) (item-box-height b)))

(define (attribute e name) (test-user:element-attribute e name))

(define (number e name) (let ([s (attribute e name)]) (and s (string->number s))))

(define (whole-item? x)
  (let ([class (attribute x "class")])
    (and class (>= (string-length class) 10) (string=? "node whole" (substring class 0 10)))))

(define (stand-in e side)
  (let ([s (views-test/page:spacer e side)]) (if s (number s "data-tuna-count") 0)))

(define (lay-out e)
  (let loop ([xs (test-user:elements-with e "data-tuna-row")] [y (* 20 (stand-in e "above"))] [acc '()])
    (if (null? xs)
        (values (reverse acc) (+ y (* 20 (stand-in e "below"))))
        (let ([px (if (whole-item? (car xs)) 30 20)])
          (loop (cdr xs) (+ y px) (cons (make-item-box (number (car xs) "data-tuna-row") (car xs) y px) acc))))))

(define scroll-top 0)
(define laid #f)
(define kept #f)
(define armed? #f)
(define shown-boxes '())

(define (margin-of h) (min 40 (/ h 4)))

(define (holds? element id)
  (exists (lambda (x) (equal? id (attribute x "id"))) (test-user:elements-with element "id")))

;; The innermost row holding what a placement or a keep names: the
;; element whose id it gives, or the primary cursor's caret, which lies
;; in the line whose text holds the cursor's position. The items here
;; draw nothing, so a cursor before one has no caret a page could paint.
(define (box-holding boxes to)
  (let ([found (if (eq? to #t)
                   (let ([p (caret-position)])
                     (filter (lambda (b)
                               (let* ([e (item-box-element b)] [at (views-test/page:mark-position e)])
                                 (and p at (not (whole-item? e)) (<= at p (+ at (string-length (test-user:element-text e)))))))
                             boxes))
                   (filter (lambda (b) (holds? (item-box-element b) to)) boxes))])
    (and (pair? found) (car (last-pair found)))))

(define (caret-position)
  (let ([primary (find (lambda (c) (vector-ref c 2))
                       (vector->list (or (views-test/page:prop (views-test/page:view-element desktop v) "carets") '#())))])
    (and primary (vector-ref primary 0))))

(define (names? to) (or (string? to) (eq? to #t)))

;; The row at Y, and the share of it above Y, read in a stand-in by its
;; count.
(define (row-at boxes y)
  (let ([first (car boxes)] [last (car (last-pair boxes))])
    (cond
      [(< y (item-box-top first)) (values (exact (floor (/ y 20))) (/ (mod y 20) 20))]
      [(>= y (item-box-bottom last))
       (let ([d (- y (item-box-bottom last))])
         (values (+ (item-box-row last) 1 (exact (floor (/ d 20)))) (/ (mod d 20) 20)))]
      [else (let ([b (find (lambda (b) (> (item-box-bottom b) y)) boxes)])
              (values (item-box-row b) (/ (- y (item-box-top b)) (item-box-height b))))])))

(define (row-top boxes row)
  (let ([b (find (lambda (b) (= row (item-box-row b))) boxes)])
    (if b (values (item-box-top b) (item-box-height b)) (values (* 20 row) 20))))

(define (least a z lo hi)
  (cond
    [(or (and (>= a lo) (<= z hi)) (and (<= a lo) (>= z hi))) 0]
    [(eq? (< a lo) (<= (- z a) (- hi lo))) (- a lo)]
    [else (- z hi)]))

(define (place! e boxes h)
  (let* ([p (views-test/page:prop e "place")] [to (views-test/page:field p "to")]
         [at (or (views-test/page:field p "at") "start")] [off (* 20 (or (views-test/page:field p "off") 0))])
    (cond
      [(names? to)
       (let ([b (box-holding boxes to)] [margin (margin-of h)])
         (when b
           (set! scroll-top
             (cond
               [(equal? at "end") (- (item-box-bottom b) (- h margin off))]
               [(equal? at "center") (- (/ (+ (item-box-top b) (item-box-bottom b)) 2) (+ (/ h 2) off))]
               [else (- (item-box-top b) (+ margin off))]))))]
      [(vector? to)
       (let-values ([(top height) (row-top boxes (vector-ref to 0))])
         (set! scroll-top
           (- (+ top (* (vector-ref to 1) height))
              (cond [(equal? at "end") (- h off)] [(equal? at "center") (+ (/ h 2) off)] [else off]))))])))

(define (follow! e boxes h)
  (let* ([keep (views-test/page:prop e "keep")] [to (and keep (views-test/page:field keep "to"))]
         [b (and (names? to) (box-holding boxes to))] [margin (margin-of h)])
    (when b
      (set! scroll-top (+ scroll-top (least (item-box-top b) (item-box-bottom b) (+ scroll-top margin) (- (+ scroll-top h) margin)))))))

(define (anchor! boxes)
  (let* ([old (find (lambda (b) (> (item-box-bottom b) scroll-top)) shown-boxes)]
         [new (and old (<= (item-box-top old) scroll-top) (find (lambda (b) (= (item-box-row b) (item-box-row old))) boxes))])
    (when new (set! scroll-top (+ scroll-top (- (item-box-top new) (item-box-top old)))))))

(define (show!)
  (let ([e (views-test/page:view-element desktop v)])
    (let-values ([(boxes total) (lay-out e)])
      (define (clamp!) (set! scroll-top (max 0 (min scroll-top (- total height)))))
      (anchor! boxes)
      (clamp!)
      (let ([n (views-test/page:field (views-test/page:prop e "place") "n")]
            [keep (views-test/page:prop e "keep")])
        (unless (or (eqv? n laid) (and laid (views-test/page:field (views-test/page:prop e "place") "mine")))
          (place! e boxes height)
          (clamp!))
        (set! laid n)
        (let ([k (and keep (views-test/page:field keep "n"))])
          (unless (eqv? k kept) (set! kept k) (set! armed? (and k #t))))
        (when armed? (follow! e boxes height) (clamp!)))
      (set! shown-boxes boxes)
      (values e total))))

(define (measure e total rest?)
  (let*-values ([(top top-share) (row-at shown-boxes scroll-top)]
                [(bottom bottom-share) (if (>= (+ scroll-top height) total)
                                           (values (- (views-test/page:total-rows e) 1) 1)
                                           (row-at shown-boxes (+ scroll-top height)))])
    `(("type" . "view") ("id" . ,(views:id v)) ("version" . ,(views-test/page:field (views-test/page:prop e "edits") "version"))
      ("top" . ,(vector top (inexact top-share))) ("bottom" . ,(vector bottom (inexact bottom-share))) ("x" . 0) ("left" . #())
      ("cells" . #(80 ,(quotient height 20))) ("placed" . ,laid)
      ("ask" . (("rows" . ,(vector (max 0 (- top 40)) (+ bottom 41)))))
      ("rest" . ,rest?))))

;; The page tells its facts until what it is drawn leaves it where it
;; was, and a hand's last facts are its rest.
(define (settle-reports! hand?)
  (let loop ([k 0] [last #f])
    (let-values ([(e total) (show!)])
      (let ([r (measure e total #f)])
        (cond
          [(equal? r last)
           (when hand? (web:post-report! c (measure e total #t)) (test-user:settle) (show!))
           (void)]
          [(= k 50) (error 'settle-reports! "the reports never settle")]
          [else (web:post-report! c r) (test-user:settle) (loop (+ k 1) r)])))))

(define (scroll-by-hand! px) (set! scroll-top px) (set! armed? #f) (settle-reports! #t))

;; The cursor is drawn as an element of class primary: around a
;; character, alone where none is, or on a node it stands on.
(define (primary? x)
  (let ([class (attribute x "class")])
    (and class (exists (lambda (word) (string=? word "primary")) (split-words class)))))

(define (split-words s)
  (let loop ([cs (string->list s)] [word '()] [acc '()])
    (cond
      [(null? cs) (reverse (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [(char=? (car cs) #\space) (loop (cdr cs) '() (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [else (loop (cdr cs) (cons (car cs) word) acc)])))

;; The row the primary cursor shows in: the one it is drawn on, or the
;; one its caret is painted in. A cursor alone between two rows, as at a
;; node's opening, is shown with the row after it.
(define (point-box)
  (let ([found (filter (lambda (b) (exists primary? (test-user:elements-with (item-box-element b) "class"))) shown-boxes)])
    (cond
      [(pair? found) (car (last-pair found))]
      [(box-holding shown-boxes #t)]
      [else
       (let ([p (caret-position)])
         (find (lambda (b) (let ([at (views-test/page:mark-position (item-box-element b))]) (and p at (> at p)))) shown-boxes))])))

(define (point-shown?)
  (let ([b (point-box)])
    (and b (<= scroll-top (item-box-top b)) (<= (item-box-bottom b) (+ scroll-top height)))))

(test "a view placed at the heading above a line taller than the view shows the heading at its top"
  (settle-reports! #f)
  (views:set-point! v (line-start 101))
  (views:place! v (line-start 101) (views:edge start))
  (settle-reports! #f)
  (check-equal? '(101 101) (list (line-of (views:point v)) (line-of (views:edges-start (views:edges v c))))))

(test "C-n from the heading puts point on the tall line, and the view follows it there and stays once the page's reports settle"
  (test-user:press! c "C-n")
  (check-equal? 102 (line-of (views:point v)))
  (settle-reports! #f)
  (check-equal? '(102 101 #t) (list (line-of (views:point v)) (line-of (views:edges-start (views:edges v c))) (point-shown?)))
  (settle-reports! #f)
  (check-equal? '(102 101 #t) (list (line-of (views:point v)) (line-of (views:edges-start (views:edges v c))) (point-shown?))))

(test "scrolled by hand into the spacer above the drawn run, the view stays where the hand left it, and point comes into view"
  (scroll-by-hand! 500)
  (check-equal? '(43 26 #t) (list (line-of (views:point v)) (line-of (views:edges-start (views:edges v c))) (point-shown?))))
