#!tuna
(import (tuna) (test) (views) (buffers) (document) (options) (views-test page) (views-test text))

(options:set! views:scroll-margin 0 views:wrap-lines #t)

(define desktop (views-test/page:open 400))

(define (drawn v)
  (views-test/page:view-element desktop v)
  (let ([r (views:drawn-ranges v)])
    (assert (= (length r) 1))
    (car r)))

(define (ask! v lo hi)
  (views-test/page:report! desktop v 1 0 #t
    (cons "top" (vector lo 0.0)) (cons "bottom" (vector (+ lo 10) 0.0))
    (cons "ask" `(("rows" . ,(vector lo hi)))))
  (drawn v))

;; Each character carries a number of its own, so what an edit keeps of
;; what was drawn is told by number, whatever the drawing's rule.
(define (numbered n) (list->vector (iota n)))

(define next-number 1000000)

(define (edited-numbers numbers p out in)
  (let ([fresh (map (lambda (i) (set! next-number (+ next-number 1)) next-number) (iota in))])
    (list->vector (append (list-head (vector->list numbers) p) fresh (list-tail (vector->list numbers) (+ p out))))))

(define (numbers-in numbers r)
  (let loop ([p (car r)] [acc '()])
    (if (or (>= p (cdr r)) (>= p (vector-length numbers))) acc (loop (+ p 1) (cons (vector-ref numbers p) acc)))))

(define (lost asked drawn numbers)
  (let ([now (make-eqv-hashtable)] [alive (make-eqv-hashtable)])
    (for-each (lambda (n) (hashtable-set! now n #t)) (numbers-in numbers drawn))
    (vector-for-each (lambda (n) (hashtable-set! alive n #t)) numbers)
    (filter (lambda (n) (and (hashtable-ref alive n #f) (not (hashtable-ref now n #f)))) asked)))

(define one-line
  (let ([p (open-output-string)])
    (let loop ([i 0])
      (when (< i 40000)
        (put-char p (if (= (mod i 7) 6) #\space (integer->char (+ 97 (mod i 26)))))
        (loop (+ i 1))))
    (get-output-string p)))

(define (text-of b) (buffers:text-between (buffers:document b) 0 (- (document:length (buffers:document b)) 1)))

;; A seeded sequence of edits before, inside and after what is drawn,
;; and at its two ends: characters and newlines put in and taken out,
;; one to three at a time. What a page asked for stays drawn, whatever
;; is put in or taken out around it, until the page asks again, which
;; here it does after every ten edits, before the text put in between
;; its rows passes the most a page is drawn past what it asked for.
(define (random-edits! b v lo hi count)
  (let ([seed 12345] [numbers (numbered (string-length (text-of b)))] [asked '()])
    (define (random n)
      (set! seed (mod (+ (* seed 1103515245) 12345) 2147483648))
      (mod (quotient seed 65536) n))
    (let loop ([k 0] [first-loss '()])
      (if (= k count)
          first-loss
          (let* ([r (if (zero? (mod k 10))
                        (let ([r (ask! v lo hi)]) (set! asked (numbers-in numbers r)) r)
                        (drawn v))]
                 [size (vector-length numbers)]
                 [p (case (random 4)
                      [(0) (random (max 1 (car r)))]
                      [(1) (+ (car r) (random (max 1 (- (cdr r) (car r)))))]
                      [(2) (max 0 (+ (if (zero? (random 2)) (car r) (cdr r)) (random 5) -3))]
                      [else (min (- size 1) (+ (cdr r) (random (max 1 (- size (cdr r))))))])]
                 [p (min p (- size 1))]
                 [n (+ 1 (random 3))])
            (if (zero? (random 2))
                (let ([text (list->string (map (lambda (i) (if (zero? (random 4)) #\newline #\x)) (iota n)))])
                  (buffers:insert! b p text)
                  (set! numbers (edited-numbers numbers p 0 n)))
                (let ([out (min n (- size p))])
                  (buffers:replace! b p (+ p out) "")
                  (set! numbers (edited-numbers numbers p out 0))))
            (assert (= (vector-length numbers) (string-length (text-of b))))
            (let ([gone (lost asked (drawn v) numbers)])
              (loop (+ k 1) (if (and (null? first-loss) (pair? gone)) (list k (length gone)) first-loss))))))))

(test "random edits before, inside and after the rows a page asked for in a buffer of lines lose nothing the page asked for"
  (let* ([b (buffers:make (buffers:free-name "lines") (views-test/text:lines 300))] [v (views:make b)])
    (check-equal? '() (random-edits! b v 100 140 200))))

(test "random edits before, inside and after the rows a page asked for in one line cut into pieces lose nothing the page asked for"
  (let* ([b (buffers:make (buffers:free-name "one line") one-line)] [v (views:make b)])
    (check-equal? '() (random-edits! b v 20 40 200))))
