#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (undo) (echo-area) (options) (tables) (views rows) (web-test relay) (views-test settled) (views-test box)
        (views-test reader) (views-test prose))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 700] [height 600]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(buffers:define-layer looks)

(tables:set! views:span-properties 'large (lambda (v) (list (cons "style" "font-size: 1.7em; font-family: serif"))))
(tables:set! views:span-properties 'small (lambda (v) (list (cons "style" "font-size: 0.7em; font-family: sans-serif"))))

(define v (layout:selected-view))

(define id (views:id v))

(define b #f)

(define (show! buffer)
  (set! b buffer)
  (layout:switch-to-buffer buffer)
  (test-browser:wait-for-applied page)
  (settle!))

(define (settle!) (views-test/settled:settle! page id))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (now) (buffers:document b))

(define (line-start n) (document:line-start (now) n))

(define (cursor) (car (views:cursors v)))

(define (place) (list (views:point v) (views:cursor-side (cursor))))

(define source #f)

(define (read-move pos side goal rows)
  (let ([r (evaluate (views-test/reader:call "move" id (source) pos side (or goal 'null) rows))])
    (and (pair? r) (list (field r "pos") (field r "side") (field r "x") (field r "went")))))

(define (caret-agrees?)
  (let ([painted (test-browser:call (lambda () (views-test/box:caret page id)))]
        [want (evaluate (views-test/reader:call "caret" id (source) (views:point v) (views:cursor-side (cursor))))])
    (and painted (pair? want)
         (< (abs (- (rectangle-x painted) (field want "x"))) 2.5)
         (< (- (field want "top") 1) (+ (rectangle-y painted) (/ (rectangle-height painted) 2)) (+ (field want "bottom") 1)))))

(define goal #f)

(define (go! pos)
  (views:set-point! v pos)
  (test-browser:wait-for-applied page)
  (settle!)
  (set! goal #f))

;; A walk of presses of one key, each read by the reader before it is
;; pressed and compared after: every landing and caret must agree. A run
;; of moves by rows keeps one goal, whichever way each goes. The
;; positions the walk passed.
(define (walk! key rows steps)
  (let loop ([k 0] [passed '()])
    (if (= k steps)
        (reverse passed)
        (let* ([from (place)] [want (read-move (car from) (cadr from) goal rows)])
          (check-equal? rows (cadddr want))
          (test-browser:press! page key)
          (settle!)
          (check-equal? (list (car want) (cadr want)) (place))
          (check (caret-agrees?))
          (set! goal (caddr want))
          (loop (+ k 1) (cons (views:point v) passed))))))

(define (plain) (views-test/reader:plain b))

(test "rows that hold text of several fonts and sizes are walked as the reader walks them, down and back"
  (show! (buffers:make (buffers:free-name "mixed") (views-test/prose:text 60)))
  (for-each
    (lambda (line)
      (buffers:add-span! (buffers:layer b looks) (+ (line-start line) 20) (+ (line-start line) 70) '((large . #t)))
      (buffers:add-span! (buffers:layer b looks) (+ (line-start line) 90) (+ (line-start line) 160) '((small . #t))))
    '(2 4 6 7 9))
  (test-browser:wait-for-applied page)
  (settle!)
  (set! source plain)
  (go! (+ (line-start 2) 45))
  (let ([down (walk! "<down>" 1 14)])
    (check (> (document:line (now) (views:point v)) 6))
    (walk! "<up>" -1 14)
    (check-equal? (+ (line-start 2) 45) (views:point v))))

;; A line as the reader takes it, where a span's value replaces text
;; from START to END with what it draws, and another draws a prefix that
;; holds no position before PREFIXED.
(define (with-atoms line prefixed prefix start end shown)
  (let* ([doc (now)] [s (line-start line)] [e (- (line-start (+ line 1)) 1)] [between (lambda (a z) (buffers:text-between doc a z))])
    (list (cons "parts" (vector (vector s (between s prefixed)) (vector prefixed prefix 0) (vector prefixed (between prefixed start))
                                (vector start shown (- end start)) (vector end (between end e)))))))

(test "text a span replaces is one place to pass, and text a span draws before a position holds none: no move lands inside either, and each lands where the reader lands it"
  (show! (buffers:make (buffers:free-name "atoms") (views-test/prose:text 30)))
  (let* ([prefixed (+ (line-start 4) 30)] [start (+ (line-start 4) 100)] [end (+ start 12)])
    (buffers:add-span! (buffers:layer b looks) prefixed prefixed '((before . ">>>> ")))
    (buffers:add-span! (buffers:layer b looks) start end '((replace . "[an atom]")))
    (test-browser:wait-for-applied page)
    (settle!)
    (set! source
      (lambda ()
        (let ([lines (plain)])
          (vector-set! lines 3 (with-atoms 4 prefixed ">>>> " start end "[an atom]"))
          lines)))
    (for-each
      (lambda (column)
        (go! (+ (line-start 2) column))
        (let* ([down (walk! "<down>" 1 8)] [up (walk! "<up>" -1 8)])
          (check (not (exists (lambda (p) (< start p end)) (append down up))))))
      '(8 30 44 62))))

(test "a fold is one place in its row: moves across it land where the reader lands them, never inside it"
  (show! (buffers:make (buffers:free-name "folded") (views-test/prose:text 30)))
  (let* ([start (+ (line-start 4) 40)] [end (+ (line-start 6) 25)] [doc (now)])
    (views:fold! v start end)
    (test-browser:wait-for-applied page)
    (settle!)
    (set! source
      (lambda ()
        (let* ([lines (vector->list (plain))] [s (line-start 4)] [e (- (line-start 7) 1)])
          (list->vector
            (append (list-head lines 3)
                    (list (list (cons "parts" (vector (vector s (buffers:text-between doc s start)) (vector start "…" (- end start))
                                                      (vector end (buffers:text-between doc end e))))))
                    (list-tail lines 6))))))
    (for-each
      (lambda (column)
        (go! (+ (line-start 2) column))
        (let* ([down (walk! "<down>" 1 9)] [up (walk! "<up>" -1 9)])
          (check (exists (lambda (p) (>= p end)) down))
          (check (not (exists (lambda (p) (< start p end)) (append down up))))))
      '(10 38 55))))

(test "a count of 1,000 rows lands where fifty moves of 20 rows do, each of them read by the reader"
  (show! (buffers:make (buffers:free-name "long") (views-test/prose:text 700)))
  (set! source plain)
  (let ([start (+ (line-start 2) 33)])
    (go! start)
    (begin
      (walk! "C-u 2 0 C-n" 20 50)
      (let ([serial (place)])
        (go! start)
        (test-browser:press! page "C-u 1 0 0 0 C-n")
        (settle!)
        (check (> (views:point v) (line-start 300)))
        (check-equal? (car serial) (views:point v))))))

(test "a line cut into pieces is walked row by row, through piece after piece, as the reader walks it"
  (let ([long (apply string-append (map (lambda (i) (views-test/prose:line (+ 2 (* 7 i)))) (iota 40)))])
    (show! (buffers:make (buffers:free-name "pieces") (string-append "first\n" long "\nlast\n")))
    (set! source plain)
    (check (> (string-length long) wrap-whole-length))
    (check-equal? (vector 0 #t)
      (evaluate (format (string-append "(() => { const ps = [...document.getElementById('view-~a').children[1].querySelectorAll('[data-tuna-piece]')];"
                                       " return [Number(ps[0].dataset.tunaPiece), ps.length >= 4]; })()")
                        id)))
    (go! (+ (line-start 1) 3))
    (let* ([down (walk! "<down>" 1 20)] [up (walk! "<up>" -1 20)]
           [pieces (lambda (passed) (map (lambda (p) (quotient (- p (line-start 2)) 512)) (filter (lambda (p) (>= p (line-start 2))) passed)))])
      (check (>= (apply max (pieces down)) 3))
      (check-equal? (+ (line-start 1) 3) (views:point v)))))

;; The row of the reader's that holds a position: the first, top to
;; bottom, whose positions do.
(define (row-holding rows pos)
  (let loop ([i 0])
    (cond
      [(= i (vector-length rows)) #f]
      [(<= (vector-ref (vector-ref rows i) 0) pos (vector-ref (vector-ref rows i) 1)) i]
      [else (loop (+ i 1))])))

(test "in lines that run both ways a move by rows lands in the row below or above, as the reader tells the rows"
  (let ([mixed (apply string-append
                 (map (lambda (i) (format "~a latin words then \x5e9;\x5dc;\x5d5;\x5dd; \x5e2;\x5d5;\x5dc;\x5dd; \x5d8;\x5d5;\x5d1; and \x645;\x631;\x62d;\x628;\x627; \x628;\x627;\x644;\x639;\x627;\x644;\x645; again " i))
                      (iota 12)))])
    (show! (buffers:make (buffers:free-name "both ways") (string-append "first\n" mixed "\n" mixed "\nlast\n"))))
  (set! source plain)
  (go! (+ (line-start 2) 20))
  (let loop ([k 0] [rows-moved 0])
    (if (= k 10)
        (check-equal? 10 rows-moved)
        (let* ([rows (evaluate (views-test/reader:call "rows" id (source)))] [from (row-holding rows (views:point v))])
          (test-browser:press! page "<down>")
          (settle!)
          (let ([to (row-holding (evaluate (views-test/reader:call "rows" id (source))) (views:point v))])
            (check (memv (- to from) '(0 1)))
            (loop (+ k 1) (+ rows-moved (- to from))))))))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
