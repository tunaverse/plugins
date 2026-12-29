#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (commands) (keys) (layout) (web) (tables) (editing) (test-user)
        (views-test page) (views-test text) (views-test md))

(options:set! views:scroll-margin 2 views:wrap-lines #f)

(define desktop (views-test/page:open 400))
(define phone (views-test/page:open 200))

(define (client page) (views-test/page:client page))
(define report! views-test/page:report!)
(define (line-of v p) (views-test/text:line-of v p))
(define (line-start v n) (views-test/text:line-start v n))

(define target 1)

(commands:define-command (go-to-target)
  "Moves point to the position the test chose."
  (views:set-point! (views:current) target))

(keys:bind! keys:global "C-c g" go-to-target)

(define (go-to! page position)
  (set! target position)
  (test-user:press! (client page) "C-c g"))

(define v (layout:selected-view))
(define b (buffers:make (buffers:free-name "long") (views-test/text:lines 300)))
(views:set-buffer! v b)

(define (prop page name) (views-test/page:prop (views-test/page:view-element page v) name))

(define (field alist key) (and alist (views-test/page:field alist key)))

(define (kept page) (field (prop page "keep") "to"))

(define (drawn-lines page) (let ([d (views-test/page:drawn page v)]) (list (car d) (cadr d))))

;; What a keep or a placement names the primary cursor's caret by.
(define point-id #t)

(test "a command that moves point arms every page to keep the cursor's element in view under one number, and a page whose ask misses the cursor's row is drawn the rows around it"
  (report! desktop v 1 0 #t)
  (report! phone v 1 0 #t)
  (go-to! desktop (line-start v 40))
  (check-equal? (list point-id point-id) (list (kept desktop) (kept phone)))
  (check-equal? (field (prop desktop "keep") "n") (field (prop phone "keep") "n"))
  (let ([lines (drawn-lines phone)])
    (check (<= (car lines) 40 (cadr lines)))))

(test "keeping the cursor in view ends at a hand's rest, and a later command arms it again under a new number"
  (let ([before (field (prop desktop "keep") "n")])
    (report! desktop v 30 0 #t)
    (check-equal? '(#f #f) (list (kept desktop) (kept phone)))
    (go-to! desktop (line-start v 45))
    (check-equal? point-id (kept desktop))
    (check (not (eqv? before (field (prop desktop "keep") "n"))))))

(test "a command that takes the cursor further from what its page shows than the page shows lays it at the centre for every page"
  (let ([before (field (prop phone "place") "n")])
    (go-to! desktop (line-start v 200))
    (check-equal? (list point-id "center" point-id "center")
      (list (field (prop desktop "place") "to") (field (prop desktop "place") "at")
            (field (prop phone "place") "to") (field (prop phone "place") "at")))
    (check (not (eqv? before (field (prop phone "place") "n"))))))

(test "a step is drawn for the page that asked alone, with no keep, and a rest under the step's number is taken"
  (views-test/page:set-answer! desktop
    (lambda (name value)
      (when (equal? name "settled")
        (check-equal? #f (prop desktop "keep"))
        (check (field (prop phone "place") "to")))
      ((views-test/page:report-answer desktop v 220 (cons "rest" #t)) name value)))
  (test-user:press! (client desktop) "C-v")
  (check-equal? 220 (line-of v (views:edges-start (views:edges v #f))))
  (views-test/page:set-answer! desktop (lambda (name value) 'null)))

(test "a step whose answer never comes fails its command at the limit and gives that page's next place a number of its own"
  (let ([before (field (prop desktop "place") "n")])
    (timers:hold-clock!)
    (test-user:press! (client desktop) "C-v")
    (check (field (prop desktop "place") "by"))
    (check-equal? (list (list 'views:scroll-up (format "its page did not answer in ~a s" (web:answer-seconds))))
      (map (lambda (r) (list (condition-who r) (condition-message r)))
           (test-runner:reports-during (lambda () (timers:advance! (+ (web:answer-seconds) 0.1))) 1)))
    (timers:release-clock!)
    (test-user:settle)
    (let ([place (prop desktop "place")])
      (check-equal? #f (field place "by"))
      (check (not (eqv? before (field place "n"))))
      (check-equal? #t (field place "mine")))))

(test "M-> and M-< take point to the last and the first row, and every page keeps it in view"
  (test-user:press! (client desktop) "M->")
  (check-equal? 301 (line-of v (views:point v)))
  (check-equal? point-id (kept phone))
  (test-user:press! (client desktop) "M-<")
  (check-equal? 1 (line-of v (views:point v)))
  (check-equal? point-id (kept phone)))

(test "C-l draws the cursor's rows for every page"
  (report! phone v 250 0 #t)
  (go-to! desktop (line-start v 60))
  (report! phone v 250 0 #f)
  (test-user:press! (client desktop) "C-l")
  (let ([lines (drawn-lines phone)])
    (check (<= (car lines) 60 (cadr lines)))))

(test "a rest at the end of a view that tails keeps every page at the end, and one new to the view, which point moving ends"
  (buffers:with-buffer b (options:set-local! views:tail #t))
  (report! phone v 292 0 #t)
  (check-equal? '("end" "end") (list (kept phone) (kept desktop)))
  (let ([laptop (views-test/page:open 300)])
    (check-equal? "end" (field (views-test/page:prop (views-test/page:view-element laptop v) "keep") "to"))
    (web:close-client! (client laptop)))
  (go-to! desktop (line-start v 100))
  (check-equal? (list point-id point-id) (list (kept phone) (kept desktop)))
  (buffers:with-buffer b (options:unset-local! views:tail)))

(define (step! page keys top . overrides)
  (views-test/page:set-answer! page (apply views-test/page:report-answer page v top overrides))
  (let ([failed (map condition-message (test-runner:reports-during (lambda () (test-user:press! (client page) keys))))])
    (views-test/page:set-answer! page (lambda (kind value) 'null))
    failed))

(define (kept-by-a-new-page)
  (let* ([laptop (views-test/page:open 300)]
         [to (field (views-test/page:prop (views-test/page:view-element laptop v) "keep") "to")])
    (web:close-client! (client laptop))
    to))

(test "a page's step off the end of a view that tails lets go of it, for a page new to the view too, and one to the end, or that finds itself there, keeps it"
  (buffers:with-buffer b (options:set-local! views:tail #t))
  (report! phone v 292 0 #t)
  (check-equal? '() (step! phone "M-v" 280))
  (check-equal? '(#f #f) (list (kept phone) (kept-by-a-new-page)))
  (check-equal? '() (step! phone "C-v" 292))
  (check-equal? '("end" "end") (list (kept phone) (kept-by-a-new-page)))
  (check-equal? '("end of buffer") (step! phone "C-v" 292 '("state" . "end")))
  (check-equal? '("end" "end") (list (kept phone) (kept-by-a-new-page)))
  (buffers:with-buffer b (options:unset-local! views:tail)))

(test "a view is not at its end where a taller page shows the end of what the leading page reads above it"
  (buffers:with-buffer b (options:set-local! views:tail #t))
  (report! phone v 292 0 #t)
  (views:place! v (line-start v 285) (views:edge start))
  (test-user:settle)
  (check-equal? '(#f #f) (list (kept phone) (kept desktop)))
  (report! phone v 285 0 #f)
  (report! desktop v 282 0 #f)
  (check-equal? '(#f #f #f) (list (kept phone) (kept desktop) (kept-by-a-new-page)))
  (buffers:with-buffer b (options:unset-local! views:tail)))

(test "a command that takes a view from its end is not undone by a page that lays the place before the leading one"
  (buffers:with-buffer b (options:set-local! views:tail #t))
  (report! desktop v 282 0 #t)
  (check-equal? '("end" "end") (list (kept phone) (kept desktop)))
  (views:set-point! v (line-start v 100))
  (views:place! v (line-start v 100) (views:edge start))
  (test-user:settle)
  (report! phone v 100 0 #f)
  (check-equal? '(#f #f) (list (kept phone) (kept desktop)))
  (report! desktop v 100 0 #f)
  (check-equal? '(#f #f) (list (kept phone) (kept desktop)))
  (buffers:with-buffer b (options:unset-local! views:tail)))

(test "a place laid while no page shows a view takes it from its end"
  (let ([log (buffers:make (buffers:free-name "log") (views-test/text:lines 300))])
    (buffers:with-buffer log (options:set-local! views:tail #t))
    (views:set-buffer! v log)
    (let ([only (views-test/page:open 200)])
      (report! only v 292 0 #t)
      (check-equal? "end" (kept-by-a-new-page))
      (for-each (lambda (c) (web:close-client! c)) (web:clients)))
    (views:place! v (line-start v 100) (views:edge start))
    (test-user:settle)
    (check-equal? #f (kept-by-a-new-page))
    (set! desktop (views-test/page:open 400))
    (set! phone (views-test/page:open 200))
    (views:set-buffer! v b)))

(test "a hand that takes one page from the end takes every page from it"
  (buffers:with-buffer b (options:set-local! views:tail #t))
  (report! phone v 292 0 #t)
  (check-equal? "end" (kept phone))
  (report! desktop v 100 0 #t)
  (check-equal? '(#f #f #f) (list (kept phone) (kept desktop) (kept-by-a-new-page)))
  (buffers:with-buffer b (options:unset-local! views:tail)))

(test "turning tail on keeps a view at the end a hand left it at, and off, not"
  (report! desktop v 10 0 #t)
  (report! phone v 292 0 #t)
  (buffers:with-buffer b (options:set-local! views:tail #t))
  (check-equal? '("end" "end") (list (kept phone) (kept desktop)))
  (buffers:with-buffer b (options:unset-local! views:tail))
  (check-equal? '(#f #f) (list (kept phone) (kept desktop))))

(test "point a hand's rest at the end of a view that tails leaves out of view stays where it is"
  (buffers:with-buffer b (options:set-local! views:tail #t))
  (views:set-point! v (line-start v 5))
  (report! phone v 292 0 #t)
  (check-equal? 5 (line-of v (views:point v)))
  (buffers:with-buffer b (options:unset-local! views:tail)))

(define wide (buffers:make (buffers:free-name "wide") (string-append "short\n" (make-string 6000 #\x) "\nshort\n")))

(test "in a line cut across, the cursor's piece is drawn when a command moves the cursor there, and after the page asks, what it asks"
  (views:set-buffer! v wide)
  (report! desktop v 1 0 #t)
  (go-to! desktop (+ (line-start v 2) 5000))
  (let ([pieces (lambda () (map (lambda (e) (string->number (test-user:element-attribute e "data-tuna-piece")))
                                (test-user:elements-with (views-test/page:view-element desktop v) "data-tuna-piece")))])
    (check (memv 9 (pieces)))
    (report! desktop v 1 0 #f (cons "ask" '(("rows" . #(0 3)) ("pieces" . #(#(1 0 2))))))
    (check-equal? '(0 1) (pieces)))
  (views:set-buffer! v b))

(test "a cursor in text of a line cut across that the page is drawn no piece of is named to the page by no caret: inside what is left out, at the line's start where its first pieces are left out, and at its end where its last are"
  (views:set-buffer! v wide)
  (report! desktop v 1 0 #t)
  (let ([carets (lambda (position pieces)
                  (go-to! desktop position)
                  (report! desktop v 1 0 #f (cons "ask" `(("rows" . #(0 3)) ("pieces" . ,(vector pieces)))))
                  (prop desktop "carets"))]
        [start (line-start v 2)] [end (- (line-start v 3) 1)])
    (check-equal? #f (carets (+ start 5000) '#(1 0 2)))
    (check-equal? (vector (vector (+ start 700) 1 #t)) (carets (+ start 700) '#(1 0 2)))
    (check-equal? (vector (vector (+ start 1024) 1 #t)) (carets (+ start 1024) '#(1 0 2)))
    (check-equal? #f (carets (+ start 1025) '#(1 0 2)))
    (check-equal? #f (carets start '#(1 3 5)))
    (check-equal? (vector (vector (+ start 1536) 1 #t)) (carets (+ start 1536) '#(1 3 5)))
    (check-equal? (vector (vector start 1 #t)) (carets start '#(1 0 2)))
    (check-equal? #f (carets end '#(1 0 2)))
    (check-equal? (vector (vector end 1 #t)) (carets end '#(1 9 12))))
  (views:set-buffer! v b))

(test "a place at the cursor stays on the cursor's element through a wrap switch, and a place at the end edge lays its row inside the view"
  (go-to! desktop (line-start v 80))
  (test-user:press! (client desktop) "C-l")
  (views:set-option! v views:wrap-lines #t)
  (check-equal? point-id (field (prop desktop "place") "to"))
  (views:remove-option! v views:wrap-lines)
  (views:place! v (line-start v 120) (views:edge end))
  (check-equal? 1 (vector-ref (field (prop desktop "place") "to") 1)))

(test "switching wrapping on lays the place with no offset across and no piece at the left edge, and draws every page the rows around it"
  (views:set-buffer! v wide)
  (report! desktop v 1 0 #t (cons "x" 300) (cons "left" '#(#(1 6 0.5))))
  (report! phone v 1 0 #f (cons "ask" '(("rows" . #(0 3)))))
  (views:set-option! v views:wrap-lines #t)
  (let ([place (prop desktop "place")])
    (check-equal? '(0.0 #()) (list (field place "x") (field place "left"))))
  (check (< 3 (length (test-user:elements-with (views-test/page:view-element phone v) "data-tuna-row"))))
  (views:remove-option! v views:wrap-lines)
  (views:set-buffer! v b))

;; The page rests showing the pieces of the wide buffer's long line
;; from a quarter into its fifth to half of its eleventh, as rows where
;; lines wrap: row 0 is the line before it.
(define (rest-in-pieces! page)
  (report! page v 1 0 #t (cons "top" '#(5 0.25)) (cons "bottom" '#(11 0.5))))

(test "switching wrapping off where a piece of a line cut across is the top row lays that piece at the left edge, as far past the edge as it was above the top, on the line's own row"
  (views:set-buffer! v wide)
  (views:set-option! v views:wrap-lines #t)
  (go-to! desktop (line-start v 1))
  (rest-in-pieces! desktop)
  (views:set-option! v views:wrap-lines #f)
  (let ([place (prop desktop "place")])
    (check-equal? (list '#(1 0.0) (+ (* 4 512) 128.0) '#(#(1 4 0.25)))
      (list (field place "to") (field place "x") (field place "left"))))
  (views:remove-option! v views:wrap-lines)
  (views:set-buffer! v b))

(test "switching wrapping on where a piece of a line cut across stands at the left edge lays that piece at the top, as far above the top as it was past the edge: the top row's own, or the first in view where the view is further across than a line that is not cut is long"
  (views:set-buffer! v wide)
  (go-to! desktop (line-start v 1))
  (let ([switched (lambda (top x)
                    (report! desktop v top 0 #t (cons "x" x) (cons "left" '#(#(1 6 0.5))))
                    (views:set-option! v views:wrap-lines #t)
                    (let ([place (prop desktop "place")])
                      (views:remove-option! v views:wrap-lines)
                      (list (field place "to") (field place "x") (field place "left"))))])
    (check-equal? (list '#(7 0.5) 0.0 '#()) (switched 2 3328))
    ;; From the line above it, the view shows no other text so far across.
    (check-equal? (list '#(7 0.5) 0.0 '#()) (switched 1 3328))
    (check-equal? (list '#(0 0.0) 0.0 '#()) (switched 1 300)))
  (views:set-buffer! v b))

(test "a wrap switch keeps in view a cursor the page showed, one in the rows the page told as rows were counted then, and draws the piece that holds it; a cursor before those rows, or after them in the same line, brings no view to it, and has a caret only where its piece is among those drawn around the place"
  (views:set-buffer! v wide)
  (let* ([start (line-start v 2)]
         [switched (lambda (position)
                     (views:set-option! v views:wrap-lines #t)
                     (go-to! desktop position)
                     (rest-in-pieces! desktop)
                     (views:set-option! v views:wrap-lines #f)
                     (let ([seen (list (kept desktop) (prop desktop "carets"))])
                       (views:remove-option! v views:wrap-lines)
                       seen))])
    (options:set! views:hand-scroll-moves-point #f)
    (check-equal? (list point-id (vector (vector (+ start 3000) 1 #t))) (switched (+ start 3000)))
    (check-equal? (list point-id (vector (vector (+ start 5300) 1 #t))) (switched (+ start 5300)))
    (check-equal? (list #f (vector (vector (+ start 1500) 1 #t))) (switched (+ start 1500)))
    (check-equal? '(#f #f) (switched (+ start 5700)))
    (check-equal? '(#f #f) (switched (+ start 5990)))
    (options:unset! views:hand-scroll-moves-point))
  (views:set-buffer! v b))

(test "a wrap switch in a view that follows its cursor lays the place where the leading page last told the view is, not where the view was last placed"
  (views:set-buffer! v b)
  (report! desktop v 1 0 #t)
  (go-to! desktop (line-start v 40))
  (report! desktop v 30 0 #f)
  (views:set-option! v views:wrap-lines #t)
  (check-equal? '#(29 0.0) (field (prop desktop "place") "to"))
  (views:remove-option! v views:wrap-lines))

(test "a wrap switch before the page has told where a command's place left it keeps no cursor in view: nothing says the page shows it"
  (views:set-buffer! v b)
  (go-to! desktop (line-start v 40))
  (report! desktop v 38 0 #t)
  (views:place! v (line-start v 39) (views:edge start))
  (views:set-option! v views:wrap-lines #t)
  (check-equal? #f (kept desktop))
  (views:remove-option! v views:wrap-lines))

(test "the cursor at the very end of a line cut across is drawn, where lines wrap and where they do not"
  (views:set-buffer! v wide)
  (for-each
    (lambda (wrap?)
      (views:set-option! v views:wrap-lines wrap?)
      (go-to! desktop (- (line-start v 3) 1))
      (check-equal? (vector (vector (views:point v) 1 #t)) (prop desktop "carets")))
    '(#t #f))
  (views:remove-option! v views:wrap-lines)
  (views:set-buffer! v b))

(test "facts naming rows far past the view's end name its last row, and an offset across must be a finite number"
  (report! phone v 1 0 #f (cons "top" (vector (greatest-fixnum) 0.0)) (cons "ask" `(("rows" . ,(vector 0 (greatest-fixnum))))))
  (check-equal? (line-of v (- (document:length (buffers:document b)) 1))
                (line-of v (views:edges-start (views:edges v (client phone)))))
  (check-raises (test-runner:raised-with 'views "not a view's facts")
    ((tables:ref web:input-handlers "view") (client phone) (views-test/page:report-item phone v 1 0 #f (cons "x" +inf.0)))))

(test "a command that moves point arms every page under a new number, though no rest ended keeping the cursor in view, so a page whose rest was dropped is armed again"
  (views:set-buffer! v b)
  (report! desktop v 1 0 #t)
  (go-to! desktop (line-start v 20))
  (let ([before (field (prop desktop "keep") "n")])
    (report! desktop v 10 0 #t (cons "placed" 1))
    (check-equal? point-id (kept desktop))
    (go-to! desktop (line-start v 22))
    (check-equal? point-id (kept desktop))
    (check (not (eqv? before (field (prop desktop "keep") "n"))))))

(test "a report the leading page makes after keeping the cursor in view moved its view changes no page's screen"
  (views:set-buffer! v b)
  (report! desktop v 1 0 #t)
  (report! phone v 1 0 #t)
  (go-to! desktop (line-start v 30))
  (report! desktop v 14 0 #f)
  (report! phone v 20 0 #f)
  (let ([desktop-place (prop desktop "place")] [phone-place (prop phone "place")])
    (report! desktop v 15 0 #f)
    (check-equal? (list desktop-place phone-place) (list (prop desktop "place") (prop phone "place")))))

(test "in a line cut across, after C-l lays the cursor's line, a page that laid the place and asks for other pieces is drawn what it asks"
  (views:set-buffer! v wide)
  (report! desktop v 1 0 #t)
  (go-to! desktop (+ (line-start v 2) 5000))
  (test-user:press! (client desktop) "C-l")
  (let ([pieces (lambda () (map (lambda (e) (string->number (test-user:element-attribute e "data-tuna-piece")))
                                (test-user:elements-with (views-test/page:view-element desktop v) "data-tuna-piece")))])
    (check (memv 9 (pieces)))
    (report! desktop v 1 0 #f (cons "ask" '(("rows" . #(0 3)) ("pieces" . #(#(1 0 2))))))
    (check-equal? '(0 1) (pieces)))
  (views:set-buffer! v b))

(test "a page kept at the end of a buffer that tails is not kept at the end of the next buffer the view shows, and is again when the view shows the first one back"
  (let ([other (buffers:make (buffers:free-name "other") (views-test/text:lines 300))])
    (for-each (lambda (x) (buffers:with-buffer x (options:set-local! views:tail #t))) (list b other))
    (views:set-buffer! v b)
    (report! phone v 292 0 #t)
    (check-equal? "end" (kept phone))
    (views:set-buffer! v other)
    (check-equal? #f (kept phone))
    (views:set-buffer! v b)
    (check-equal? "end" (kept phone))
    (for-each (lambda (x) (buffers:with-buffer x (options:unset-local! views:tail))) (list b other))))

(define (replace-all! buffer)
  (buffers:replace! buffer 1 (- (document:length (buffers:document buffer)) 1)
    (apply string-append (map (lambda (i) (format "rows ~a\n" (+ i 1))) (iota 300)))))

(test "point put back in view after every row was replaced under a page a hand left lays no place, and arms the pages to keep the cursor in view"
  (let ([redrawn (buffers:make (buffers:free-name "redrawn") (views-test/text:lines 300))])
    (views:set-buffer! v redrawn)
    (report! desktop v 1 0 #t)
    (go-to! desktop (line-start v 105))
    (report! desktop v 100 0 #t)
    (let ([place (field (prop desktop "place") "n")] [keep (field (prop desktop "keep") "n")])
      (check-equal? #f (kept desktop))
      (replace-all! redrawn)
      (views:set-point! v (line-start v 105))
      (test-user:settle)
      (check-equal? place (field (prop desktop "place") "n"))
      (check-equal? #f (field (prop desktop "place") "at"))
      (check-equal? point-id (kept desktop))
      (check (not (eqv? keep (field (prop desktop "keep") "n")))))
    (views:set-buffer! v b)))

(test "a rewrite of every row leaves the view's place and what its page told at the rows they were at, by number, so a page that has not laid the place is drawn it there"
  (let ([redrawn (buffers:make (buffers:free-name "redrawn") (views-test/text:lines 300))])
    (views:set-buffer! v redrawn)
    (report! desktop v 1 0 #t)
    (report! desktop v 100 0 #t)
    (replace-all! redrawn)
    (test-user:settle)
    (check-equal? (list 100 100 99)
      (list (line-of v (views:edges-start (views:edges v #f))) (line-of v (views:edges-start (views:edges v (client desktop))))
            (vector-ref (field (prop phone "place") "to") 0)))
    (views:set-buffer! v b)))

(test "a place and facts older than the steps kept are left where a rewrite put them, at the text's start: no row is guessed for them, and point put back still lays no place"
  (let ([redrawn (buffers:make (buffers:free-name "redrawn") (views-test/text:lines 300))])
    (views:set-buffer! v redrawn)
    (report! desktop v 1 0 #t)
    (go-to! desktop (line-start v 105))
    (report! desktop v 100 0 #t)
    (let ([place (field (prop desktop "place") "n")])
      (do ([k 0 (+ k 1)]) ((= k 600))
        (buffers:insert! redrawn (- (document:length (buffers:document redrawn)) 1) "x"))
      (replace-all! redrawn)
      (views:set-point! v (line-start v 105))
      (test-user:settle)
      (check-equal? (list 1 1) (list (line-of v (views:edges-start (views:edges v #f))) (line-of v (views:edges-start (views:edges v (client desktop))))))
      (check-equal? (list place #f) (list (field (prop desktop "place") "n") (field (prop desktop "place") "at"))))
    (views:set-buffer! v b)))

(test "with facts no edit took, point taken far from what the page shows is still laid at the centre"
  (let ([live (buffers:make (buffers:free-name "live") (views-test/text:lines 300))])
    (views:set-buffer! v live)
    (report! desktop v 1 0 #t)
    (go-to! desktop (line-start v 105))
    (report! desktop v 100 0 #t)
    (buffers:insert! live 1 "x")
    (views:set-point! v (line-start v 250))
    (test-user:settle)
    (check-equal? (list point-id "center") (list (field (prop desktop "place") "to") (field (prop desktop "place") "at")))
    (views:set-buffer! v b)))

(test "a page drawn a view where its leading page has followed the cursor to is told beside it the offset across the view was left at; a page drawn the view's own place is told none, nor is any where lines wrap"
  (views:set-buffer! v b)
  (report! desktop v 1 0 #t (cons "x" 12))
  (check-equal? (list 12.0 #f) (list (field (prop desktop "place") "x") (field (prop desktop "place") "home")))
  (go-to! desktop (line-start v 12))
  (report! desktop v 3 0 #f (cons "x" 30))
  (check-equal? (list 30.0 12.0) (list (field (prop phone "place") "x") (field (prop phone "place") "home")))
  (check-equal? (list 12.0 #f) (list (field (prop desktop "place") "x") (field (prop desktop "place") "home")))
  (views:set-option! v views:wrap-lines #t)
  (check-equal? #f (field (prop phone "place") "home"))
  (views:remove-option! v views:wrap-lines))

(test "a place a command lays at an edge keeps the offset across the view was left at, and every page is told it"
  (views:set-buffer! v b)
  (report! desktop v 1 0 #t (cons "x" 12))
  (test-user:press! (client desktop) "C-l")
  (check-equal? (list "center" 12.0 "center" 12.0)
    (list (field (prop desktop "place") "at") (field (prop desktop "place") "home")
          (field (prop phone "place") "at") (field (prop phone "place") "home")))
  (check-equal? 12 (views:edges-across (views:edges v #f))))

(define (starts-at) (field (views-test/page:prop (views-test/page:view-element (views-test/page:open 400) v) "place") "to"))

(define (starts-after-late-report b row line)
  (views:set-buffer! v b)
  (report! desktop v 50 0 #t)
  (let ([late (views-test/page:report-item desktop v line 0 #t)])
    (for-each (lambda (name) (buffers:insert! b 1 (row name))) '("new 2\n" "new 1\n"))
    (web:post-report! (client desktop) late)
    (test-user:settle)
    (starts-at)))

(define (paragraph text) (views-test/md:para '() text))

(define (paragraphs word n) (map (lambda (i) (paragraph (format "~a ~a\n" word (+ i 1)))) (iota n)))

(define (paragraphs-buffer) (buffers:make (buffers:free-name "paragraphs") (apply views-test/md:doc '() (paragraphs "row" 300))))

(test "a report made at the view's top before rows came in above, and told after, leaves the view at its top; one made further down holds its row"
  (for-each
    (lambda (make row)
      (check-equal? '#(0 0.0) (starts-after-late-report (make) row 1))
      (check-equal? '#(11 0.0) (starts-after-late-report (make) row 10)))
    (list (lambda () (buffers:make (buffers:free-name "lines") (views-test/text:lines 300))) paragraphs-buffer)
    (list (lambda (name) name) paragraph)))

(define (rest-at-top!)
  (report! desktop v 50 0 #t)
  (report! desktop v 1 0 #t (cons "top" (vector 0 0.0))))

(test "a view at the top of folded or narrowed text, or of rows rewritten whole, starts a page opened later at its top when rows come in there"
  (let ([b (paragraphs-buffer)])
    (define (put! at) (buffers:insert! b at (paragraph "new\n")))
    (views:set-buffer! v b)
    (views:fold! v (+ (line-start v 1) 5) (- (line-start v 5) 1))
    (rest-at-top!)
    (put! 1)
    (check-equal? '#(0 0.0) (starts-at))
    (views:unfold! v (+ (line-start v 1) 5))
    (rest-at-top!)
    (buffers:reconcile! b (document:token (buffers:document b) 0) (paragraphs "other" 200))
    (check-equal? '#(0 0.0) (starts-at))
    (put! 1)
    (check-equal? '#(0 0.0) (starts-at))
    (let ([row (document:enclosing (buffers:document b) (+ (line-start v 20) 3))])
      (views:narrow! v (document:node-start row) (- (document:length (buffers:document b)) 1))
      (rest-at-top!)
      (put! (document:node-start row))
      (check-equal? '#(0 0.0) (starts-at)))
    (views:widen! v)))

(define (kept-range page) (field (prop page "keep") "range"))

(test "a keep names the range views:range-in-view gives for a view whose lines do not wrap"
  (options:set! views:wrap-lines #f)
  (views:set-buffer! v (buffers:make (buffers:free-name "cells") "alpha beta\n"))
  (go-to! desktop 3)
  (check-equal? #f (kept-range desktop))
  (options:set! views:range-in-view (lambda (view) (and (eq? view v) (< (views:point view) 6) (cons 1 6))))
  (check-equal? '#(1 6 3) (kept-range desktop))
  (options:set! views:wrap-lines #t)
  (check-equal? #f (kept-range desktop))
  (options:set! views:wrap-lines #f)
  (go-to! desktop 8)
  (check-equal? #f (kept-range desktop)))

(test "a procedure of views:range-in-view that raises, or returns what is not a range, is reported and the cursor alone is kept in view"
  (for-each
    (lambda (procedure message)
      (options:set! views:range-in-view procedure)
      (let ([range 'none])
        (check-equal? (list message) (map condition-message (test-runner:reports-during (lambda () (set! range (kept-range desktop))))))
        (check-equal? #f range)))
    (list (lambda (view) (error 'cells "no cells")) (lambda (view) '(9 . 2)))
    '("no cells" "the procedure returned what is not a range or #f"))
  (options:set! views:range-in-view #f))
