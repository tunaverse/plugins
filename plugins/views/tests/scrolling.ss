(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (commands) (keys) (layout) (web) (test-user)
        (views-test page) (views-test text) (views-test md))

(options:set! views:scroll-margin 2 views:wrap-lines #f)

(define desktop (views-test/page:open 400))
(define phone (views-test/page:open 200))

(define (client page) (views-test/page:client page))
(define (drawn page view) (views-test/page:drawn page view))
(define (placement page view) (views-test/page:placement page view))
(define report! views-test/page:report!)
(define (line-of v p) (views-test/text:line-of v p))
(define (line-start v n) (views-test/text:line-start v n))

(define (make-buffer name content) (buffers:make (buffers:free-name name) content))

(define (number e name) (string->number (test-user:element-attribute e name)))

;; A key pressed at a client moves point, so that client leads the view.
(define target 1)

(commands:define-command (go-to-target)
  "Moves point to the position the test chose."
  (views:set-point! (views:current) target))

(keys:bind! keys:global "C-c g" go-to-target)

(define (go-to! page position)
  (set! target position)
  (test-user:press! (client page) "C-c g"))

(define (go-to-line! page line) (go-to! page (line-start v line)))

(define v (layout:selected-view))
(define b (make-buffer "long" (views-test/text:lines 300)))
(views:set-buffer! v b)

(define first-guess (views-test/page:first-guess))

(test "before its page reports a client is drawn a first guess of blocks on the side its place shows, half each side of a centre, and a new client is placed where the view is"
  (let ([n first-guess] [h (quotient first-guess 2)] [w (views:make b)])
    (check (< 0 n 300))
    (check-equal? (list 1 (+ n 1) (+ n 1) '() (list (- 301 n 1))) (drawn desktop v))
    (views:place! w (line-start w 150) (views:edge end))
    (check-equal? (list (- 150 n) 151 (+ n 2)) (list-head (drawn desktop w) 3))
    (views:place! w (line-start w 150) (views:edge center))
    (check-equal? (list (- 150 h) (+ 150 h) (+ (* 2 h) 1)) (list-head (drawn desktop w) 3))
    (views:drop! w))
  (check-equal? '((new position 1) (new position 1)) (list (placement desktop v) (placement phone v))))

;; A page 400 px tall shows lines 1 to 20 and asks for 41 more below; one
;; 200 px tall shows 1 to 10 and asks for 21. A run is kept while it holds
;; that and no more than twice it.
(test "a report names what the page wants beyond each edge, and its client is drawn that far"
  (report! desktop v 1 0 #f)
  (check (<= 59 (cadr (drawn desktop v)) 100))
  (report! phone v 1 0 #f)
  (check (<= 29 (cadr (drawn phone v)) 50)))

(test "a view made from another, as C-x 2 makes it, starts with each client's ask"
  (let ([w (views:make b)])
    (views:copy-state! v w)
    (check-equal? '(1 61 61 () (240)) (drawn desktop w))
    (check-equal? (drawn desktop v) (drawn desktop w))
    (views:drop! w)))

(test "a page whose top edge lies in a spacer names the row its counts put there and lays it itself, and is drawn there"
  (report! desktop v 150 0 #f)
  (check-equal? '((same position 1) (same position 1) 1 (110 210 101 (109) (91)))
    (list (placement desktop v) (placement phone v) (line-of v (views:edges-start (views:edges v #f))) (drawn desktop v)))
  (report! desktop v 150 0 #f)
  (check-equal? '((same position 1) (110 210 101 (109) (91))) (list (placement desktop v) (drawn desktop v))))

(test "once a hand scroll comes to rest the view's place moves, every other client is placed there once, and point comes into view"
  (report! desktop v 151 5 #t)
  (check-equal? '((same position 151) (new position 151) 151 154)
    (list (placement desktop v) (placement phone v) (line-of v (views:edges-start (views:edges v #f))) (line-of v (views:point v))))
  (report! desktop v 151 5 #t)
  (check-equal? '((same position 151) (same position 151)) (list (placement desktop v) (placement phone v))))

(test "a page's report on its own placement does not move the view, so pages of different sizes never place each other"
  (report! phone v 151 5 #f)
  (report! phone v 151 5 #t)
  (check-equal? '((same position 151) (same position 151) 151)
    (list (placement desktop v) (placement phone v) (line-of v (views:edges-start (views:edges v #f))))))

(test "a rest made under an older place than the newest is ignored, but its ask still brings the page a screen"
  (views:place! v (line-start v 200) (views:edge start))
  (check-equal? '((new top 200) (new top 200)) (list (placement desktop v) (placement phone v)))
  (let* ([e (views-test/page:view-element phone v)]
         [newest (views-test/page:field (views-test/page:prop e "place") "n")] [asks (views-test/page:prop e "asks")])
    (report! phone v 20 0 #t (cons "placed" (- newest 1)))
    (check-equal? 200 (line-of v (views:edges-start (views:edges v #f))))
    (check-equal? (+ asks 1) (views-test/page:prop (views-test/page:view-element phone v) "asks"))))

(test "a fling past what is drawn above reports from the spacer, and at rest the view goes there, point to the last line wholly in view"
  (report! desktop v 200 0 #f)
  (check-equal? '(160 260 101 (159) (41)) (drawn desktop v))
  (report! desktop v 60 7 #f)
  (check-equal? '((same top 200) (20 120 101 (19) (181)) 200 60)
    (list (placement desktop v) (drawn desktop v) (line-of v (views:edges-start (views:edges v #f))) (line-of v (views:edges-start (views:edges v (client desktop))))))
  (report! desktop v 60 7 #t)
  (check-equal? '(60 (new position 60) 77)
    (list (line-of v (views:edges-start (views:edges v #f))) (placement phone v) (line-of v (views:point v)))))

(test "a command that moves point has every client follow it, each in its own geometry"
  (go-to-line! phone 75)
  (check-equal? '((new follow 75) (new follow 75)) (list (placement desktop v) (placement phone v)))
  (report! phone v 68 0 #f)
  (report! desktop v 61 0 #f)
  (check-equal? '(61 68) (list (line-of v (views:edges-start (views:edges v (client desktop)))) (line-of v (views:edges-start (views:edges v (client phone))))))
  (check-raises (test-runner:raised-with 'views:edges "not a client or #f") (views:edges v 'nobody)))

(test "a page that scrolled past every drawn line while following point names its rows in the spacer, and is drawn them"
  (report! desktop v 250 0 #f)
  (check-equal? '((same center 75) (210 301 92 (209) ())) (list (placement desktop v) (drawn desktop v))))

(define (step-of value)
  (let ([by (assoc "by" value)]) (if by (list "by" (cdr by) (cdr (assoc "off" value))) (list "cells" (cdr (assoc "cells" value))))))

(test "C-v draws a step of the commanding client's view for its page alone, and its report places every page and moves point"
  (let* ([asked '()] [report-answer (views-test/page:report-answer desktop v 268)])
    (views-test/page:set-answer! desktop
      (lambda (name value)
        (set! asked (cons (step-of value) asked))
        (report-answer name value)))
    (test-user:press! (client desktop) "C-v")
    (check-equal? '((("by" #(0 1) 2)) 268 (new position 268) 270)
      (list (reverse asked) (line-of v (views:edges-start (views:edges v #f))) (placement phone v) (line-of v (views:point v))))))

(test "with a prefix C-v steps that many lines, the other way when negative, and with - a page the other way"
  (let* ([steps '()] [report-answer (views-test/page:report-answer desktop v 268)])
    (views-test/page:set-answer! desktop
      (lambda (name value)
        (set! steps (cons (step-of value) steps))
        (report-answer name value)))
    (test-user:press! (client desktop) "C-u 3 C-v")
    (test-user:press! (client desktop) "M-- 3 C-v")
    (test-user:press! (client desktop) "M-- C-v")
    (check-equal? '(("cells" #(0 3)) ("cells" #(0 -3)) ("by" #(0 -1) 2)) (reverse steps))))

(test "M-r moves point to the middle line the page names, then the top and bottom lines at the scroll margin; with a prefix, that line"
  (let ([asked '()])
    (views-test/page:set-answer! desktop
      (lambda (name value)
        (if (equal? name "row")
            (let* ([at (cdr (assoc "at" value))] [off (cdr (assoc "off" value))]
                   [mark (format "t~a" (line-start v (+ 270 (cond [(equal? at "center") 10] [(equal? at "start") (+ 2 off)] [else (- 17 off)]))))])
              (set! asked (cons (list at off) asked))
              `(("state" . "ok") ("result" . (("at" . ,(vector mark (views:view-mark v))) ("caret" . ,(vector mark 0))))))
            'null)))
    (test-user:press! (client desktop) "M-r")
    (check-equal? 280 (line-of v (views:point v)))
    (test-user:press! (client desktop) "M-r")
    (check-equal? 272 (line-of v (views:point v)))
    (test-user:press! (client desktop) "M-r")
    (check-equal? 287 (line-of v (views:point v)))
    (test-user:press! (client desktop) "C-u 5 M-r")
    (check-equal? 275 (line-of v (views:point v)))
    (check-equal? '(("center" 0) ("start" 0) ("end" 0) ("start" 3)) (reverse asked))
    (views-test/page:set-answer! desktop (lambda (name value) 'null))))

(test "C-l lays point's element at the centre, then the top, then the bottom"
  (go-to-line! desktop 70)
  (test-user:press! (client desktop) "C-l")
  (check-equal? '(new center 70) (placement desktop v))
  (check-equal? (format "view-~a-point" (views:id v))
                (views-test/page:field (views-test/page:prop (views-test/page:view-element desktop v) "place") "to"))
  (test-user:press! (client desktop) "C-l")
  (check-equal? '(new top 70) (placement desktop v))
  (test-user:press! (client desktop) "C-l")
  (check-equal? '(new bottom 70) (placement desktop v)))

(test "with a number C-l puts point on that row, counted from 0 at the top or from -1 at the bottom past the scroll margin, and with C-u alone at the centre"
  (define (placed)
    (append (placement desktop v)
            (list (views-test/page:field (views-test/page:prop (views-test/page:view-element desktop v) "place") "off"))))
  (go-to-line! desktop 70)
  (test-user:press! (client desktop) "C-u 5 C-l")
  (check-equal? '(new top 70 3) (placed))
  (test-user:press! (client desktop) "C-u 1 C-l")
  (check-equal? '(new top 70 0) (placed))
  (test-user:press! (client desktop) "C-u - 5 C-l")
  (check-equal? '(new bottom 70 2) (placed))
  (test-user:press! (client desktop) "M-- C-l")
  (check-equal? '(new bottom 70 0) (placed))
  (test-user:press! (client desktop) "C-u C-l")
  (check-equal? '(new center 70 0) (placed))
  (check-raises (test-runner:raised-with 'views:recenter-top-bottom "not a prefix argument") (views:recenter-top-bottom 'top)))

(test "work no client did places every client"
  (views:place! v (line-start v 10) (views:edge start))
  (check-equal? '((new top 10) (new top 10)) (list (placement desktop v) (placement phone v))))

(test "showing another buffer forgets what every page reported and asked, so a buffer of fewer blocks than the first guess is drawn whole"
  (report! phone v 100 0 #f)
  (views:set-buffer! v (make-buffer "short" (views-test/text:lines 30)))
  (check (< 31 first-guess))
  (check-equal? '(1 31 31 () ()) (drawn phone v))
  (views:set-buffer! v b))

(test "a view drawn again with no edit since is the same, its unchanged counts named from the version its previous screen showed"
  (report! phone v 1 0 #f)
  (views-test/page:view-element phone v)
  (buffers:insert! b (line-start v 200) "x")
  (let* ([edits (lambda () (views-test/page:prop (views-test/page:view-element phone v) "edits"))]
         [then (views-test/page:field (edits) "since")]
         [first (edits)])
    (check-equal? (- (views-test/page:field first "version") 1) then)
    (check-equal? first (edits)))
  (buffers:replace! b (line-start v 200) (+ (line-start v 200) 1) ""))

(test "a narrowed view's unchanged counts end where it ends, as its block count does"
  (let* ([n (make-buffer "narrowed" (views-test/text:lines 100))] [w (views:make n)])
    (views:narrow! w (line-start w 11) (line-start w 21))
    (views-test/page:view-element phone w)
    (buffers:insert! n (line-start w 15) "x")
    (let ([e (views-test/page:view-element phone w)])
      (check-equal? '(10 #(4 5)) (list (views-test/page:total-rows e) (views-test/page:field (views-test/page:prop e "edits") "kept"))))
    (views:drop! w)
    (buffers:kill! n)))

(test "an item keeps its element's id while text is inserted above it"
  (let ([id-of-line (lambda (line)
                      (test-user:element-attribute
                        (find (lambda (l) (equal? line (document:line (buffers:document b) (views-test/page:mark-position l))))
                              (test-user:elements (views-test/page:view-element phone v) "line"))
                        "id"))])
    (report! phone v 1 0 #f)
    (let ([before (id-of-line 20)])
      (buffers:replace! b (line-start v 2) (line-start v 2) "new\nlines\n")
      (check-equal? before (id-of-line 22)))))

(test "with a huge drawn-screens a client draws every item"
  (views:set-option! v views:drawn-screens 1e300)
  (report! phone v 1 0 #f (cons "ask" '(("rows" . #(0 99999999)))))
  (check-equal? '(1 303 303 () ()) (drawn phone v))
  (views:remove-option! v views:drawn-screens))

(test "a report that is not one is refused, and changes nothing"
  (let ([before (views:edges-start (views:edges v (client phone)))]
        [refused (lambda (post!)
                   (let* ([reported '()] [keep (lambda (next c) (set! reported (cons c reported)))])
                     (advice-add! report keep)
                     (post!)
                     (advice-remove! report keep)
                     (map (lambda (c) (list (condition-who c) (condition-message c))) reported)))])
    (check-equal? '((views "not a view's facts"))
      (refused (lambda () (web:post-report! (client phone) '(("type" . "view") ("id" . 1))) (test-user:settle))))
    (for-each
      (lambda (override)
        (check-equal? '((views "not a view's facts")) (refused (lambda () (report! phone v 150 0 #t override)))))
      (list '("top" . #(-2 0)) '("top" . #(5 2)) '("x" . -1) '("left" . #(1)) '("cells" . #(80))
            '("ask" . (("rows" . #(5 2)))) '("placed" . 1.5)))
    (check-equal? before (views:edges-start (views:edges v (client phone))))))

(test "an edge is one of views:edge's"
  (check-raises (test-runner:raised-with 'views:place! "not an edge") (views:place! v 1 'middle)))

(define (place-of page view) (views-test/page:prop (views-test/page:view-element page view) "place"))

(test "where lines do not wrap, the offset across is the page's in cells, a long line is drawn around the piece at the left edge, and a page's rest gives every page the place across"
  (let* ([wide (make-buffer "wide" (string-append (make-string 6000 #\a) "\n" (make-string 6000 #\x4E00) "\nshort\n"))]
         [s (views:make wide)]
         [pieces (lambda (line)
                   (let ([l (find (lambda (l) (equal? line (document:line (buffers:document wide) (views-test/page:mark-position l))))
                                  (test-user:elements (views-test/page:view-element desktop s) "line"))])
                     (map (lambda (g) (number g "data-tuna-piece")) (test-user:elements-with l "data-tuna-piece"))))])
    (report! desktop s 1 0 #t (cons "x" 2000) (cons "left" '#(#(0 6 0.5) #(1 3 0.25))))
    (check-equal? 2000 (views:edges-across (views:edges s (client desktop))))
    (check-equal? '((2 3 4 5 6 7 8 9 10) (0 1 2 3 4 5 6 7)) (list (pieces 1) (pieces 2)))
    (check-equal? '(2000.0 #(#(0 6 0.5) #(1 3 0.25)))
                  (let ([place (place-of phone s)]) (list (views-test/page:field place "x") (views-test/page:field place "left"))))))

(test "C-x < steps the commanding client's view sideways by its width less two columns, or by a prefix, and its report places every page"
  (let* ([wide (make-buffer "wide" (string-append (make-string 3000 #\a) "\n" (make-string 3000 #\x4E00) "\nshort\n"))]
         [asked #f])
    (views:set-buffer! v wide)
    (views-test/page:set-answer! desktop
      (lambda (name value)
        (set! asked (step-of value))
        ((views-test/page:report-answer desktop v 1 (cons "x" 2078)) name value)))
    (test-user:press! (client desktop) "C-x <")
    (check-equal? '("by" #(1 0) 2) asked)
    (check-equal? 2078 (views:edges-across (views:edges v (client desktop))))
    (check-equal? 2078.0 (views-test/page:field (place-of phone v) "x"))
    (test-user:press! (client desktop) "M-- 5 C-x <")
    (check-equal? '("cells" #(-5 0)) asked)
    (views:set-buffer! v b)))

(test "where lines wrap, each piece of a long line is a block, so a run that starts at a later piece draws from it, with nothing standing for the pieces before it on its row"
  (let ([one-line (make-buffer "one-line" (string-append (make-string 100000 #\a) "\n"))])
    (views:set-buffer! v one-line)
    (views:set-option! v views:wrap-lines #t)
    (go-to! desktop 60000)
    (let* ([e (views-test/page:view-element desktop v)]
           [first (number (car (test-user:elements-with e "data-tuna-piece")) "data-tuna-piece")])
      (check (< 0 first 117))
      (check-equal? (list first) (views-test/page:spacer-lines e "above")))
    (views:remove-option! v views:wrap-lines)
    (views:set-buffer! v b)))

(test "a view draws for a client or for none"
  (check-raises (test-runner:raised-with 'views:draw "not a client or #f") (views:draw v 'nobody)))

(test "a run's edges fall only between items, so a whole node is drawn all or not at all, and a run after it starts with it"
  (let* ([long (make-buffer "long-page"
                 (apply views-test/md:doc '()
                   (append (map (lambda (i) (views-test/md:para '() (format "para ~a\n" i))) (iota 50))
                           (list (apply views-test/md:grid '()
                                   (map (lambda (i) (views-test/md:para '() (format "cell ~a\n" i))) (iota 30))))
                           (map (lambda (i) (views-test/md:para '() (format "after ~a\n" i))) (iota 50)))))]
         [w (views:make long)])
    (views:set-option! w views:drawn-screens 0.5)
    (report! phone w 1 0 #f)
    (check-equal? '(1 16 16 () (85)) (drawn phone w))
    (report! phone w 40 0 #f)
    (report! phone w 40 0 #f)
    (check-equal? '(35 84 50 (34) (46)) (drawn phone w))
    (report! phone w 82 0 #f)
    (check-equal? '(48 97 50 (47) (33)) (drawn phone w))))

(test "following? holds while the view follows point, and not after a hand scroll at rest or an alignment"
  (views:set-buffer! v b)
  (go-to-line! desktop 30)
  (check (views:following? v))
  (report! desktop v 40 0 #t)
  (check (not (views:following? v)))
  (go-to-line! desktop 45)
  (check (views:following? v))
  (views:place! v (line-start v 45) (views:edge start))
  (check (not (views:following? v))))

(test "edges gives the starts of the rows at the edges and of the first and last rows wholly in view, as the page last reported them"
  (report! desktop v 40 0 #t)
  (check-equal? '(40 60 40 59)
    (let ([e (views:edges v (client desktop))])
      (map (lambda (p) (line-of v p)) (list (views:edges-start e) (views:edges-end e) (views:edges-first e) (views:edges-last e)))))
  (let ([fresh (views-test/page:open 400)])
    (check-equal? '(#f #f) (let ([e (views:edges v (client fresh))]) (list (views:edges-first e) (views:edges-last e))))))

(define (seen-of value names)
  `(("state" . "ok")
    ("result" . ,(list->vector
                   (fold-right (lambda (i acc) (if (and (pair? acc) (= i (car acc))) acc (cons i acc)))
                               '() (list-sort < (map string->number names)))))))

(define (questions page)
  (test-user:elements-with (test-user:screen (client page)) "question"))

(test "watch marks each range for the page asked, which answers once, and gives back that it could tell and, for each range in their order, the range where the page says it shows"
  (report! phone v 1 0 #t)
  (let* ([asked '()]
         [ranges (list (cons (line-start v 3) (+ (line-start v 3) 4)) (cons (line-start v 5) (- (line-start v 6) 1))
                       (cons (+ (line-start v 2) 1) (+ (line-start v 2) 2)))])
    (views-test/page:set-answer! phone
      (lambda (name value)
        (if (equal? name "shown")
            (begin (set! asked (cons value asked)) (seen-of value '("2" "0")))
            'null)))
    (check-equal? (list (list 'ok (car ranges) #f (caddr ranges))) (views:watch (client phone) (list (cons v ranges))))
    (check-equal? 1 (length asked))
    (check-equal? (format "view-~a" (views:id v)) (cdr (assoc "in" (car asked))))
    (check-equal? (list (list "2" (car (caddr ranges)) (cdr (caddr ranges))) (list "0" (car (car ranges)) (cdr (car ranges)))
                        (list "1" (car (cadr ranges)) (cdr (cadr ranges))))
                  (cdr (assoc "marks" (car asked))))
    (views-test/page:set-answer! phone (lambda (name value) 'null))))

(test "the marks and the question go once the page has answered; a watch a page does not answer fails at the limit, and its marks go too"
  (report! phone v 1 0 #t)
  (views-test/page:set-answer! phone (lambda (name value) (if (equal? name "shown") (seen-of value '("0")) 'null)))
  (check-equal? (list (list 'ok (cons (line-start v 3) (line-start v 4))))
                (views:watch (client phone) (list (list v (cons (line-start v 3) (line-start v 4))))))
  (test-user:settle)
  (let ([e (views-test/page:view-element phone v)])
    (check-equal? '() (test-user:elements-with e "data-tuna-range"))
    (check-equal? '() (questions phone)))
  (views-test/page:set-answer! phone (lambda (name value) 'null))
  (timers:hold-clock!)
  (let ([watcher (spawn-task
                   (lambda (restore)
                     (guard (e [(error? e) (list (condition-who e) (condition-message e))])
                       (views:watch (client phone) (list (list v (cons (line-start v 3) (line-start v 4))))))))])
    (test-user:settle)
    (check-equal? 1 (length (questions phone)))
    (timers:advance! (+ (web:answer-seconds) 0.1))
    (check-equal? (list 'views:watch (format "its page did not answer in ~a s" (web:answer-seconds)))
                  (let-values ([(how values) (join-task watcher)]) (car values)))
    (timers:release-clock!)
    (test-user:settle)
    (check-equal? '() (questions phone))))

(test "watch marks a range that ends where the text does, one element for each line it holds, and a view the client's last screen did not draw shows none"
  (let ([short (make-buffer "short" "one\ntwo")] [hidden (views:make b)] [marks #f])
    (views:set-buffer! v short)
    (test-user:settle)
    (views-test/page:set-answer! phone
      (lambda (name value)
        (if (equal? name "shown")
            (begin (set! marks (cdr (assoc "marks" value))) (seen-of value (map car marks)))
            'null)))
    (check-equal? '((ok (1 . 8))) (views:watch (client phone) (list (list v '(1 . 8)))))
    (check-equal? '(("0" 1 4) ("0" 5 8)) marks)
    (let ([fresh (views-test/page:open 400)])
      (views-test/page:set-answer! fresh
        (lambda (name value) (if (equal? name "shown") (seen-of value (map car (cdr (assoc "marks" value)))) 'null)))
      (check-equal? '((ok #f)) (views:watch (client fresh) (list (list hidden (cons (line-start hidden 3) (line-start hidden 4)))))))
    (views-test/page:set-answer! phone (lambda (name value) 'null))
    (views:set-buffer! v b)))

(test "watch takes a client and a list of views, each once with a list of ranges, each a start before its end; a view with no ranges is asked nothing"
  (check-raises (test-runner:raised-with 'views:watch "not a list of ranges, each a start before its end")
                (views:watch (client phone) (list (list v '(3 . 3)))))
  (check-raises (test-runner:raised-with 'views:watch "not a client") (views:watch 'phone '()))
  (check-raises (test-runner:raised-with 'views:watch "not a list of views, each with its ranges") (views:watch (client phone) (list v)))
  (check-raises (test-runner:raised-with 'views:watch "a view is asked about twice")
                (views:watch (client phone) (list (list v '(1 . 2)) (list v '(2 . 3)))))
  (check-equal? '((ok)) (views:watch (client phone) (list (list v))))
  (check-equal? '() (views:watch (client phone) '())))

(test "the offset across is each client's own page's, as it last reported it"
  (let* ([wide (make-buffer "wider" (string-append (make-string 3000 #\a) "\n"))] [s (views:make wide)])
    (report! desktop s 1 0 #t (cons "x" 2000))
    (report! phone s 1 0 #f (cons "x" 30))
    (check-equal? '(2000 30) (map (lambda (page) (views:edges-across (views:edges s (client page)))) (list desktop phone)))))

(test "with tail on, a page a hand left at the end of the view is kept at its end by a number of its own, and no other page is"
  (let ([log (make-buffer "log" (views-test/text:lines 30))]
        [kept-to (lambda (page) (let ([keep (views-test/page:prop (views-test/page:view-element page v) "keep")])
                                  (and keep (views-test/page:field keep "to"))))])
    (views:set-buffer! v log)
    (buffers:with-buffer log (options:set-local! views:tail #t))
    (check-equal? '(#f #f) (list (kept-to phone) (kept-to desktop)))
    (report! phone v 22 0 #t)
    (check-equal? '("end" #f) (list (kept-to phone) (kept-to desktop)))
    (views:set-buffer! v b)))

(define (reports-during thunk)
  (map (lambda (c) (list (condition-who c) (condition-message c))) (test-runner:reports-during thunk)))

(define (limit-answer name value)
  ((views-test/page:report-answer desktop v (line-of v (views:edges-start (views:edges v (client desktop)))) (cons "state" "end"))
   name value))

(test "M-v steps the view back, and C-v and M-v raise where the step moves nothing"
  (let ([asked '()])
    (views-test/page:set-answer! desktop
      (lambda (name value)
        (set! asked (cons (step-of value) asked))
        (limit-answer name value)))
    (check-equal? '((views:scroll-down "beginning of buffer"))
                  (reports-during (lambda () (test-user:press! (client desktop) "M-v"))))
    (check-equal? '((views:scroll-up "end of buffer"))
                  (reports-during (lambda () (test-user:press! (client desktop) "C-v"))))
    (check-equal? '(("by" #(0 -1) 2) ("by" #(0 1) 2)) (reverse asked))))

(test "C-x > steps the view's lines right, sideways and back"
  (let ([asked #f])
    (views-test/page:set-answer! desktop
      (lambda (name value)
        (set! asked (step-of value))
        (limit-answer name value)))
    (reports-during (lambda () (test-user:press! (client desktop) "C-x >")))
    (check-equal? '("by" #(-1 0) 2) asked)))
