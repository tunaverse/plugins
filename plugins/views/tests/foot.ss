#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (tables) (layout) (web) (keys) (commands) (editing)
        (test-user) (views-test page) (views-test text) (views-test md))

(define page (views-test/page:open 400))
(define c (views-test/page:client page))
(define v (layout:selected-view))

(define report! views-test/page:report!)
(define (line-start n) (views-test/text:line-start v n))
(define (position-of text) (views-test/text:position-of v text))

(define (field value key) (let ([e (assoc key value)]) (and e (cdr e))))
(define (element) (views-test/page:view-element page v))
(define (prop name) (views-test/page:prop (element) name))
(define (attribute e name) (test-user:element-attribute e name))

(define (part slot) (find (lambda (e) (equal? slot (attribute e "slot"))) (test-user:elements (element) "view-lines")))
(define (foot-lines) (part "foot"))
(define (scrolled-lines) (part #f))

(define (rows e) (map (lambda (r) (string->number (attribute r "data-tuna-row"))) (test-user:elements-with e "data-tuna-row")))

(define (rows-above) (+ (string->number (attribute (car (views-test/page:stand-ins (element))) "data-tuna-count"))
                        (length (rows (scrolled-lines)))
                        (string->number (attribute (cadr (views-test/page:stand-ins (element))) "data-tuna-count"))))

(define (show! datum foot)
  (let ([b (buffers:make (buffers:free-name "foot") datum)])
    (buffers:with-buffer b (options:set-local! views:foot-start foot))
    (views:set-buffer! v b)
    (test-user:settle)
    b))

(define (from-line n) (lambda (view) (views-test/text:line-start view n)))

(define (last-lines n)
  (lambda (view)
    (let ([doc (buffers:document (views:buffer view))])
      (document:line-start doc (- (document:line doc (document:length doc)) n)))))

(define (set-point! p) (views:set-point! v p) (test-user:settle))

;; What a page tells of a view with the last rows above the foot at its
;; bottom edge.
(define (at-end-facts rest?)
  (let ([n (rows-above)])
    (list page v (- n 19) 0 rest? (cons "bottom" (vector (- n 1) 1))
          (cons "ask" (list (cons "rows" (vector (max 0 (- n 60)) n)))))))

(define (rest-at-end!) (apply report! (at-end-facts #t)))

(test "with no foot asked for, or none given, a view is drawn as one that has no such option"
  (let* ([b (show! (views-test/text:lines 200) #f)] [drawn (lambda () (format "~s" (element)))] [plain (drawn)])
    (buffers:with-buffer b (options:set-local! views:foot-start (lambda (view) #f)))
    (check-equal? plain (drawn))
    (check-equal? '(#f #f #f) (list (views:foot v) (prop "foot") (foot-lines)))))

(test "the foot is the rows from the line its position is in, numbered on from those above, whose stand-ins count none of it"
  (show! (views-test/text:lines 500) (lambda (view) (+ 3 (views-test/text:line-start view 498))))
  (check-equal? '(497 498 499 500) (rows (foot-lines)))
  (check-equal? (line-start 498) (views:foot v))
  (check-equal? 497 (rows-above))
  (check-equal? `(("rows" . 4) ("from" . ,(line-start 498)) ("point" . #f)) (prop "foot")))

(test "a view short enough to be drawn whole draws each row once"
  (show! (views-test/text:lines 20) (from-line 19))
  (check-equal? (iota 18) (rows (scrolled-lines)))
  (check-equal? '(18 19 20) (rows (foot-lines))))

(test "a foot that starts with a node takes the node whole, and leaves no empty element of it above"
  (show! (views-test/md:doc '() (views-test/md:para '() "above\n") (views-test/md:heading '() "below\n"))
         (lambda (view) (views-test/text:position-of view "below")))
  (check-equal? '(() 1) (list (test-user:elements (scrolled-lines) "heading") (length (test-user:elements (foot-lines) "heading"))))
  (check-equal? (- (position-of "below") 1) (views:foot v)))

(test "a node the foot starts inside is drawn in both parts, and no id is on two elements"
  (show! (views-test/md:doc '() (views-test/md:heading '() "one\ntwo\nthree\n"))
         (lambda (view) (views-test/text:position-of view "three")))
  (check-equal? '(1 1) (map (lambda (e) (length (test-user:elements e "heading"))) (list (scrolled-lines) (foot-lines))))
  (check-equal? '("one" "two" "three") (map test-user:element-text (test-user:elements (element) "line")))
  (let ([ids (map (lambda (e) (attribute e "id")) (test-user:elements-with (element) "id"))])
    (check-equal? '() (filter (lambda (id) (> (length (filter (lambda (x) (equal? x id)) ids)) 1)) ids))))

(test "a foot holds at most 200 rows, and those before them scroll with the rest"
  (show! (views-test/text:lines 1000) (from-line 300))
  (check-equal? (list 200 801) (list (length (rows (foot-lines))) (rows-above)))
  (check-equal? (line-start 802) (views:foot v)))

(test "a foot holds at most 16,384 positions, in whole lines, and there is none where the last line alone holds more"
  (let ([long (lambda (n) (make-string n #\x))])
    (show! (string-append (long 3000) "\n" (long 6000) "\n" (long 6000) "\n" (long 4500) "\nend") (from-line 1))
    (check-equal? (list (line-start 3) 3) (list (views:foot v) (length (test-user:elements (foot-lines) "line"))))
    (show! (string-append "above\n" (long 17000)) (from-line 2))
    (check-equal? '(#f #f) (list (views:foot v) (foot-lines)))))

(test "a line too wide for the view is drawn with all its pieces in the foot"
  (let ([b (show! (string-append (views-test/text:lines 5) (make-string 5000 #\x)) (from-line 6))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (check-equal? '("0" "0") (map (lambda (s) (attribute s "data-tuna-count")) (test-user:elements (foot-lines) "view-spacer")))
    (check-equal? 10 (length (test-user:elements (foot-lines) "piece")))))

(test "a view narrowed to text the foot does not start in has none"
  (show! (views-test/text:lines 50) (from-line 40))
  (views:narrow! v (line-start 1) (line-start 20))
  (check-equal? #f (begin (element) (views:foot v)))
  (views:narrow! v (line-start 20) (line-start 40))
  (check-equal? #f (begin (element) (views:foot v)))
  (views:narrow! v (line-start 45) (line-start 48))
  (check-equal? #f (begin (element) (views:foot v)))
  (views:narrow! v (line-start 30) (line-start 42))
  (check-equal? '("line 40" "line 41") (map test-user:element-text (test-user:elements (foot-lines) "line")))
  (views:widen! v))

(test "a fold over the line the foot starts at takes the row it joins into the foot"
  (show! (views-test/text:lines 50) (from-line 40))
  (views:fold! v (- (line-start 39) 1) (+ (line-start 41) 2))
  (check-equal? (line-start 38) (begin (element) (views:foot v))))

(test "a procedure that fails, or returns what is no position, is reported and gives no foot"
  (show! (views-test/text:lines 50) #f)
  (for-each
    (lambda (proc message)
      (buffers:with-buffer (views:buffer v) (options:set-local! views:foot-start proc))
      (check-equal? message (condition-message (car (test-runner:reports-during (lambda () (element)) 1))))
      (check-equal? #f (views:foot v)))
    (list (lambda (view) (error 'foot "no such line")) (lambda (view) 'end))
    '("no such line" "the procedure returned what is not a position in the view's buffer or #f")))

(test "the page edits the part point is in, and is told to keep point in view only above the foot"
  (show! (views-test/text:lines 300) (from-line 299))
  (set-point! (line-start 300))
  (check-equal? `(#f "true" #f (("rows" . 3) ("from" . ,(line-start 299)) ("point" . #t)))
    (list (attribute (scrolled-lines) "contenteditable") (attribute (foot-lines) "contenteditable") (prop "keep") (prop "foot")))
  (check-equal? (vector (vector (line-start 300) 1 #t)) (prop "carets"))
  (set-point! (line-start 290))
  (check-equal? '("true" #f #t)
    (list (attribute (scrolled-lines) "contenteditable") (attribute (foot-lines) "contenteditable") (and (prop "keep") #t))))

(test "a region over the boundary is told in both parts, with each line end it goes on past"
  (show! (views-test/text:lines 30) (from-line 29))
  (set-point! (+ (line-start 30) 2))
  (views:set-mark! v (+ (line-start 28) 2))
  (check-equal? (list (cons "text" (vector (vector (+ (line-start 28) 2) (line-start 29)) (vector (line-start 29) (+ (line-start 30) 2))))
                      (cons "ends" (vector (- (line-start 29) 1) (- (line-start 30) 1))))
    (prop "regions"))
  (views:set-mark! v #f))

(define (place) (let ([p (prop "place")]) (list (field p "to") (field p "at"))))

(test "a place in the foot is the end of the part above, and going to it takes point nowhere"
  (show! (views-test/text:lines 300) (from-line 299))
  (set-point! (line-start 300))
  (views:place! v (line-start 300) 'start)
  (check-equal? '(#(297 1) "end") (place))
  (test-user:press! c "C-l")
  (check-equal? '(#(297 1) "end") (place))
  (check-equal? (line-start 300) (views:point v)))

(test "a cursor in the foot far below what the page shows leaves the place as it was"
  (show! (views-test/text:lines 3000) (from-line 2999))
  (report! page v 100 0 #t)
  (set-point! (line-start 3000))
  (check-equal? '(#(99 0.0) #f) (place)))

(test "a view that shows its buffer again with its last point in the foot starts at the end above it"
  (let ([b (show! (views-test/text:lines 3000) (from-line 2999))])
    (views:set-last-point! b (line-start 3000))
    (let ([w (views:make (buffers:make (buffers:free-name "other") "x"))])
      (views:set-buffer! w b)
      (let ([p (views-test/page:prop (views-test/page:view-element page w) "place")])
        (check-equal? '(#(2997 1) "end") (list (field p "to") (field p "at"))))
      (views:drop! w))))

(test "a hand's scroll and a page's step leave point in the foot"
  (show! (views-test/text:lines 300) (from-line 299))
  (set-point! (line-start 300))
  (report! page v 100 0 #t)
  (check-equal? (line-start 300) (views:point v))
  (views-test/page:set-answer! page (views-test/page:report-answer page v 80))
  (test-user:press! c "M-v")
  (check-equal? (list (line-start 300) (line-start 80)) (list (views:point v) (views:edges-start (views:edges v c))))
  (options:with ([views:page-scroll-keeps-row #t])
    (views-test/page:set-answer! page (views-test/page:report-answer page v 100))
    (test-user:press! c "C-v"))
  (check-equal? (line-start 300) (views:point v)))

(test "a step that can go no further raises, and leaves point in the foot where another view's would go to the end"
  (let ([b (show! (views-test/text:lines 300) (from-line 299))])
    (buffers:with-buffer b (options:set-local! views:page-scroll-to-ends #t))
    (set-point! (line-start 300))
    (views-test/page:set-answer! page (views-test/page:report-answer page v 1 '("state" . "end")))
    (check-equal? '("beginning of buffer") (map condition-message (test-runner:reports-during (lambda () (test-user:press! c "M-v")) 1)))
    (check-equal? (line-start 300) (views:point v))))

(define (kept-at-end?) (equal? "end" (let ([k (prop "keep")]) (and k (field k "to")))))

(define (show-output!)
  (let ([b (show! (views-test/text:lines 300) (last-lines 1))])
    (buffers:with-buffer b (options:set-local! views:tail #t))
    (set-point! (line-start 300))
    b))

(test "a view that tails, at its end with point in the foot, is kept there however it came there, and through edits and moves in the foot"
  (let ([b (show-output!)])
    (check (not (kept-at-end?)))
    (apply report! (at-end-facts #f))
    (check (kept-at-end?))
    (buffers:insert! b (views:point v) "typed")
    (set-point! (+ (line-start 300) 2))
    (check (kept-at-end?))))

(test "point that leaves the foot lets go of the end, and back in it keeps the end only where the page still shows it"
  (show-output!)
  (rest-at-end!)
  (set-point! (line-start 290))
  (check (not (kept-at-end?)))
  (set-point! (line-start 300))
  (check (kept-at-end?))
  (set-point! (line-start 290))
  (report! page v 100 0 #f '("foot" . 2))
  (set-point! (line-start 300))
  (check (not (kept-at-end?))))

(test "a hand's rest away from the end lets go of it, so the end is kept by a number the page has not seen once it shows again"
  (show-output!)
  (rest-at-end!)
  (let ([first (field (prop "keep") "n")])
    (report! page v 100 0 #t)
    (check (not (kept-at-end?)))
    (apply report! (at-end-facts #f))
    (check (kept-at-end?))
    (check (not (eqv? first (field (prop "keep") "n"))))))

(test "whether a page was at the end goes by the rows it had, whatever has come in above the foot since"
  (let* ([b (show-output!)] [facts (at-end-facts #t)] [item (apply views-test/page:report-item facts)])
    (buffers:insert! b (line-start 300) "more\nand more\n")
    (web:post-report! c item)
    (test-user:settle)
    (check (kept-at-end?))))

(test "a page that asked for rows up to the foot is drawn those that come in before it"
  (let ([b (show-output!)])
    (rest-at-end!)
    (buffers:insert! b (line-start 300) "more\nand more\n")
    (test-user:settle)
    (check-equal? '(299 300) (list-tail (rows (scrolled-lines)) (- (length (rows (scrolled-lines))) 2)))
    (check-equal? '(301 302) (rows (foot-lines)))
    (check-equal? 0 (string->number (attribute (cadr (views-test/page:stand-ins (element))) "data-tuna-count")))))

(define (question) (prop "question"))
(define (measured) (filter (lambda (e) (equal? "measure" (attribute e "slot"))) (test-user:elements-with (element) "slot")))

(define (asked-by keys)
  (views-test/page:set-answer! page (lambda (kind value) 'null))
  (test-user:press-together! c keys)
  (test-user:settle)
  (let ([rows (map (lambda (e) (list (attribute e "data-tuna-from") (attribute e "data-tuna-to"))) (measured))] [q (field (question) "q")])
    (web:post-report! c
      (append (views-test/page:report-item page v 100 0 #f)
              `(("q" . ,q) ("state" . "ok") ("result" . (("at" . ,(views:view-mark v)) ("to" . ,(vector (vector (line-start 298) 1 0))))))))
    (test-user:settle)
    rows))

(test "a motion into the rows above is drawn beside them only while they are not drawn to the foot"
  (show! (views-test/text:lines 300) (from-line 299))
  (report! page v 100 0 #t)
  (set-point! (line-start 299))
  (check-equal? '(("296" "299")) (asked-by "C-p"))
  (check-equal? (line-start 298) (views:point v))
  (rest-at-end!)
  (set-point! (line-start 299))
  (check-equal? '() (asked-by "C-p")))

(define (marks view client start end)
  (list (list start "above") (list (- end 1) "below")))

(define (few view client start end)
  (and (> start (views-test/text:line-start view 200)) (list (list start "x"))))

(test "both parts have every gutter column that either draws, as wide as the wider"
  (show! (views-test/text:lines 300) (from-line 299))
  (views:place! v 1 'start)
  (tables:set! views:gutter-sources marks (views:gutter-column 1 "marks" 5))
  (tables:set! views:gutter-sources few (views:gutter-column 2 "few" 3))
  (let ([columns (lambda (e) (map (lambda (x) (attribute x "data-gutter")) (test-user:elements-with (car (test-user:elements e "line")) "data-gutter")))])
    (check-equal? '(("marks" "few") ("marks" "few")) (map columns (list (scrolled-lines) (foot-lines))))
    (check-equal? "10ch" (views-test/page:style-property (element) "--views-gutter-size")))
  (tables:remove! views:gutter-sources marks)
  (tables:remove! views:gutter-sources few))

(test "a view's edges say whether its page last showed the end, and that it shows it where no page has told"
  (show! (views-test/text:lines 300) (from-line 299))
  (check-equal? #t (views:edges-at-end? (views:edges v #f)))
  (rest-at-end!)
  (check-equal? #t (views:edges-at-end? (views:edges v c)))
  (report! page v 100 0 #t)
  (check-equal? #f (views:edges-at-end? (views:edges v c))))

(test "the foot is among the ranges drawn"
  (show! (views-test/text:lines 300) (from-line 299))
  (element)
  (check (member (cons (line-start 299) (- (document:length (buffers:document (views:buffer v))) 1)) (views:drawn-ranges v))))

(test "a view all of whose rows are in the foot draws none above it"
  (show! "prompt" (lambda (view) 0))
  (check-equal? '(() (0) 0) (list (rows (scrolled-lines)) (rows (foot-lines)) (rows-above))))
