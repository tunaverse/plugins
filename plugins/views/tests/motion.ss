(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (layout) (editing) (web) (timers) (keys) (commands)
        (test-user) (views-test page) (views-test text))

(options:set! views:scroll-margin 0)

(define desktop (views-test/page:open 400))
(define c (views-test/page:client desktop))

(define v (layout:selected-view))
(define b (buffers:make (buffers:free-name "long") (views-test/text:lines 6000)))
(views:set-buffer! v b)

(define (line-start n) (views-test/text:line-start v n))

(define (field value key) (let ([e (assoc key value)]) (and e (cdr e))))

(define silent (lambda (name value) 'null))

(define (element) (views-test/page:shown-element desktop v))

(define (question) (views-test/page:prop (element) "question"))

(define (segments)
  (filter (lambda (e) (equal? "measure" (test-user:element-attribute e "slot"))) (test-user:elements-with (element) "slot")))

(define (segment-rows)
  (map (lambda (e)
         (map (lambda (name) (let ([n (test-user:element-attribute e name)]) (and n (string->number n)))) '("data-tuna-from" "data-tuna-to")))
       (segments)))

(define (mark) (views:view-mark v))

;; The line at the page's top edge in the facts an answer carries.
(define top (make-parameter 10))

(define (with-facts state overrides . fields)
  (let* ([q (field (question) "q")]
         [facts (apply views-test/page:report-item desktop v (top) 0 #f overrides)])
    (test-user:settle)
    (append facts `(("q" . ,q) ("state" . ,state)) fields)))

(define (bare state . fields)
  (append `(("type" . "view") ("id" . ,(views:id v)) ("q" . ,(field (question) "q")) ("state" . ,state)) fields))

(define (answer! item)
  (web:post-report! c item)
  (test-user:settle))

(define (landed . landings) `("result" . (("at" . ,(mark)) ("to" . ,(list->vector landings)))))

(define (ended ends . landings) `("result" . (("at" . ,(mark)) ("to" . ,(list->vector landings)) ("ended" . ,ends))))

(define (short . routes) `("result" . (("at" . ,(mark)) ("short" . ,(list->vector routes)))))

;; The page rests with line 10 at its top edge, which brings point into
;; what it shows, so the cursors are set after.
(define (start! . lines)
  (views-test/page:set-answer! desktop silent)
  (for-each (lambda (c) (views:remove-cursor! v c)) (cdr (views:cursors v)))
  (views:set-point! v (line-start 12))
  (test-user:settle)
  (views-test/page:report! desktop v 10 0 #t)
  (views:set-point! v (line-start (car lines)))
  (for-each (lambda (line) (views:add-cursor! v (line-start line))) (cdr lines))
  (test-user:settle))

(define (press! keys)
  (test-user:press-together! c keys)
  (test-user:settle))

(define (failure thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(define (points) (map views:cursor-point (views:cursors v)))

(define (cursor) (car (views:cursors v)))

(timers:hold-clock!)

(test "a move by rows asks the page with the count and each cursor's position, side and goal, and moves nothing until it answers"
  (start! 12)
  (press! "C-n")
  (check-equal? (list "move" 1 (vector (vector (line-start 12) 1 'null)))
    (list (field (question) "kind") (field (question) "rows") (field (question) "cursors")))
  (check-equal? (list (line-start 12)) (points))
  (check-equal? '() (segments))
  (answer! (with-facts "ok" '() (landed (vector (+ (line-start 13) 2) -1 31.5))))
  (check-equal? (list (+ (line-start 13) 2) -1 31.5 #f)
    (list (views:point v) (views:cursor-side (cursor)) (views:cursor-goal-x (cursor)) (question)))
  (check-equal? (vector (vector (+ (line-start 13) 2) -1 #t)) (views-test/page:prop (element) "carets")))

(test "the next move by rows carries the goal the last one kept, and a move after any other command carries none"
  (start! 12)
  (press! "C-n")
  (answer! (with-facts "ok" '() (landed (vector (+ (line-start 13) 2) 1 31.5))))
  (press! "C-p")
  (check-equal? (list -1 (vector (vector (+ (line-start 13) 2) 1 31.5))) (list (field (question) "rows") (field (question) "cursors")))
  (answer! (with-facts "ok" '() (landed (vector (+ (line-start 12) 2) 1 31.5))))
  (press! "C-f C-n")
  (check-equal? (vector (vector (+ (line-start 12) 3) 1 'null)) (field (question) "cursors"))
  (answer! (with-facts "ok" '() (landed (vector (+ (line-start 13) 3) 1 44)))))

(test "a count asks for that many rows, and a key typed behind the move runs once the cursors have landed"
  (start! 12)
  (let ([before (document:length (buffers:document b))])
    (press! "C-u 5 C-n x")
    (check-equal? (list 5 before) (list (field (question) "rows") (document:length (buffers:document b))))
    (answer! (with-facts "ok" '() (landed (vector (line-start 17) 1 0))))
    (check-equal? (list (+ (line-start 17) 1) #\x) (list (views:point v) (document:token (buffers:document b) (- (views:point v) 1))))
    (buffers:replace! b (- (views:point v) 1) (views:point v) "")))

(test "a way that met the content's end lands where the page says, and the command raises that the buffer ends only where the primary stayed"
  (start! 5999 6000)
  (let ([last (list (+ (line-start 6000) 2) (line-start 6000))])
    (press! "C-u 3 C-n")
    (answer! (with-facts "end" '() (ended (vector 0 1) (vector (car last) 1 0) (vector (cadr last) 1 0))))
    (check-equal? last (points))
    (press! "C-n")
    (check-equal? '((editing:next-line "end of buffer"))
      (failure (lambda () (answer! (with-facts "end" '() (ended (vector 0 1) (vector (car last) 1 0) (vector (cadr last) 1 0)))))))
    (check-equal? last (points))))

(test "an end the page names for a way that was not drawn to the view's end, or with no way named, is refused and nothing moves"
  (start! 12)
  (press! "C-n")
  (check-equal? '((editing:next-line "its page's answer is not one its question allows"))
    (failure (lambda () (answer! (with-facts "end" '() (ended (vector 0) (vector (line-start 13) 1 0)))))))
  (press! "C-n")
  (check-equal? '((editing:next-line "its page's answer is not one its question allows"))
    (failure (lambda () (answer! (with-facts "end" '() (ended (vector) (vector (line-start 13) 1 0)))))))
  (check-equal? (list (list (line-start 12)) #f) (list (points) (question))))

(test "a cursor whose way lies outside the rows drawn for the page is drawn its way beside them, with no id in it, and a way inside them is not"
  (start! 12 250)
  (press! "C-n")
  (check-equal? '((249 252)) (segment-rows))
  (check-equal? '() (apply append (map (lambda (s) (test-user:elements-with s "id")) (segments))))
  (check-equal? '("line 250" "line 251" "line 252") (map test-user:element-text (test-user:elements (car (segments)) "line")))
  (answer! (with-facts "ok" '() (landed (vector (line-start 13) 1 0) (vector (line-start 251) 1 0))))
  (check-equal? (list (list (line-start 13) (line-start 251)) '()) (list (points) (segments))))

(test "a way the page says was short is drawn longer by the share of rows found and asked again under a new number; neither cursor moves meanwhile"
  (start! 12 250)
  (press! "C-u 4 C-n")
  (check-equal? '((249 255)) (segment-rows))
  (let ([first (field (question) "q")])
    (answer! (with-facts "short" '() (short (vector 1 2))))
    (check-equal? (list #t (list (line-start 12) (line-start 250)) '((249 263)))
      (list (> (field (question) "q") first) (points) (segment-rows)))
    (answer! (with-facts "ok" '() (landed (vector (line-start 16) 1 0) (vector (line-start 262) 1 0))))
    (check-equal? (list (list (line-start 16) (line-start 262)) #f '()) (list (points) (question) (segments)))))

(test "a short answer that names no way, or a way already drawn to the view's end, is refused"
  (start! 12)
  (press! "C-n")
  (check-equal? '((editing:next-line "its page's answer is not one its question allows"))
    (failure (lambda () (answer! (with-facts "short" '() (short))))))
  (start! 6000)
  (press! "C-u 3 C-n")
  (check-equal? '((editing:next-line "its page's answer is not one its question allows"))
    (failure (lambda () (answer! (with-facts "short" '() (short (vector 0 1)))))))
  (check-equal? (list (list (line-start 6000)) #f) (list (points) (question))))

(test "a move whose page answers short six times fails by its command's name, the key typed behind it is not run, and nothing is drawn for it again"
  (start! 12)
  (let ([before (document:length (buffers:document b))])
    (press! "C-n x")
    (for-each (lambda (i) (answer! (with-facts "short" '() (short (vector 0 0))))) '(1 2 3 4 5))
    (check-equal? "move" (field (question) "kind"))
    (check-equal? '((editing:next-line "its page had not laid out the move's rows after 6 answers, so 1 input typed after it was not run"))
      (failure (lambda () (answer! (with-facts "short" '() (short (vector 0 0)))))))
    (check-equal? (list (list (line-start 12)) before #f '()) (list (points) (document:length (buffers:document b)) (question) (segments)))))

(test "an answer read before an edit is asked again, with the cursors as the edit left them, and the move lands by the second answer"
  (start! 12)
  (press! "C-n")
  (let ([old (with-facts "ok" '() (landed (vector (line-start 13) 1 0)))] [first (field (question) "q")])
    (buffers:replace! b 1 1 "zz")
    (test-user:settle)
    (answer! old)
    (check-equal? (list #t (vector (vector (line-start 12) 1 'null)) (list (line-start 12)))
      (list (> (field (question) "q") first) (field (question) "cursors") (points)))
    (answer! (with-facts "ok" '() (landed (vector (line-start 13) 1 0))))
    (check-equal? (list (list (line-start 13)) #f) (list (points) (question))))
  (buffers:replace! b 1 3 ""))

(test "a buffer that changes before each of six answers fails the move by saying so"
  (start! 12)
  (press! "C-n")
  (let ([edit-and-answer! (lambda ()
                            (let ([old (with-facts "ok" '() (landed (vector (line-start 13) 1 0)))])
                              (buffers:replace! b 1 1 "z")
                              (test-user:settle)
                              (answer! old)))])
    (for-each (lambda (i) (edit-and-answer!)) '(1 2 3 4 5))
    (check-equal? '((editing:next-line "its buffer changed while its page read each of 6 answers"))
      (failure edit-and-answer!))
    (check-equal? (list (list (line-start 12)) #f) (list (points) (question))))
  (buffers:replace! b 1 7 ""))

(test "an answer for cursors that have moved since the page was asked is asked again"
  (start! 12)
  (press! "C-n")
  (let ([old (with-facts "ok" '() (landed (vector (line-start 13) 1 0)))])
    (views:set-point! v (line-start 20))
    (test-user:settle)
    (answer! old)
    (check-equal? (list (vector (vector (line-start 20) 1 'null)) (list (line-start 20))) (list (field (question) "cursors") (points)))
    (answer! (with-facts "ok" '() (landed (vector (line-start 21) 1 0))))
    (check-equal? (list (line-start 21)) (points))))

(define (refused result)
  (start! 12 14)
  (press! "C-n")
  (let ([failed (failure (lambda () (answer! (with-facts "ok" '() result))))])
    (list (cadr (car failed)) (points) (question))))

(test "an answer that does not land every cursor on a stop inside the view, on a side, at a goal that is a number, is refused and no cursor moves"
  (let ([unread (list "its page's answer is not one its question allows" (list (line-start 12) (line-start 14)) #f)]
        [good (vector (line-start 13) 1 0)])
    (check-equal? unread (refused (landed good)))
    (check-equal? unread (refused (landed good good good)))
    (check-equal? unread (refused (landed good (vector (+ (document:length (buffers:document b)) 5) 1 0))))
    (check-equal? unread (refused (landed good (vector (line-start 15) 0 0))))
    (check-equal? unread (refused (landed good (vector (line-start 15) 1 "far"))))
    (check-equal? unread (refused (landed good (vector 0 1 0))))
    (check-equal? unread (refused `("result" . (("to" . ,(vector good good))))))
    (check-equal? unread (refused `("result" . (("at" . ,(mark))))))
    (check-equal? (list "its page answered for another view" (list (line-start 12) (line-start 14)) #f)
      (refused `("result" . (("at" . "v99999.0.0") ("to" . ,(vector good good))))))))

(buffers:define-kind motion-page (content nodes))
(buffers:define-kind motion-block)
(buffers:define-kind motion-word (inline))

(test "a landing off a stop is taken at the stop of its place where that stop lies between the least and the greatest position the page names as laid at the landing's point; one that names no such positions, or two that end short of the stop, do not hold the landing or are no two positions of the view in order, is refused, as is the end of a block whose stop is the next block's start"
  (let ([nodes (buffers:make (buffers:free-name "nodes")
                 (motion-page '()
                   (motion-block '() "ab" (motion-word '() "cd") (motion-word '() "ef") " gh\n")
                   (motion-block '() "ij" (motion-word '() "kl") (motion-word '() "mn") " op\n")
                   (motion-block '() "abc")
                   (motion-block '() "def\n")))])
    (views:set-buffer! v nodes)
    (test-user:settle)
    (views-test/page:report! desktop v 1 0 #t)
    (let* ([from (views-test/text:position-of v "cd")]
           [off (+ (views-test/text:position-of v "kl") 2)]
           [stop (buffers:stop nodes off)]
           [end (+ (views-test/text:position-of v "abc") 3)]
           [move (lambda (result)
                   (views:set-point! v from)
                   (test-user:settle)
                   (press! "C-n")
                   (let ([failed (test-runner:reports-during
                                   (lambda () (parameterize ([top 1]) (answer! (with-facts "ok" '() result)))))])
                     (list (map condition-message failed) (views:point v) (views:cursor-side (cursor)) (question))))]
           [unread (list (list "its page's answer is not one its question allows") from 1 #f)])
      (check-equal? (+ off 2) stop)
      (check-equal? (list '() stop 1 #f) (move (landed (vector off -1 7 (vector off stop)))))
      (check-equal? (list '() stop -1 #f) (move (landed (vector stop -1 7 (vector off stop)))))
      (check-equal? unread (move (landed (vector off 1 7))))
      (check-equal? unread (move (landed (vector off 1 7 (vector off (+ off 1))))))
      (check-equal? unread (move (landed (vector off 1 7 (vector from off)))))
      (check-equal? unread (move (landed (vector off 1 7 (vector (+ off 1) stop)))))
      (check-equal? unread (move (landed (vector off 1 7 (vector stop off)))))
      (check-equal? unread (move (landed (vector off 1 7 (vector off off)))))
      (check-equal? unread (move (landed (vector off 1 7 (vector off (+ (document:length (buffers:document nodes)) 5))))))
      (check-equal? unread (move (landed (vector off 1 7 (vector stop)))))
      (check-equal? unread (move (landed (vector off 1 7 (vector off (+ off 1) stop)))))
      (check-equal? unread (move (landed (vector off 1 7 (vector off "x")))))
      (check-equal? unread (move (landed (vector off 1 7 stop))))
      (check-equal? unread (move (landed (vector off 1 7 (vector off stop) 0))))
      (check (not (= end (buffers:stop nodes end))))
      (check-equal? unread (move (landed (vector end 1 7)))))
    (views:set-buffer! v b)
    (buffers:kill! nodes)))

(buffers:define-kind motion-barred (inline) (stops none))

(test "a landing inside text whose kind lets no cursor stand there is refused, whatever the page names beside it; at the node's edge it is taken at the stop outside the node; and a stop the page names by another position lands on the side the page gives for it, the downstream side where it gives none"
  (let ([nodes (buffers:make (buffers:free-name "barred")
                 (motion-page '()
                   (motion-block '() "ab" (motion-barred '() "cdef") " gh\n")
                   (motion-block '() "ij" (motion-word '() "kl") (motion-word '() "mn") " op\n")))])
    (views:set-buffer! v nodes)
    (test-user:settle)
    (views-test/page:report! desktop v 1 0 #t)
    (let* ([from (views-test/text:position-of v "ij")]
           [inside (+ (views-test/text:position-of v "cdef") 2)]
           [first (views-test/text:position-of v "cdef")]
           [off (+ (views-test/text:position-of v "kl") 2)]
           [stop (buffers:stop nodes off)]
           [move (lambda (result)
                   (views:set-point! v from)
                   (test-user:settle)
                   (press! "C-p")
                   (let ([failed (test-runner:reports-during
                                   (lambda () (parameterize ([top 1]) (answer! (with-facts "ok" '() result)))))])
                     (list (map condition-message failed) (views:point v) (views:cursor-side (cursor)) (question))))]
           [unread (list (list "its page's answer is not one its question allows") from 1 #f)])
      (check-equal? #f (buffers:stop nodes inside))
      (check-equal? (- first 1) (buffers:stop nodes first))
      (check-equal? unread (move (landed (vector inside 1 7))))
      (check-equal? unread (move (landed (vector inside 1 7 (vector (- inside 1) (+ inside 1))))))
      (check-equal? unread (move (landed (vector inside 1 7 (vector (- first 1) (+ inside 1)) -1))))
      (check-equal? (list '() (- first 1) 1 #f) (move (landed (vector first 1 7 (vector (- first 1) first)))))
      (check-equal? (list '() stop -1 #f) (move (landed (vector off -1 7 (vector off stop) -1))))
      (check-equal? (list '() stop 1 #f) (move (landed (vector off -1 7 (vector off stop) 1))))
      (check-equal? (list '() stop 1 #f) (move (landed (vector off -1 7 (vector off stop)))))
      (check-equal? unread (move (landed (vector off -1 7 (vector off (- stop 1)) -1))))
      (check-equal? unread (move (landed (vector off -1 7 (vector off stop) 2))))
      (check-equal? unread (move (landed (vector off -1 7 (vector off stop) -1 -1))))
      (check-equal? unread (move (landed (vector off -1 7 -1)))))
    (views:set-buffer! v b)
    (buffers:kill! nodes)))

(test "a scroller that says it cannot tell fails the move, though its facts say nothing new; a page with no scroller for the view moves by the buffer's lines"
  (start! 12)
  (press! "C-n")
  (check-equal? '((editing:next-line "its page cannot tell this view's layout"))
    (failure (lambda () (answer! (with-facts "unsupported" '())))))
  (check-equal? (list (line-start 12)) (points))
  (press! "C-f C-f C-n")
  (answer! (bare "unsupported"))
  (check-equal? (list (list (+ (line-start 13) 2)) #f 2) (list (points) (views:cursor-goal-x (cursor)) (views:cursor-goal (cursor)))))

(test "a move of more rows than may be drawn for one fails before the page is asked"
  (start! 12)
  (check-equal? '((editing:next-line "cannot lay out 5002 rows for one move"))
    (failure (lambda () (press! "C-u 5 0 0 0 C-n"))))
  (check-equal? (list (list (line-start 12)) #f) (list (points) (question))))

;; A view the page's screen does not hold: no layout shows it.
(define apart (views:make (buffers:make (buffers:free-name "apart") (views-test/text:lines 30))))

(commands:define-command (down-apart) "Moves the cursor of a view no page shows a line down."
  (views:with-view apart (editing:next-line 1)))

(keys:bind! keys:global "C-c d" down-apart)

(test "a move in a view the page's screen leaves out asks nothing the page could answer and goes by the buffer's lines"
  (start! 12)
  (views:set-point! apart (+ (views-test/text:line-start apart 3) 2))
  (press! "C-c d")
  (check-equal? (list #f (+ (views-test/text:line-start apart 4) 2)) (list (question) (views:point apart))))

(test "a way through a row that holds a view cannot be drawn a second time: it is drawn as nothing, with no rows named, and the page's answer that it cannot tell fails the move"
  (let ([inner (views:make (buffers:make (buffers:free-name "inner") (views-test/text:lines 5)))] [at (line-start 252)])
    (buffers:insert! b at (views:view (list (cons 'view (views:id inner)) (cons 'buffer (buffers:name (views:buffer inner))))))
    (start! 12 250)
    (press! "C-u 4 C-n")
    (check-equal? '((#f #f)) (segment-rows))
    (check-equal? '("") (map test-user:element-text (segments)))
    (check-equal? '((editing:next-line "its page cannot tell this view's layout"))
      (failure (lambda () (answer! (with-facts "unsupported" '())))))
    (check-equal? (list (line-start 12) (line-start 250)) (points))
    (buffers:replace! b at (+ at 1) "")))

(test "a count that is no fixnum other than 0, goals that are neither kept nor fresh, a name that is no symbol and a value that is no view or landing are refused"
  (check-raises (test-runner:raised-with 'views:row-motion "not a count of rows, a fixnum other than 0") (views:row-motion 'move v 0 'fresh-goals))
  (check-raises (test-runner:raised-with 'views:row-motion "not a count of rows, a fixnum other than 0") (views:row-motion 'move v 1.5 'fresh-goals))
  (check-raises (test-runner:raised-with 'views:row-motion "not kept-goals or fresh-goals") (views:row-motion 'move v 1 #t))
  (check-raises (test-runner:raised-with 'views:row-motion "not a name") (views:row-motion "move" v 1 'fresh-goals))
  (check-raises (test-runner:raised-with 'views:row-motion "not a view") (views:row-motion 'move 'v 1 'fresh-goals))
  (check-raises (test-runner:raised-with 'views:landing-position "not a landing") (views:landing-position '#(1 1 0.0)))
  (check-raises (test-runner:raised-with 'views:landing-side "not a landing") (views:landing-side 1))
  (check-raises (test-runner:raised-with 'views:landing-goal-x "not a landing") (views:landing-goal-x #f))
  (check-equal? #f (views:row-motion 'move v 1 'fresh-goals)))
