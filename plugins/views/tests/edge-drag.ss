#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (commands) (keys) (web) (timers) (hooks) (haml)
        (test-user) (views-test page) (web-test http))

(options:set! views:wrap-lines #f)

;; Every tick is due at a time the test moves the clock to, so none
;; depends on how fast the test runs.
(timers:hold-clock!)

(define seen '())

(define (take!)
  (let ([s (reverse seen)]) (set! seen '()) s))

(define behaviour 'follow)

(commands:define-command (moved [event (keys:command-event)])
  "Records the line of the event's place and, unless told otherwise, moves point there."
  (let* ([start (keys:event-start event)] [view (views:posn-view start)] [p (views:posn-point start)])
    (set! seen (cons (document:line (buffers:document (views:buffer view)) p) seen))
    (case behaviour
      [(follow) (views:set-point! view p)]
      [(raise) (error 'moved "no")]
      [else (void)])))

(commands:define-command (pressed [event (keys:command-event)])
  "Moves point to the event's place."
  (let ([start (keys:event-start event)])
    (views:set-point! (views:posn-view start) (views:posn-point start))))

(commands:define-command (released) "Does nothing." (void))

(keys:bind! keys:global "<mouse-movement>" moved)
(keys:bind! keys:global "<down-mouse-1>" pressed)
(for-each (lambda (key) (keys:bind! keys:global key released)) '("<mouse-1>" "<drag-mouse-1>"))

(define (lines n) (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota n))))

(define (open-page) (views-test/page:client (views-test/page:open 400)))

(define (make-view n) (views:make (buffers:make (buffers:free-name "rows") (lines n))))

(define (view-mark view)
  (format "v~a.~a.~a" (views:id view) (views:shown-count view) (buffers:version (views:buffer view))))

(define (line-start view line) (document:line-start (buffers:document (views:buffer view)) line))

(define (line-of view) (document:line (buffers:document (views:buffer view)) (views:point view)))

(define (post! c . fields)
  (web:post-input! c (append fields '(("type" . "pointer") ("mods" . #()))))
  (test-user:settle))

;; A page names a point by the marks under it, innermost first, out to
;; the view's, and where the caret would go in the innermost.
(define (spot view line)
  (let ([mark (format "t~a" (line-start view line))])
    (list (cons "at" (vector mark (view-mark view))) (cons "caret" (vector mark 0)))))

(define (press! c view line)
  (apply post! c '("action" . "down") '("button" . 1) '("clicks" . 1) (spot view line)))

(define (release! c view line)
  (apply post! c '("action" . "up") '("button" . 1) '("clicks" . 1) '("drag" . #t) (spot view line)))

;; Past an edge of the pressed view the pointer is over no mark of it,
;; and the page says which side of each of the press's marks it is on.
(define (move-out! c way)
  (post! c '("action" . "move") (cons "out" (vector (vector 0 way) (vector 0 way)))))

(define (move-in! c view line)
  (apply post! c '("action" . "move") (spot view line)))

(define (advance! seconds)
  (timers:advance! seconds)
  (test-user:settle))

(define (reports thunk)
  (map (lambda (c) (if (message-condition? c) (condition-message c) c)) (test-runner:reports-during thunk)))

(define (last-line view) (let ([doc (buffers:document (views:buffer view))]) (document:line doc (document:length doc))))

(define (first-line view) (document:line (buffers:document (views:buffer view)) 0))

;; A drag's ticks are the only timers these tests start, so one that was
;; not running before a press is that press's.
(define (started before) (length (filter (lambda (t) (not (memq t before))) (timers:live))))

(test "a drag held past the bottom edge moves a row each tick, and stops when the pointer comes back"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)])
      (press! c v 10)
      (take!)
      (move-out! c 1)
      (check-equal? 1 (started before))
      (advance! 0.35)
      (check-equal? '(11 12 13) (take!))
      (move-in! c v 20)
      (check-equal? '(20) (take!))
      (check-equal? 0 (started before))
      (advance! 1)
      (check-equal? '() (take!))
      (release! c v 20))))

(test "a drag held past the top edge moves a row up each tick"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)])
      (press! c v 10)
      (move-out! c -1)
      (advance! 0.35)
      (check-equal? '(9 8 7) (take!))
      (release! c v 7)
      (check-equal? 0 (started before)))))

(test "a release ends the ticks, and a drag turned to the other edge ticks that way alone"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)])
      (press! c v 10)
      (move-out! c 1)
      (advance! 0.25)
      (move-out! c -1)
      (check-equal? 1 (started before))
      (advance! 0.25)
      (check-equal? '(11 12 11 10) (take!))
      (release! c v 10)
      (check-equal? 0 (started before))
      (advance! 1)
      (check-equal? '() (take!)))))

(test "a page removed in the middle of a drag gets no more ticks"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 4000)])
      (press! c v 1)
      (move-out! c 1)
      (advance! 0.35)
      (check-equal? '(2 3 4) (take!))
      (web:close-client! c)
      (test-user:settle)
      (check-equal? 0 (started before))
      (advance! 301)
      (check-equal? '(() 4) (list (take!) (line-of v))))))

(test "of two pages dragging, one that goes leaves the other's ticks going"
  (let ([before (timers:live)])
    (let ([c (open-page)] [other (open-page)] [v (make-view 50)] [w (make-view 50)])
      (press! c v 10)
      (press! other w 30)
      (move-out! c 1)
      (move-out! other 1)
      (web:close-client! c)
      (advance! 0.25)
      (check-equal? '((31 32) 10 32) (list (take!) (line-of v) (line-of w)))
      (release! other w 32)
      (check-equal? 0 (started before)))))

(test "a view dropped in the middle of a drag gets no more ticks, and a later move past its edge starts none"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)])
      (press! c v 10)
      (move-out! c 1)
      (advance! 0.15)
      (take!)
      (views:drop! v)
      (test-user:settle)
      (check-equal? 0 (started before))
      (move-out! c -1)
      (check-equal? 0 (started before))
      (check-equal? '() (reports (lambda () (advance! 1))))
      (check-equal? '(() 0) (list (take!) (started before))))))

(test "a view shown another buffer in the middle of a drag gets no more ticks, and a later move past its edge starts none"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)] [other (buffers:make (buffers:free-name "other") (lines 50))])
      (press! c v 10)
      (move-out! c 1)
      (advance! 0.15)
      (take!)
      (views:set-buffer! v other)
      (test-user:settle)
      (check-equal? 0 (started before))
      (move-out! c 1)
      (check-equal? 0 (started before))
      (check-equal? '() (reports (lambda () (advance! 1))))
      (check-equal? '(() 0 1) (list (take!) (started before) (line-of v))))))

(test "a buffer killed in the middle of a drag ends the ticks with nothing reported"
  (let ([before (timers:live)])
    (let* ([c (open-page)] [v (make-view 50)] [b (views:buffer v)])
      (press! c v 10)
      (move-out! c 1)
      (advance! 0.15)
      (take!)
      (check-equal? '() (reports (lambda () (buffers:kill! b) (advance! 1))))
      (check-equal? '(() 0) (list (take!) (started before))))))

(test "the ticks end at the buffer's last row and at its first"
  (let ([before (timers:live)])
    (let* ([c (open-page)] [v (make-view 20)] [last (last-line v)] [first (first-line v)])
      (press! c v (- last 3))
      (move-out! c 1)
      (advance! 10)
      (check-equal? (list (list (- last 2) (- last 1) last) 0) (list (take!) (started before)))
      (release! c v last)
      (press! c v (+ first 2))
      (move-out! c -1)
      (advance! 10)
      (check-equal? (list (list (+ first 1) first) 0) (list (take!) (started before)))
      (release! c v first))))

(define stopped '("A drag past the edge stopped after 3000 rows; move the pointer to go on"))

(test "a drag ticks at most 3000 times for one word from its page, then says so and stops until the page's next"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 3200)])
      (press! c v 1)
      (move-out! c 1)
      (let ([said (reports (lambda () (advance! 310)))])
        (check-equal? '(3000 3001 0) (list (length (take!)) (line-of v) (started before)))
        (check-equal? stopped said))
      (move-out! c -1)
      (advance! 0.15)
      (check-equal? '(3000) (take!))
      (release! c v 3000)
      (check-equal? 0 (started before)))))

(test "each move past the same edge is a word from the page, and the drag may tick 3000 times more from it"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 5200)])
      (press! c v 1)
      (move-out! c 1)
      (check-equal? '() (reports (lambda () (advance! 200))))
      (check-equal? '(2000 2001) (list (length (take!)) (line-of v)))
      (post! c '("action" . "move") (cons "out" (vector (vector 1 1) (vector 0 1))))
      (check-equal? 1 (started before))
      (let ([said (reports (lambda () (advance! 310)))])
        (check-equal? '(3000 5001 0) (list (length (take!)) (line-of v) (started before)))
        (check-equal? stopped said))
      (release! c v 5001))))

(test "a press that comes while a drag ticks, its release lost, ends those ticks"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)])
      (press! c v 10)
      (move-out! c 1)
      (advance! 0.25)
      (check-equal? '(11 12) (take!))
      (press! c v 30)
      (check-equal? 0 (started before))
      (advance! 1)
      (check-equal? '(() 30) (list (take!) (line-of v)))
      (release! c v 30))))

(test "a release or a press that is not a pointer event ends the ticks all the same"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)])
      (define (refused fields)
        (let* ([reported '()] [keep (lambda (next condition) (set! reported (cons condition reported)))])
          (advice-add! report keep)
          (apply post! c fields)
          (advice-remove! report keep)
          (map condition-who reported)))
      (press! c v 10)
      (move-out! c 1)
      (check-equal? '((views:pointer-item) 0)
        (list (refused '(("action" . "up") ("button" . 1) ("clicks" . 1) ("caret" . "here"))) (started before)))
      (release! c v 10)
      (press! c v 10)
      (move-out! c 1)
      (check-equal? '((keys:item-key) 0) (list (refused (cons '("action" . "down") (spot v 20))) (started before)))
      (advance! 1)
      (check-equal? '() (take!))
      (release! c v 10))))

(test "a tick whose command raises is reported once and is the drag's last"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)])
      (press! c v 10)
      (move-out! c 1)
      (set! behaviour 'raise)
      (let ([said (reports (lambda () (advance! 1)))])
        (set! behaviour 'follow)
        (check-equal? '(1 (11) 0) (list (length said) (take!) (started before))))
      (release! c v 10))))

(test "a tick whose key press itself fails is reported once and is the drag's last"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)] [presses 0])
      (define (fail next client key)
        (set! presses (+ presses 1))
        (error 'press "no"))
      (press! c v 10)
      (move-out! c 1)
      (advice-add! keys:press! fail)
      (let ([said (reports (lambda () (advance! 1)))])
        (advice-remove! keys:press! fail)
        (check-equal? '(("no") 1 0) (list said presses (started before))))
      (release! c v 10))))

(test "a tick whose key leaves point where it was is the drag's last"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)])
      (press! c v 10)
      (move-out! c 1)
      (set! behaviour 'stay)
      (let ([said (reports (lambda () (advance! 1)))])
        (set! behaviour 'follow)
        (check-equal? '(() (11) 0) (list said (take!) (started before))))
      (release! c v 10))))

(test "a move whose edges are not a pair of -1, 0 or 1 for each mark of the press is not a pointer event and starts no tick; with no press held the edges are ignored"
  (let ([before (timers:live)])
    (let ([c (open-page)] [v (make-view 50)])
      (define (refused? out)
        (let* ([reported '()] [keep (lambda (next condition) (set! reported (cons condition reported)))])
          (advice-add! report keep)
          (post! c '("action" . "move") (cons "out" out))
          (advice-remove! report keep)
          (equal? '(views:pointer-item) (map condition-who reported))))
      (check-equal? '() (reports (lambda () (move-out! c 1))))
      (check-equal? 0 (started before))
      (check (refused? "below"))
      (press! c v 10)
      (take!)
      (check-equal? '(#t #t #t #t #t)
        (map refused? (list "below" (vector (vector 0 1) (vector 0 2)) (vector (vector 0 1) (vector 0 1 0))
                            (vector (vector 0 1) 1) (vector (vector 0 1)))))
      (check-equal? 0 (started before))
      (advance! 1)
      (check-equal? '() (take!))
      (release! c v 10))))

(web-test/http:use-url! (lambda () (web:url)))

;; Tuna learns that a stream has closed when it next writes to it, and it
;; writes a title it has not sent at once.
(define (written-until done?)
  (let ([n 0])
    (test-runner:wait-until
      (lambda ()
        (set! n (+ n 1))
        (for-each (lambda (client) (web:send-screen! client (haml (:p "busy")) (format "Closed? ~a" n))) (web:clients))
        (done?)))))

(test "a page whose stream is lost with no goodbye is not removed, and gets no more ticks"
  (test-runner:wait-until (lambda () (web:url)))
  (let* ([known (web:clients)] [came (lambda () (remp (lambda (c) (memq c known)) (web:clients)))]
         [p (web-test/http:page)] [v (make-view 50)] [removed '()]
         [note (lambda (c) (set! removed (cons c removed)))]
         [send! (lambda fields (web-test/http:send! p (append fields '(("type" . "pointer") ("mods" . #())))))])
    (web-test/http:connect! p)
    (test-runner:wait-until (lambda () (pair? (came))))
    (test-user:settle)
    (let ([c (car (came))] [before (timers:live)])
      (hooks:add! web:client-removed note)
      (apply send! '("action" . "down") '("button" . 1) '("clicks" . 1) (spot v 10))
      (test-runner:wait-until (lambda () (= 10 (line-of v))))
      (send! '("action" . "move") (cons "out" (vector (vector 0 1) (vector 0 1))))
      (test-runner:wait-until (lambda () (= 1 (started before))))
      (advance! 0.25)
      (check-equal? '(11 12) (take!))
      (web-test/http:close! p)
      (written-until (lambda () (not (memq c (web:clients)))))
      (test-user:settle)
      (advance! 1)
      ;; The one timer left is the removal an hour away.
      (check-equal? '(() 12 () 1) (list (take!) (line-of v) removed (started before)))
      (web-test/http:goodbye! p)
      (test-runner:wait-until (lambda () (equal? (list c) removed)))
      (hooks:remove! web:client-removed note))))
