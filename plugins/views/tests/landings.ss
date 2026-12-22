(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (layout) (editing) (web) (timers) (keys) (commands)
        (test-user) (views-test page) (views-test text))

(options:set! views:scroll-margin 0)

(define desktop (views-test/page:open 400))
(define c (views-test/page:client desktop))
(define v (layout:selected-view))
(define b (buffers:make (buffers:free-name "long") (views-test/text:lines 6000)))
(views:set-buffer! v b)
(views-test/page:set-answer! desktop (lambda (name value) 'null))
(test-user:settle)

(define (line-start n) (views-test/text:line-start v n))

(define (field value key) (let ([e (assoc key value)]) (and e (cdr e))))

(define (element) (views-test/page:shown-element desktop v))

(define (question) (views-test/page:prop (element) "question"))

(define (cursors) (map (lambda (cur) (list (views:cursor-point cur) (views:cursor-side cur) (views:cursor-goal-x cur))) (views:cursors v)))

;; The page rests with line 10 at its top edge, which brings point into
;; what it shows, so the cursors are set after. A question a check left
;; unanswered is quit first.
(define (start! . lines)
  (when (question) (test-user:press-together! c "C-g") (test-user:settle))
  (for-each (lambda (cur) (views:remove-cursor! v cur)) (cdr (views:cursors v)))
  (views:set-point! v (line-start 12))
  (test-user:settle)
  (views-test/page:report! desktop v 10 0 #t)
  (views:set-point! v (line-start (car lines)))
  (for-each (lambda (line) (views:add-cursor! v (line-start line))) (cdr lines))
  (test-user:settle))

;; What a page that shows C-n at once says of where it landed each
;; cursor, with FIELDS in place of its own.
(define (landing moves . fields)
  (append fields
          (remp (lambda (own) (assoc (car own) fields))
                (list (cons "view" (views:view-mark v)) (cons "rows" (field (views-test/page:prop (element) "edits") "version"))
                      (cons "count" 1) (cons "moves" moves)))))

(define (press! landing)
  (web:post-input! c (append '(("type" . "key") ("key" . "n") ("code" . "KeyN") ("modifiers" . #("control")))
                             (if landing (list (cons "landing" landing)) '())))
  (test-user:settle))

(define (move from to) (vector from to))

(define (from-12-to position side goal) (vector (move (vector (line-start 12) 1 'null) (vector position side goal))))

(define there (+ (line-start 13) 2))

(timers:hold-clock!)

(test "a key that says where the page landed it moves the cursor there and asks nothing, and the next goes on from its place, side and goal"
  (start! 12)
  (press! (landing (from-12-to there -1 31.5)))
  (check-equal? (list #f (list (list there -1 31.5))) (list (question) (cursors)))
  (press! (landing (vector (move (vector there -1 31.5) (vector (line-start 14) 1 31.5)))))
  (check-equal? (list #f (list (list (line-start 14) 1 31.5))) (list (question) (cursors))))

(test "a key that lands every cursor moves them all, and one that lands some of them asks the page of all"
  (let ([one (move (vector (line-start 12) 1 'null) (vector (line-start 13) 1 0))]
        [other (move (vector (line-start 20) 1 'null) (vector (line-start 21) 1 0))])
    (start! 12 20)
    (press! (landing (vector one other)))
    (check-equal? (list #f (list (line-start 13) (line-start 21))) (list (question) (map car (cursors))))
    (start! 12 20)
    (press! (landing (vector one)))
    (check-equal? "move" (field (question) "kind"))))

(define (asked? landing)
  (start! 12)
  (press! landing)
  (and (question) (equal? (list (line-start 12)) (map car (cursors)))))

(test "a landing measured on another screen, from another place, side or goal, for another count or in rows changed since asks the page and moves nothing"
  (check (asked? #f))
  (check (not (asked? (landing (from-12-to there 1 0)))))
  (for-each
    (lambda (fields) (check-equal? (list fields #t) (list fields (asked? (apply landing (from-12-to there 1 0) fields)))))
    (list '(("count" . 2)) '(("count" . -1)) '(("rows" . 0)) '(("view" . "v999.0.0")) '(("view" . 7)) '(("moves" . 7)) '(("moves" . #()))
          (list (cons "view" (string-append (views:view-mark v) "9")))
          (list (cons "moves" (vector (move (vector (line-start 13) 1 'null) (vector there 1 0)))))
          (list (cons "moves" (vector (move (vector (line-start 12) -1 'null) (vector there 1 0)))))
          (list (cons "moves" (vector (move (vector (line-start 12) 1 5) (vector there 1 0)))))
          (list (cons "moves" (vector (move (vector (line-start 12) 1 'null) (vector 99999999 1 0)))))
          (list (cons "moves" (vector (move (vector (line-start 12) 1 'null) (vector there 0 0)))))
          (list (cons "moves" (vector (move (vector (line-start 12) 1 'null) "there")))))))

(define (landing-with . fields) (apply landing (from-12-to there 1 0) fields))

(define (outcomes-after thunk) (test-runner:reports-during (lambda () (thunk) (test-user:settle))))

;; The mark of the view on another screen of it: MORE showings and
;; versions on.
(define (mark-on showings versions)
  (format "v~a.~a.~a" (views:id v) (+ (string->number (cadr (mark-parts))) showings) (+ (string->number (caddr (mark-parts))) versions)))

(define (mark-parts)
  (let loop ([cs (cdr (string->list (views:view-mark v)))] [word '()] [acc '()])
    (cond
      [(null? cs) (reverse (cons (list->string (reverse word)) acc))]
      [(char=? (car cs) #\.) (loop (cdr cs) '() (cons (list->string (reverse word)) acc))]
      [else (loop (cdr cs) (cons (car cs) word) acc)])))

(test "a landing of an older version or another showing, or one that is no landing, is a miss: the page is asked with no report, and the key and one typed behind it both run once it answers"
  (buffers:insert! b (line-start 5000) "an edit ")
  (test-user:settle)
  (for-each
    (lambda (told)
      (start! 12)
      (let ([length (document:length (buffers:document b))])
        (check-equal? '() (outcomes-after (lambda () (press! told) (test-user:press-together! c "x"))))
        (check-equal? (list told "move" (list (line-start 12))) (list told (field (question) "kind") (map car (cursors))))
        (check-equal? '()
          (outcomes-after
            (lambda ()
              (web:post-report! c
                (append (views-test/page:report-item desktop v 10 0 #f)
                        (list (cons "q" (field (question) "q")) (cons "state" "ok")
                              (cons "result" (list (cons "at" (views:view-mark v)) (cons "to" (vector (vector (line-start 13) 1 0)))))))))))
        (check-equal? (list told #f (list (+ (line-start 13) 1)) (+ length 1))
          (list told (question) (map car (cursors)) (document:length (buffers:document b))))
        (buffers:replace! b (line-start 13) (+ (line-start 13) 1) "")
        (test-user:settle)))
    (list (landing-with (cons "view" (mark-on 0 -1))) (landing-with (cons "view" (mark-on 1 0))) (landing-with (cons "view" (mark-on -1 0)))
          (landing-with '("moves" . 7)) 7 "landed" '#() '#(1 2) '(("view" . null)))))

(test "a landing from a kept goal does not answer a move that starts a run, nor one from no goal a move that goes on with one"
  (start! 12)
  (press! (landing (vector (move (vector (line-start 12) 1 31.5) (vector there 1 31.5)))))
  (check-equal? "move" (field (question) "kind"))
  (start! 12)
  (press! (landing (from-12-to there 1 31.5)))
  (press! (landing (vector (move (vector there 1 'null) (vector (line-start 14) 1 0)))))
  (check-equal? (list "move" (list there)) (list (field (question) "kind") (map car (cursors)))))

(test "a landing still answers once the page has told another width"
  (start! 12)
  (let ([told (landing-with)])
    (views-test/page:report! desktop v 10 0 #f '("cells" . #(33 20)))
    (test-user:settle)
    (check-equal? 33 (call-with-values (lambda () (views:body-size v c)) (lambda (columns rows) columns)))
    (press! told)
    (check-equal? (list #f (list there)) (list (question) (map car (cursors))))))

(define (with-advice! advice thunk)
  (start! 12)
  (advice-add! editing:next-line advice)
  (thunk)
  (advice-remove! editing:next-line advice))

(test "a landing answers one move of its key: a second from the same place asks the page"
  (with-advice! (lambda (next n) (views:row-motion 'first-of-two v 1 'fresh-goals) (next n))
    (lambda ()
      (press! (landing (from-12-to there 1 0)))
      (check-equal? (list "move" (list (line-start 12))) (list (field (question) "kind") (map car (cursors)))))))

(test "a command that read a key before its move takes no landing, its own key's nor the read one's"
  (with-advice! (lambda (next n) (keys:read-key) (next n))
    (lambda ()
      (press! (landing (from-12-to there 1 0)))
      (press! (landing (from-12-to there 1 0)))
      (check-equal? (list "move" (list (line-start 12))) (list (field (question) "kind") (map car (cursors)))))))

;; Where the screen lays the view: the kind of place, by its number.
(define (place) (let ([p (views-test/page:prop (element) "place")]) (list (field p "n") (field p "at"))))

(define (run-of-landings! count)
  (let loop ([line 12] [k 0])
    (when (< k count)
      (web:post-input! c (append '(("type" . "key") ("key" . "n") ("code" . "KeyN") ("modifiers" . #("control")))
                                 (list (cons "landing" (landing (vector (move (vector (line-start line) 1 (if (= k 0) 'null 0)) (vector (line-start (+ line 1)) 1 0))))))))
      (loop (+ line 1) (+ k 1))))
  (test-user:settle))

(test "a run of landings that ends far from what the page last told leaves the view to the page, which followed them; a far jump is laid at the centre, as is a run whose page shows no previews"
  (start! 12)
  (let ([before (place)])
    (run-of-landings! 100)
    (check-equal? (list #f (list (line-start 112)) before) (list (question) (map car (cursors)) (place))))
  (views:set-point! v (line-start 3000))
  (test-user:settle)
  (check-equal? "center" (cadr (place)))
  (start! 12)
  (run-of-landings! 100)
  (views-test/page:report! desktop v 10 0 #f)
  (views:set-point! v (line-start 113))
  (test-user:settle)
  (check-equal? "center" (cadr (place)))
  (start! 12)
  (run-of-landings! 100)
  (test-user:press-together! c "M->")
  (test-user:settle)
  (check-equal? "center" (cadr (place)))
  (options:set! views:show-previews? #f)
  (start! 12)
  (run-of-landings! 100)
  (check-equal? (list (line-start 112) "center") (list (caar (cursors)) (cadr (place))))
  (options:set! views:show-previews? #t))
