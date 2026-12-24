#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (layout) (layout-split) (editing) (web) (timers)
        (test-user) (views-test page) (views-test text))

(options:set! views:wrap-lines #f views:page-scroll-keeps-row #f views:scroll-margin 0)

(define desktop (views-test/page:open 400))
(define c (views-test/page:client desktop))

(define v (layout:selected-view))
(define b (buffers:make (buffers:free-name "long") (views-test/text:lines 300)))
(views:set-buffer! v b)

(define (line-start n) (views-test/text:line-start v n))

(define (text) (document:text (buffers:document b)))

(define (field value key) (let ([e (assoc key value)]) (and e (cdr e))))

(define silent (lambda (name value) 'null))

(define (element view) (views-test/page:shown-element desktop view))

(define (question view) (views-test/page:prop (element view) "question"))

(define (place view) (views-test/page:prop (element view) "place"))

;; An answer with none of the view's facts, as a page with no scroller
;; for the view gives, or one whose kind needs none.
(define (bare view state . fields)
  (append `(("type" . "view") ("id" . ,(views:id view)) ("q" . ,(field (question view) "q")) ("state" . ,state)) fields))

;; An answer with the view's facts, line TOP at the top edge, OVERRIDES
;; in place of the facts they name, and the answer's own FIELDS. Reading
;; the facts draws the view alone for the page, so the screen with every
;; view is drawn again before the next read of it.
(define (with-facts view top state overrides . fields)
  (let* ([q (field (question view) "q")]
         [facts (apply views-test/page:report-item desktop view top 0 #f overrides)])
    (test-user:settle)
    (append facts `(("q" . ,q) ("state" . ,state)) fields)))

(define (answer! item)
  (web:post-report! c item)
  (test-user:settle))

(define (start! top)
  (views-test/page:set-answer! desktop silent)
  (views:set-point! v (line-start top))
  (test-user:settle)
  (views-test/page:report! desktop v top 0 #t))

(define (failure thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(define (row-result line)
  `("result" . (("at" . ,(vector (format "t~a" (line-start line)) (views:view-mark v))) ("caret" . #(,(format "t~a" (line-start line)) 0)))))

(timers:hold-clock!)

(test "a step the page says met the text's end raises as the end of the buffer, moves no point and is drawn no more"
  (start! 10)
  (test-user:press-together! c "C-v")
  (test-user:settle)
  (check-equal? "settled" (field (question v) "kind"))
  (check-equal? '((views:scroll-up "end of buffer"))
    (failure (lambda () (answer! (with-facts v 10 "end" (list (cons "placed" (field (place v) "n"))))))))
  (check-equal? (list (line-start 10) #f #f) (list (views:point v) (question v) (field (place v) "by"))))

(test "a step whose page answers four times that it has not drawn the view's rows fails by its command's name with the count of asks, the key typed after it is not run, and neither the step nor a question is drawn again"
  (start! 10)
  (let ([before (text)])
    (test-user:press-together! c "C-v x")
    (test-user:settle)
    (let* ([step (place v)] [first (field (question v) "q")]
           [short! (lambda () (answer! (with-facts v 100 "short" (list (cons "placed" (field step "n"))))))])
      (short!)
      (short!)
      (short!)
      (check-equal? (list step (+ first 3)) (list (place v) (field (question v) "q")))
      (check-equal? '((views:scroll-up "its page had not drawn what the view shows after 4 answers, so 1 input typed after it was not run"))
        (failure short!))
      (check-equal? (list (line-start 10) before #f #f) (list (views:point v) (text) (question v) (field (place v) "by"))))))

(test "a step or a row read that the page says it cannot answer fails at once by its command's name"
  (start! 10)
  (test-user:press-together! c "C-v")
  (test-user:settle)
  (check-equal? '((views:scroll-up "its page cannot tell this view's layout"))
    (failure (lambda () (answer! (bare v "unsupported")))))
  (test-user:press-together! c "M-r")
  (test-user:settle)
  (check-equal? "row" (field (question v) "kind"))
  (check-equal? '((views:move-to-window-line-top-bottom "its page cannot tell this view's layout"))
    (failure (lambda () (answer! (bare v "unsupported")))))
  (check-equal? (list (line-start 10) #f) (list (views:point v) (question v))))

(test "a page that runs no page code answers at once that it cannot, so a command that asks it fails with no time passed, and a watch says so for its view"
  (let ([plain (test-user:client)])
    (check-equal? '((views:scroll-up "its page cannot tell this view's layout"))
      (failure (lambda () (test-user:press! plain "C-v"))))
    (check-equal? '((views:move-to-window-line-top-bottom "its page cannot tell this view's layout"))
      (failure (lambda () (test-user:press! plain "M-r"))))
    (check-equal? '((unsupported)) (views:watch plain (list (list v (cons (line-start 12) (line-start 13))))))))

(test "a row read answers with the row's marks and the caret in it: at a place in the text point goes there, past the text's end point goes to the row the page names as the last, and a row the page has not drawn is asked for again"
  (start! 10)
  (test-user:press-together! c "M-r a")
  (test-user:settle)
  (answer! (bare v "ok" (row-result 20)))
  (check-equal? (+ (line-start 20) 1) (views:point v))
  (test-user:press-together! c "C-u 5 0 M-r")
  (test-user:settle)
  (check-equal? '("start" 50) (list (field (question v) "at") (field (question v) "off")))
  (answer! (bare v "end" (row-result 29)))
  (check-equal? (line-start 29) (views:point v))
  (test-user:press-together! c "M-r")
  (test-user:settle)
  (let ([first (field (question v) "q")])
    (answer! (with-facts v 10 "short" '()))
    (check-equal? (list "row" #t (line-start 29)) (list (field (question v) "kind") (> (field (question v) "q") first) (views:point v)))
    (answer! (bare v "ok" (row-result 15)))
    (check-equal? (list (line-start 15) #f) (list (views:point v) (question v))))
  (buffers:replace! b (line-start 20) (+ (line-start 20) 1) ""))

(define (refused keys item)
  (test-user:press-together! c keys)
  (test-user:settle)
  (let ([at (views:point v)])
    (let ([failed (failure (lambda () (answer! (item))))])
      (list (cadr (car failed)) (= at (views:point v)) (question v)))))

(test "an answer its question does not allow is refused, never read as nothing found: a state the kind has not, a row with no marks, a step with none of the view's facts, and an answer with no state"
  (start! 10)
  (let ([unreadable "its page's answer is not one its question allows"])
    (check-equal? (list unreadable #t #f) (refused "M-r" (lambda () (bare v "ok"))))
    (check-equal? (list unreadable #t #f) (refused "M-r" (lambda () (bare v "ok" '("result" . (("at" . #("zz"))))))))
    (check-equal? (list unreadable #t #f) (refused "M-r" (lambda () (bare v "done" (row-result 20)))))
    (check-equal? (list unreadable #t #f) (refused "C-v" (lambda () (bare v "ok"))))
    (check-equal? (list unreadable #t #f)
      (refused "C-v" (lambda () (remp (lambda (f) (equal? (car f) "state")) (with-facts v 40 "ok" (list (cons "placed" (field (place v) "n"))))))))))

(test "a step whose answer the command cannot use leaves the view where the page said the step left it, as that page's own place"
  (start! 10)
  (test-user:press-together! c "C-v")
  (test-user:settle)
  (check-equal? '((views:scroll-up "its view's width or wrapping changed before its page answered"))
    (failure (lambda () (answer! (with-facts v 120 "ok" (list (cons "placed" (field (place v) "n")) '("cells" . #(70 20))))))))
  (check-equal? (list 119 #t #f) (list (vector-ref (field (place v) "to") 0) (field (place v) "mine") (field (place v) "by")))
  (views-test/page:report! desktop v 120 0 #f '("cells" . #(80 20))))

(define (watching asks)
  (spawn-task
    (lambda (restore)
      (guard (e [(error? e) (list (condition-who e) (condition-message e))])
        (views:watch c asks)))))

(define (value-of task) (let-values ([(how values) (join-task task)]) (car values)))

(define (range line) (cons (line-start line) (+ (line-start line) 4)))

(test "a watch gives for each range, in order, the range where the page says it shows: one an edit took while the page answered is none, a view the page had not drawn is asked again and after four such answers is short, and an answer that lists a range twice, out of order or past the last is refused"
  (start! 10)
  (let ([w (watching (list (list v (range 12) (range 13) (range 14))))])
    (test-user:settle)
    (check-equal? (list "shown" '("0" "1" "2"))
      (list (field (question v) "kind")
            (map (lambda (e) (test-user:element-attribute e "data-tuna-range")) (test-user:elements-with (element v) "data-tuna-range"))))
    (buffers:replace! b (line-start 13) (line-start 14) "")
    (test-user:settle)
    (answer! (bare v "ok" '("result" . #(0 1 2))))
    (check-equal? (list (list 'ok (range 12) #f (range 13))) (value-of w))
    (check-equal? #f (question v)))
  (let ([w (watching (list (list v (range 12))))])
    (test-user:settle)
    (answer! (bare v "short"))
    (answer! (bare v "short"))
    (answer! (bare v "short"))
    (check-equal? 'paused (task-state w))
    (answer! (bare v "short"))
    (check-equal? '((short)) (value-of w)))
  (for-each
    (lambda (result)
      (let ([w (watching (list (list v (range 12) (range 13))))])
        (test-user:settle)
        (answer! (bare v "ok" (cons "result" result)))
        (check-equal? '(views:watch "its page's answer is not one its question allows") (value-of w))))
    (list '#(0 0) '#(1 0) '#(2) '#("0") 'null))
  (let ([w (watching (list (list v (range 12))))])
    (test-user:settle)
    (answer! (bare v "end" '("result" . #(0))))
    (check-equal? '(views:watch "its page's answer is not one its question allows") (value-of w))))

(define (split!)
  (let ([before (layout:views)])
    (test-user:press! c "C-x 2")
    (let ([new (find (lambda (view) (not (memq view before))) (layout:views))])
      (test-user:settle)
      new)))

(define second (split!))
(define third (split!))
(define hidden (views:make b))

(define (told! view . overrides)
  (apply views-test/page:report! desktop view 10 0 #f overrides))

(test "a round asks every view in one screen and waits once: it ends when the last view has answered, a view the page's screen leaves out shows none of its ranges with no question, and a view with no ranges is asked nothing"
  (for-each told! (list v second third))
  (let ([w (watching (list (list v (range 12)) (list second (range 12)) (list hidden (range 12)) (list third)))])
    (test-user:settle)
    (check-equal? '("shown" "shown" #f) (map (lambda (view) (let ([q (question view)]) (and q (field q "kind")))) (list v second third)))
    (let ([asked (question second)])
      (answer! (bare second "ok" '("result" . #(0))))
      (check-equal? (list 'paused asked) (list (task-state w) (question second))))
    (answer! (bare v "ok" '("result" . #())))
    (check-equal? (list (list 'ok #f) (list 'ok (range 12)) (list 'ok #f) '(ok)) (value-of w))
    (check-equal? '(#f #f #f) (map question (list v second third)))))

(test "a view that tells of itself again after it answered and before the round ends has moved, so it alone is asked again and the round does not fail"
  (let ([w (watching (list (list v (range 12)) (list second (range 12))))])
    (test-user:settle)
    (answer! (bare v "ok" '("result" . #(0))))
    (views-test/page:report! desktop v 40 0 #t)
    (answer! (bare second "ok" '("result" . #(0))))
    (check-equal? (list 'paused "shown" #f) (list (task-state w) (field (question v) "kind") (question second)))
    (answer! (bare v "ok" '("result" . #())))
    (check-equal? (list (list 'ok #f) (list 'ok (range 12))) (value-of w))))

(define (columns view) (let-values ([(columns lines) (views:body-size view c)]) columns))

(test "what a page tells with an answer is taken whatever becomes of the answer: in a round that fails on another view, when the answer comes late, and when it is refused"
  (for-each told! (list v second))
  (let ([w (watching (list (list v (range 12)) (list second (range 12))))])
    (test-user:settle)
    (let ([late (with-facts second 10 "ok" '(("cells" . #(50 20))) '("result" . #(0)))])
      (answer! (with-facts v 10 "ok" '(("cells" . #(60 20))) '("result" . #(0))))
      (check-equal? 80 (columns v))
      (timers:advance! (+ (web:answer-seconds) 0.1))
      (check-equal? (list 'views:watch (format "its page did not answer in ~a s" (web:answer-seconds))) (value-of w))
      (test-user:settle)
      (check-equal? '(60 80) (map columns (list v second)))
      (answer! late)
      (check-equal? 50 (columns second))))
  (let ([w (watching (list (list v (range 12))))])
    (test-user:settle)
    (answer! (with-facts v 10 "end" '(("cells" . #(70 20))) '("result" . #(0))))
    (check-equal? (list '(views:watch "its page's answer is not one its question allows") 70) (list (value-of w) (columns v))))
  (for-each (lambda (view) (told! view '("cells" . #(80 20)))) (list v second)))

(test "a question whose view another page closes while its command waits is ended as the screen without the view goes: the command fails at once, with no time passed"
  (layout:select! third)
  (test-user:settle)
  (told! third)
  (test-user:press-together! c "C-v")
  (test-user:settle)
  (check-equal? "settled" (field (question third) "kind"))
  (check-equal? '((views:scroll-up "its page cannot tell this view's layout"))
    (failure (lambda () (test-user:press! (test-user:client) "C-x 0") (test-user:settle))))
  (layout:select! v)
  (layout:reset-layout)
  (test-user:settle))

(define (rows-drawn view) (map car (views-test/page:line-marks (element view))))

(test "after a view shows another buffer, the page's first facts, which ask for nothing, leave it the rows it was drawn"
  (let ([other (buffers:make (buffers:free-name "other") (views-test/text:lines 300))])
    (views:set-buffer! v other)
    (views:set-point! v 0)
    (test-user:settle)
    (let ([first (rows-drawn v)])
      (web:post-report! c (remp (lambda (f) (equal? (car f) "ask")) (views-test/page:report-item desktop v 1 0 #f)))
      (test-user:settle)
      (check-equal? first (rows-drawn v))
      (check (> (length first) 60)))
    (views:set-buffer! v b)
    (test-user:settle)))
