(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (layout) (editing) (web) (tables) (timers) (test-user)
        (views-test page) (views-test text))

(options:set! views:wrap-lines #f views:page-scroll-keeps-row #f)

(define desktop (views-test/page:open 400))
(define c (views-test/page:client desktop))

(define v (layout:selected-view))
(define b (buffers:make (buffers:free-name "long") (views-test/text:lines 300)))
(views:set-buffer! v b)

(define (line-start n) (views-test/text:line-start v n))

(define (line-of p) (views-test/text:line-of v p))

(define (text) (document:text (buffers:document b)))

(define (line-text n) (buffers:text-between (buffers:document b) (line-start n) (- (line-start (+ n 1)) 1)))

(define (field value key) (let ([e (assoc key value)]) (and e (cdr e))))

(define (place) (views-test/page:prop (views-test/page:shown-element desktop v) "place"))

(define silent (lambda (name value) 'null))

;; The facts a page tells once it has carried out the step its screen
;; shows, with line TOP at its top edge; with ANSWER? they name the
;; step's question, as the facts told once what is drawn covers the view.
(define (tell-step! top answer? . overrides)
  (let ([step (place)])
    (web:post-report! c
      (append (apply views-test/page:report-item desktop v top 0 #f (cons "placed" (field step "n")) overrides)
              (list (cons "moved" '#(0 1)))
              (if answer? (list (cons "q" (field step "q"))) '())))
    (test-user:settle)))

(define (start! top)
  (views-test/page:set-answer! desktop silent)
  (views:set-point! v (line-start top))
  (test-user:settle)
  (views-test/page:report! desktop v top 0 #t))

(define (failure thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(test "a key typed after C-v waits for the page's answer and then runs where the answer put point"
  (start! 10)
  (views-test/page:set-answer! desktop (views-test/page:report-answer desktop v 40))
  (test-user:press-together! c "C-v x")
  (test-user:settle)
  (check-equal? (+ (line-start 40) 1) (views:point v))
  (check-equal? "xline 40" (line-text 40)))

(test "facts that say the step was carried out, and ask for rows, are no answer: the key stays held, the rows asked for are drawn, and the step is drawn again under the same numbers until the facts that name its question come"
  (start! 10)
  (test-user:press-together! c "C-v y")
  (test-user:settle)
  (let ([step (place)])
    (check (field step "by"))
    (tell-step! 100 #f)
    (check-equal? step (place))
    (check (member 100 (map car (views-test/page:line-marks (views-test/page:shown-element desktop v)))))
    (check-equal? (line-start 10) (views:point v))
    (tell-step! 100 #t)
    (check-equal? #f (field (place) "by"))
    (check-equal? (+ (line-start 100) 1) (views:point v))
    (check-equal? "yline 100" (line-text 100))))

(test "an edit made elsewhere in the buffer while the page answers does not fail the wait: the answer's rows are followed through it"
  (start! 10)
  (test-user:press-together! c "C-v z")
  (test-user:settle)
  (let ([step (place)])
    (web:post-report! c
      (append (views-test/page:report-item desktop v 150 0 #f (cons "placed" (field step "n")))
              (list (cons "moved" '#(0 1)) (cons "q" (field step "q")))))
    (buffers:replace! b 1 1 "new\n")
    (test-user:settle)
    (check-equal? "zline 150" (line-text 151))
    (buffers:replace! b 1 5 "")
    (test-user:settle)))

(define (failing-step! change! . overrides)
  (start! 10)
  (let ([before (text)])
    (test-user:press-together! c "C-v w")
    (test-user:settle)
    (let ([step (place)])
      (change!)
      (let ([failed (failure
                      (lambda ()
                        (web:post-report! c
                          (append (apply views-test/page:report-item desktop v 200 0 #f (cons "placed" (field step "n")) overrides)
                                  (list (cons "moved" '#(0 1)) (cons "q" (field step "q")))))
                        (test-user:settle)))])
        (list failed (equal? before (text)))))))

(test "an answer made for another width or wrapping of the view is refused, also when the answer's own facts are the first to tell the width: the command fails by name, and the key typed after it is not run"
  (check-equal? '(((views:scroll-up "its view's width or wrapping changed before its page answered, so 1 input typed after it was not run")) #t)
    (failing-step! (lambda () (views-test/page:report! desktop v 10 0 #f (cons "cells" '#(60 20)))) (cons "cells" '#(60 20))))
  (views-test/page:report! desktop v 10 0 #f (cons "cells" '#(80 20)))
  (check-equal? '(((views:scroll-up "its view's width or wrapping changed before its page answered, so 1 input typed after it was not run")) #t)
    (failing-step! void (cons "cells" '#(70 20))))
  (views-test/page:report! desktop v 10 0 #f (cons "cells" '#(80 20)))
  (check-equal? '(((views:scroll-up "its view's width or wrapping changed before its page answered, so 1 input typed after it was not run")) #t)
    (failing-step! (lambda () (buffers:with-buffer b (options:set-local! views:wrap-lines #t)))))
  (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
  (test-user:settle))

(test "an answer that comes when the view shows another buffer is refused"
  (let ([other (buffers:make (buffers:free-name "other") "other\n")])
    (check-equal? '(views:scroll-up "its view shows another buffer than when its page was asked, so 1 input typed after it was not run")
      (car (car (failing-step! (lambda () (views:set-buffer! v other))))))
    (check-equal? "other\n" (document:text (buffers:document other)))
    (views:set-buffer! v b)
    (test-user:settle)))

(test "a paging step the page never answers fails at the limit by its command's name, point stays, the key typed after it is not run, and the step is drawn no more"
  (start! 10)
  (let ([before (text)])
    (timers:hold-clock!)
    (test-user:press-together! c "C-v q")
    (test-user:settle)
    (check (field (place) "by"))
    (check-equal? (list (list 'views:scroll-up (format "its page did not answer in ~a s, so 1 input typed after it was not run" (web:answer-seconds))))
      (failure (lambda () (timers:advance! (+ (web:answer-seconds) 0.1)))))
    (timers:release-clock!)
    (test-user:settle)
    (check-equal? (list (line-start 10) #t #f) (list (views:point v) (equal? before (text)) (field (place) "by")))))

(test "views:page! run by no command fails under its own name"
  (start! 10)
  (timers:hold-clock!)
  (let ([pager (spawn-task
                 (lambda (restore)
                   (guard (e [(error? e) (list (condition-who e) (condition-message e))])
                     (views:page! v (views:direction forward)))))])
    (test-user:settle)
    (timers:advance! (+ (web:answer-seconds) 0.1))
    (check-equal? (list 'views:page! (format "its page did not answer in ~a s" (web:answer-seconds)))
                  (let-values ([(how values) (join-task pager)]) (car values)))
    (timers:release-clock!)
    (test-user:settle)))

(test "facts older than those a page already told are left, so a report that arrives after a later one does not put the view back"
  (start! 10)
  (let ([facts (tables:ref web:input-handlers "view")]
        [edge (lambda () (line-of (views:edges-start (views:edges v c))))]
        [item (lambda (top r) (append (views-test/page:report-item desktop v top 0 #t) (list (cons "r" r))))])
    (parameterize ([web:current-client c])
      (facts c (item 60 1000))
      (check-equal? 60 (edge))
      (facts c (item 20 999))
      (check-equal? 60 (edge))
      (facts c (item 20 1001))
      (check-equal? 20 (edge)))))

(test "an answer to a step that is older than facts the page has told since is refused, and says so"
  (check-equal? '(((views:scroll-up "its page's answer is older than what the page has told since, so 1 input typed after it was not run")) #t)
    (failing-step! void)))

(define (probe-answer line view-mark)
  (lambda (name value)
    (if (equal? name "probe")
        `(("type" . "probe") ("at" . ,(vector (format "t~a" (line-start line)) view-mark)) ("count" . 0))
        'null)))

(test "a key typed after M-r runs at the row the page names, and an answer that names another view is refused"
  (start! 10)
  (views-test/page:set-answer! desktop (probe-answer 15 (views:view-mark v)))
  (test-user:press-together! c "M-r k")
  (test-user:settle)
  (check-equal? "kline 15" (line-text 15))
  (let ([other (views:make b)])
    (views-test/page:set-answer! desktop (probe-answer 17 (views:view-mark other)))
    (check-equal? '((views:move-to-window-line-top-bottom "its page answered for another view, so 1 input typed after it was not run"))
      (failure (lambda () (test-user:press-together! c "M-r j") (test-user:settle))))
    (check-equal? "line 17" (line-text 17))
    (views:drop! other)))

(test "a range watched while an edit is made elsewhere is told where the edit left it"
  (start! 10)
  (let* ([range (cons (line-start 12) (line-start 13))]
         [watcher (begin
                    (views-test/page:set-answer! desktop silent)
                    (spawn-task (lambda (restore) (views:watch v c (list range)))))])
    (test-user:settle)
    (buffers:replace! b 1 1 "more\n")
    (test-user:settle)
    (let ([watch (car (test-user:elements-with (test-user:screen c) "data-on:tuna-seen"))])
      (web:post-report! c `(("type" . "seen") ("q" . ,(string->number (test-user:element-attribute watch "n"))) ("seen" . #("m0")))))
    (check-equal? (list (cons (+ (car range) 5) (+ (cdr range) 5)))
                  (let-values ([(how values) (join-task watcher)]) (car values)))))
