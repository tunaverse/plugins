#!tuna
(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (views) (buffers) (document) (web) (timers)
        (layout-test drags))

(define reply (lambda (question) 'null))

(define page (test-user:open-client (layout-test/drags:answering (lambda (question) (reply question)))))

(define (change index old new) (list (cons "index" index) (cons "old" old) (cons "new" new)))

(define (fields c) (list (layout:drag-change-index c) (layout:drag-change-old c) (layout:drag-change-new c)))

(define (drawn?)
  (test-user:settle)
  (layout-test/drags:drawn? page))

(define (fresh name) (views:make (or (buffers:find name) (buffers:make name (string-append name "\n")))))

(define (atom view . attributes)
  (views:view (cons* (cons 'view (views:id view)) (cons 'buffer (buffers:name (views:buffer view))) attributes)))

(define (set-parts! part)
  (let ([n (document:length (buffers:document layout:buffer))])
    (buffers:replace! layout:buffer 1 (- n 1) (document:from-datum (layout:region '((other-view . #t)) part))))
  (test-user:settle))

(define a (fresh "a"))
(define b (fresh "b"))
(define c (fresh "c"))

(define (split!)
  (set-parts! (layout-split:container '((direction . column)) (atom c)
                (layout-split:container '((direction . row)) (atom a) (atom b))))
  (layout:select! a)
  (document:enclosing (buffers:document layout:buffer) (document:node-start (layout:view-node a))))

(define (split-now) (document:enclosing (buffers:document layout:buffer) (document:node-start (layout:view-node a))))

(define (ask! part answer indexes store!)
  (set! reply (lambda (question) answer))
  (layout:ask-drag 'drag! page part '(("edge" . 1)) indexes store!))

(test "ask-drag draws its question on the part for its client alone, gives store! the part as it is now and the parts the page changed, their lengths exact, and draws the question no more"
  (let ([stored #f] [asked #f] [part (split!)])
    (set! reply (lambda (question)
                  (set! asked (list question (layout-test/drags:drawn? (test-user:client))))
                  (vector (change 0 300 340.5) (change 1 300 259.5))))
    (layout:ask-drag 'drag! page part '(("edge" . 1)) '(0 1)
      (lambda (now changes) (set! stored (list (document:node-start now) (map fields changes)))))
    (check-equal? '(((("edge" . 1)) #f)) (list asked))
    (check-equal? (list (document:node-start (split-now)) '((0 300 681/2) (1 300 519/2))) stored)
    (check (not (drawn?)))))

(test "an edit beside the part during the drag moves it, and store! is given it where it is now"
  (let ([stored #f] [part (split!)])
    (set! reply (lambda (question)
                  (layout:set-part-attribute! (layout:view-node c) 'weight 3)
                  (vector (change 0 300 340))))
    (layout:ask-drag 'drag! page part '() '(0) (lambda (now changes) (set! stored (document:node-start now))))
    (check-equal? (document:node-start (split-now)) stored)))

;; The split's start is the edit's own position: where the split was,
;; and where what is put before it is.
(define (insert-before! part datum)
  (buffers:insert! layout:buffer (document:node-start part) datum))

;; A split's element names no position, so the split a question is drawn
;; on is told by the views drawn in it.
(define (views-under-drag client)
  (test-user:settle)
  (map (lambda (e) (string->number (test-user:element-attribute e "data-at")))
       (apply append (map (lambda (e) (test-user:elements e "layout-view"))
                          (test-user:elements-with (test-user:screen client) "drag")))))

(define (starts . views) (map (lambda (v) (document:node-start (layout:view-node v))) views))

;; A client that answers nothing by itself, and the answer a test posts
;; for it.
(define (answer! client . fields)
  (web:post-report! client
    (cons* (cons "type" "drag") (cons "q" (cdr (assoc "q" (car (layout-test/drags:questions client))))) fields)))

(define (dragging client part store!)
  (let ([t (spawn-task
             (lambda (restore)
               (guard (e [(error? e) (list (condition-who e) (condition-message e))])
                 (layout:ask-drag 'drag! client part '() '(0) store!)
                 'stored)))])
    (test-user:settle)
    t))

(define (ended t) (let-values ([(how detail) (join-task t)]) (car detail)))

(test "a view put right before the part during the drag moves the part: its question stays drawn on it, and store! is given it where it is now"
  (let* ([stored #f] [part (split!)] [silent (test-user:open-client (lambda (client) #f))]
         [t (dragging silent part (lambda (now changes) (set! stored (document:node-start now))))])
    (insert-before! part (atom (fresh "put-before")))
    (check-equal? (starts a b) (views-under-drag silent))
    (check-equal? 'paused (task-state t))
    (answer! silent (cons "changes" (vector (change 0 300 340))))
    (check-equal? 'stored (ended t))
    (check-equal? (document:node-start (split-now)) stored)
    (web:close-client! silent)))

(test "a split put right before the part during the drag is drawn no question: the part asked about is, and an answer is stored into it"
  (let* ([stored #f] [part (split!)] [silent (test-user:open-client (lambda (client) #f))]
         [d (fresh "put-before")] [e (fresh "put-beside")]
         [t (dragging silent part (lambda (now changes) (set! stored (document:node-start now))))])
    (insert-before! part (layout-split:container '((direction . row)) (atom d) (atom e)))
    (check-equal? (starts a b) (views-under-drag silent))
    (answer! silent (cons "changes" (vector (change 0 300 340))))
    (check-equal? 'stored (ended t))
    (check-equal? (document:node-start (split-now)) stored)
    (web:close-client! silent)))

(test "a part replaced during the drag keeps the question, drawn on what replaced it, and an answer for it is refused by name and stores nothing"
  (let* ([called #f] [part (split!)] [silent (test-user:open-client (lambda (client) #f))]
         [t (dragging silent part (lambda (now changes) (set! called #t)))])
    (layout:set-part-attribute! part 'weight 3)
    (check-equal? (starts a b) (views-under-drag silent))
    (check-equal? 'paused (task-state t))
    (answer! silent (cons "changes" (vector (change 0 300 340))))
    (check-equal? '(drag! "the layout changed during the drag") (ended t))
    (check (not called))
    (check (not (layout-test/drags:drawn? silent)))
    (web:close-client! silent)))

(test "an answer that says nothing of changes is no drag answer"
  (let* ([called #f] [part (split!)] [silent (test-user:open-client (lambda (client) #f))]
         [t (dragging silent part (lambda (now changes) (set! called #t)))])
    (answer! silent)
    (check-equal? '(drag! "not a drag answer") (ended t))
    (check (not called))
    (web:close-client! silent)))

(test "a part edited during the drag is refused: store! is not called, and the question is drawn no more"
  (let ([called #f] [part (split!)])
    (set! reply (lambda (question)
                  (layout:set-part-attribute! (layout:view-node b) 'weight 3)
                  (vector (change 0 300 340))))
    (check-raises (lambda (e) (and (error? e) (eq? 'drag! (condition-who e))
                                   (equal? "the layout changed during the drag" (condition-message e))))
                  (layout:ask-drag 'drag! page part '() '(0) (lambda (now changes) (set! called #t))))
    (check (not called))
    (check (not (drawn?)))))

(test "a page that answers no drag or no parts stores nothing"
  (let ([called #f] [part (split!)])
    (ask! part 'null '(0) (lambda (now changes) (set! called #t)))
    (ask! part (vector) '(0) (lambda (now changes) (set! called #t)))
    (check (not called))
    (check (not (drawn?)))))

(test "a client opened with no procedure of its own answers a drag it is drawn with no drag"
  (let ([called #f] [part (split!)])
    (layout:ask-drag 'drag! (test-user:client) part '() '(0) (lambda (now changes) (set! called #t)))
    (check (not called))))

(test "a malformed answer raises not a drag answer under the caller's name, and the question is drawn no more"
  (let ([part (split!)])
    (for-each
      (lambda (answer)
        (check-raises (lambda (e) (and (error? e) (eq? 'drag! (condition-who e)) (equal? "not a drag answer" (condition-message e))))
                      (ask! part answer '(0 1) (lambda (now changes) (void))))
        (check (not (drawn?))))
      (list "parts" (vector "part") (vector (change 0 -1 100)) (vector (change 0 100 0)) (vector (change 5 100 200))
            (vector (change 0 100 200) (change 0 100 150))))))

(test "a raise from store! goes on, and the question is drawn no more"
  (let ([part (split!)])
    (check-raises (lambda (e) (equal? "refused" (condition-message e)))
                  (ask! part (vector (change 0 100 200)) '(0) (lambda (now changes) (error 'store! "refused"))))
    (check (not (drawn?)))))

;; A stop passes every handler, so only a winder ends the question.
(test "a drag whose store! pauses stays drawn for its page until its task ends, as when it is stopped"
  (let* ([part (split!)] [paused #f]
         [t (begin
              (set! reply (lambda (question) (vector (change 0 300 340))))
              (spawn-task
                (lambda (restore)
                  (layout:ask-drag 'drag! page part '() '(0)
                    (lambda (now changes)
                      (set! paused #t)
                      (suspend (lambda (resume) (void))))))))])
    (test-runner:wait-until (lambda () (and paused (eq? 'paused (task-state t)))))
    (check (drawn?))
    (stop-task t)
    (test-runner:wait-until (lambda () (eq? 'done (task-state t))))
    (check (not (drawn?)))))

(test "a question whose part leaves its client's screen is ended at once: nothing is stored and nothing reported"
  (let* ([called #f] [part (split!)] [silent (test-user:open-client (lambda (client) #f))]
         [t (spawn-task (lambda (restore) (layout:ask-drag 'drag! silent part '() '(0) (lambda (now changes) (set! called #t)))))])
    (test-user:settle)
    (check (layout-test/drags:drawn? silent))
    (check-equal? '()
      (test-runner:shown-reports-during
        (lambda () (set-parts! (layout-split:container '((direction . column)) (atom c) (atom a) (atom b))))))
    (let-values ([(how detail) (join-task t)])
      (check-equal? 'returned how))
    (check (not called))
    (web:close-client! silent)))

(test "a drag no page answers fails after 300 s under the caller's name, and the question is drawn no more"
  (let* ([part (split!)] [silent (test-user:open-client (lambda (client) #f))]
         [t (spawn-task
              (lambda (restore)
                (guard (e [(error? e) (list (condition-who e) (condition-message e))])
                  (layout:ask-drag 'drag! silent part '() '(0) (lambda (now changes) (void))))))])
    (timers:hold-clock!)
    (test-user:settle)
    (check (layout-test/drags:drawn? silent))
    (timers:advance! 299)
    (test-user:settle)
    (check-equal? 'paused (task-state t))
    (timers:advance! 2)
    (let-values ([(how detail) (join-task t)])
      (check-equal? '(returned ((drag! "its page did not answer in 300 s"))) (list how detail)))
    (timers:release-clock!)
    (test-user:settle)
    (check (not (layout-test/drags:drawn? silent)))
    (web:close-client! silent)))

(test "ask-drag checks its caller's name, client, part, question, indexes and store!"
  (let ([part (split!)])
    (check-raises assertion-violation? (layout:ask-drag "drag!" page part '() '(0) void))
    (check-raises assertion-violation? (layout:ask-drag 'drag! 'page part '() '(0) void))
    (check-raises assertion-violation? (layout:ask-drag 'drag! page 'part '() '(0) void))
    (check-raises assertion-violation? (layout:ask-drag 'drag! page part '(edge) '(0) void))
    (check-raises assertion-violation? (layout:ask-drag 'drag! page part '(("q" . 1)) '(0) void))
    (check-raises assertion-violation? (layout:ask-drag 'drag! page part (list (cons "edge" car)) '(0) void))
    (check-raises assertion-violation? (layout:ask-drag 'drag! page part '() '(a) void))
    (check-raises assertion-violation? (layout:ask-drag 'drag! page part '() '(0) 'store))
    (check-raises assertion-violation? (layout:take-drag-question! 'page part))
    (check-raises assertion-violation? (layout:take-drag-question! page 'part))))

(test "pressed-part raises for a procedure that is no container kind, whatever the press names"
  (for-each
    (lambda (container)
      (check-raises (lambda (e) (and (assertion-violation? e) (eq? 'layout:pressed-part (condition-who e))))
                    (layout:pressed-part (list "<mouse-1>" #t) container)))
    (list car views:view 'split)))
