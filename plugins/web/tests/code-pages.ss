#!tuna
(import (tuna) (test) (test-runner) (web) (haml) (hooks) (tables))

(define seen '())
(define (note! x) (set! seen (cons x seen)))
(define (taken!)
  (let ([l (reverse seen)])
    (set! seen '())
    l))

(define (marked-quit? event)
  (let ([quit (assoc "quit" event)])
    (and quit (eq? (cdr quit) #t))))

;; Each client's quit test accepts the events a test marks as quits.
(define (open-noting name)
  (set! seen '())
  (let ([c (web:open-client
             (lambda (client screen title) (note! (list name 'screen title)))
             (lambda (client call value) (note! (list name 'call call value))))])
    (web:set-quit-test! c marked-quit?)
    c))

;; A file of web's tests imports no plugin above web, since layout's own
;; draws would reach every code page a test opens.
(define asked #f)

(define (ask! question) (set! asked question))

(define (answer . fields) (cons* (cons "type" "answer") (cons "q" asked) fields))

;; A raise that left a task would be reported, so the task returns it.
(define (paused-waiter client)
  (let ([t (spawn-task
             (lambda (restore)
               (guard (e [(error? e) (list 'failed (condition-message e))])
                 (web:await client 'waiter ask!))))])
    (test-runner:wait-for-batch)
    t))

(define (task-values t)
  (let-values ([(how detail) (join-task t)])
    (check-equal? 'returned how)
    detail))

(define (reported-messages thunk) (map condition-message (test-runner:reports-during (lambda () (thunk) (test-runner:wait-for-batch)))))

(test "a code page's client is listed by web:clients, after the clients before it, and client-added and client-connected run as it opens"
  (let* ([added '()] [connected '()]
         [note-added (lambda (c) (set! added (cons c added)))]
         [note-connected (lambda (c) (set! connected (cons c connected)))])
    (hooks:add! web:client-added note-added)
    (hooks:add! web:client-connected note-connected)
    (let* ([a (open-noting 'a)] [b (open-noting 'b)])
      (hooks:remove! web:client-added note-added)
      (hooks:remove! web:client-connected note-connected)
      (check (web:client? a))
      (check-equal? (list a b) (web:clients))
      (check-equal? (list b a) added)
      (check-equal? (list b a) connected)
      (web:close-client! a)
      (web:close-client! b))))

(test "a screen is received as given, with its title, as the opener, unless its bytes and title equal the last ones"
  (let* ([o '(code-pages opener)]
         [c (call-as-owner o
              (lambda ()
                (web:open-client
                  (lambda (client screen title) (note! (list (current-owner) screen title)))
                  (lambda (client call value) (void)))))]
         [one (haml (:p "one"))]
         [two (string->utf8 "<p>two</p>")])
    (web:send-screen! c one "One")
    (web:send-screen! c (haml (:p "one")) "One")
    (web:send-screen! c (haml (:p "one")) "Also one")
    (web:send-screen! c two "Two")
    (web:send-screen! c (string->utf8 "<p>two</p>") "Two")
    (let ([received (taken!)])
      (check-equal? (list (list o "One") (list o "Also one") (list o "Two"))
                    (map (lambda (e) (list (car e) (caddr e))) received))
      (check (eq? one (cadr (car received))))
      (check (eq? two (cadr (caddr received)))))
    (web:close-client! c)))

(test "web:wait-for-applied returns at once for a code page, which applies a screen as it receives it"
  (let ([c (open-noting 'a)])
    (web:send-screen! c (haml (:p "one")) "One")
    (web:wait-for-applied c)
    (check-equal? 1 (length (taken!)))
    (web:close-client! c)))

(test "calls are received in the order made, on the main thread, a call from another thread in a task of its own"
  (let* ([main (get-thread-id)]
         [c (web:open-client
              (lambda (client screen title) (void))
              (lambda (client call value) (note! (list call value (= main (get-thread-id))))))])
    (web:call-page! c "first" 1)
    (web:call-page! c "second" '#("two"))
    (join-task (fork-task (lambda (restore) (web:call-page! c "third" 3))))
    (test-runner:wait-for-batch)
    (check-equal? '(("first" 1 #t) ("second" #("two") #t) ("third" 3 #t)) (taken!))
    (web:close-client! c)))

(test "a raise in receive-screen is reported, the client is closed and client-removed runs, and a command that waits for it fails"
  (let* ([removed '()] [entry (lambda (c) (set! removed (cons c removed)))]
         [c (web:open-client (lambda (client screen title) (error 'page "cannot draw"))
                             (lambda (client call value) (void)))]
         [waiter (paused-waiter c)])
    (hooks:add! web:client-removed entry)
    (check-equal? '("cannot draw") (reported-messages (lambda () (web:send-screen! c (haml (:p "one")) "One"))))
    (hooks:remove! web:client-removed entry)
    (check-equal? '((failed "its page has gone")) (task-values waiter))
    (check (not (memq c (web:clients))))
    (check-equal? (list c) removed)))

(test "a raise in receive-call is reported and closes the client"
  (let ([c (web:open-client (lambda (client screen title) (void))
                            (lambda (client call value) (error 'page "no such call")))])
    (check-equal? '("no such call") (reported-messages (lambda () (web:call-page! c "missing" 1))))
    (check (not (memq c (web:clients))))))

(test "calls and answers cross as JSON, as they do to a browser page"
  (let* ([received '()]
         [c (web:open-client
              (lambda (client screen title) (void))
              (lambda (client call value) (set! received (cons value received))))]
         [waiter (paused-waiter c)])
    (web:call-page! c "show" '#(1 "two" #t null))
    (check-equal? '(#(1 "two" #t null)) received)
    (web:post-report! c (answer (cons "got" '(("n" . 1) ("list" . #(1 2))))))
    (check-equal? '(("n" . 1) ("list" . #(1 2))) (cdr (assoc "got" (car (task-values waiter)))))
    (web:close-client! c)))

(test "web:close-client! removes the client and runs client-removed; closing it again does nothing"
  (let* ([removed '()] [entry (lambda (c) (set! removed (cons c removed)))] [c (open-noting 'a)])
    (hooks:add! web:client-removed entry)
    (web:close-client! c)
    (web:close-client! c)
    (hooks:remove! web:client-removed entry)
    (check-equal? (list c) removed)
    (check (not (memq c (web:clients))))
    (web:call-page! c "after" 1)
    (web:send-screen! c (haml (:p "after")) "After")
    (check-equal? '() (taken!))))

(test "web:post-input! runs items through web:input-handlers in order, with the client current"
  (let ([c (open-noting 'a)])
    (tables:set! web:input-handlers "number"
      (lambda (client item) (note! (list (eq? client (web:current-client)) (cdr (assoc "n" item))))))
    (for-each (lambda (n) (web:post-input! c (list (cons "type" "number") (cons "n" n)))) '(1 2 3))
    (test-runner:wait-for-batch)
    (check-equal? '((#t 1) (#t 2) (#t 3)) (taken!))
    (tables:remove! web:input-handlers "number")
    (web:close-client! c)))

(test "an event the client's quit test accepts cancels the client's item paused for anything but its input, with the reason quit"
  (let ([c (open-noting 'a)])
    (tables:set! web:input-handlers "wait"
      (lambda (client item)
        (guard (e [(cancelled? e) (note! (list 'cancelled (cancelled-reason e)))])
          (suspend (lambda (resume) (void))))))
    (tables:set! web:input-handlers "other" (lambda (client item) (note! 'other)))
    (web:post-input! c '(("type" . "wait")))
    (test-runner:wait-for-batch)
    (web:post-input! c '(("type" . "other") ("quit" . #t)))
    (test-runner:wait-for-batch)
    (check-equal? '((cancelled quit) other) (taken!))
    (tables:remove! web:input-handlers "wait")
    (tables:remove! web:input-handlers "other")
    (web:close-client! c)))

(test "a quit item cancels no item paused in web:suspend-for-input, which takes the quit as input in its turn"
  (let ([c (open-noting 'a)] [reader #f])
    (tables:set! web:input-handlers "read"
      (lambda (client item)
        (guard (e [(cancelled? e) (note! (list 'cancelled (cancelled-reason e)))])
          (note! (web:suspend-for-input (lambda (resume) (set! reader resume)))))))
    (tables:set! web:input-handlers "key"
      (lambda (client item) (reader (lambda () (cdr (assoc "name" item))))))
    (web:post-input! c '(("type" . "read")))
    (test-runner:wait-for-batch)
    (web:post-input! c '(("type" . "key") ("name" . "C-g") ("quit" . #t)))
    (test-runner:wait-for-batch)
    (check-equal? '("C-g") (taken!))
    (check-raises (lambda (e) (and (who-condition? e) (eq? 'web:suspend-for-input (condition-who e))))
      (web:suspend-for-input 'receiver))
    (tables:remove! web:input-handlers "read")
    (tables:remove! web:input-handlers "key")
    (web:close-client! c)))

(define reader #f)
(define reader-task #f)

(define (open-reading)
  (let ([c (open-noting 'a)])
    (tables:set! web:input-handlers "read"
      (lambda (client item)
        (set! reader-task (current-task))
        (guard (e [(cancelled? e) (note! 'cancelled)])
          (note! (web:suspend-for-input (lambda (resume) (set! reader resume)))))))
    (tables:set! web:input-handlers "key" (lambda (client item) (reader (lambda () (cdr (assoc "name" item))))))
    (tables:set! web:input-handlers "note" (lambda (client item) (note! (cdr (assoc "n" item)))))
    (web:post-input! c '(("type" . "read")))
    (test-runner:wait-for-batch)
    c))

(define (close-reading c)
  (for-each (lambda (type) (tables:remove! web:input-handlers type)) '("read" "key" "note"))
  (web:close-client! c))

(define (wait-for-notes n) (test-runner:wait-until (lambda () (>= (length seen) n))))

(test "items that come after the item that resumes a reader, quits among them, wait until the reader has what it was handed, then run in order"
  (let ([c (open-reading)])
    (for-each (lambda (item) (web:post-input! c item))
              '((("type" . "key") ("name" . "a")) (("type" . "note") ("n" . 1)) (("type" . "note") ("n" . 2) ("quit" . #t))
                (("type" . "note") ("n" . 3))))
    (wait-for-notes 4)
    (check-equal? '("a" 1 2 3) (taken!))
    (close-reading c)))

(test "a resume called once its reader has left holds nothing"
  (let ([c (open-reading)])
    (cancel-task reader-task)
    (wait-for-notes 1)
    (reader (lambda () "late"))
    (web:post-input! c '(("type" . "note") ("n" . 1)))
    (wait-for-notes 2)
    (check-equal? '(cancelled 1) (taken!))
    (close-reading c)))

(test "a reader stopped after its resume was called releases the items the resume held"
  (let ([c (open-reading)])
    (stop-task reader-task)
    (reader (lambda () "a"))
    (test-runner:wait-until (lambda () (eq? 'done (task-state reader-task))))
    (web:post-input! c '(("type" . "note") ("n" . 1)))
    (wait-for-notes 1)
    (check-equal? '(1) (taken!))
    (check-equal? 'stopped (call-with-values (lambda () (join-task reader-task)) (lambda (how detail) how)))
    (close-reading c)))

;; The spinning item holds the main thread, so the quit comes from a
;; thread of its own, as a page's would; a second quit, should the first
;; not end the item within 5 s, lets the test end and fail.
(define (spin-and-quit! c post-spin!)
  (let ([spun #f] [reported '()])
    (define (ended?) (and spun (eq? 'done (task-state spun))))
    (define (keep next e) (set! reported (cons e reported)))
    (define (pause-thread ms) (sleep (make-time 'time-duration (* ms 1000000) 0)))
    (tables:set! web:input-handlers "spin" (lambda (client item) (set! spun (current-task)) (let loop () (loop))))
    (tables:set! web:input-handlers "other" (lambda (client item) (note! 'other)))
    (advice-add! report keep)
    (fork-task
      (lambda (restore)
        (test-runner:wait-until (lambda () spun))
        (web:post-input! c '(("type" . "other") ("quit" . #t)))
        (let wait ([ms 0])
          (cond
            [(ended?) (void)]
            [(< ms 5000) (pause-thread 10) (wait (+ ms 10))]
            [else (web:post-input! c '(("type" . "other") ("quit" . #t)))]))))
    (post-spin!)
    (test-runner:wait-until ended?)
    (test-runner:wait-for-batch)
    (advice-remove! report keep)
    (tables:remove! web:input-handlers "spin")
    (tables:remove! web:input-handlers "other")
    (let-values ([(how detail) (join-task spun)])
      (list how detail (map cancelled? reported)))))

(test "a quit item cancels the code page's item that is running, not only one that pauses, at the first quit"
  (let ([c (open-noting 'a)])
    (check-equal? '(cancelled quit ())
      (spin-and-quit! c (lambda () (web:post-input! c '(("type" . "spin"))))))
    (check-equal? '(other) (taken!))
    (web:close-client! c)))

(test "items that wait behind a command waiting for its page run after the answer in order, each in its turn: one that raises is reported and the rest run"
  (let ([c (open-noting 'a)])
    (tables:set! web:input-handlers "ask" (lambda (client item) (note! (cdr (assoc "size" (web:await client 'ask ask!))))))
    (tables:set! web:input-handlers "fail" (lambda (client item) (note! 'fail) (car '())))
    (tables:set! web:input-handlers "note" (lambda (client item) (note! (cdr (assoc "n" item)))))
    (web:post-input! c '(("type" . "ask")))
    (test-runner:wait-for-batch)
    (for-each (lambda (item) (web:post-input! c item)) '((("type" . "note") ("n" . 1)) (("type" . "fail")) (("type" . "note") ("n" . 2))))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (check-equal? '("~s is not a pair")
      (reported-messages
        (lambda ()
          (web:post-report! c (answer (cons "size" 24)))
          (test-runner:wait-for-batch))))
    (check-equal? '(24 1 fail 2) (taken!))
    (web:post-input! c '(("type" . "note") ("n" . 3)))
    (test-runner:wait-for-batch)
    (check-equal? '(3) (taken!))
    (for-each (lambda (type) (tables:remove! web:input-handlers type)) '("ask" "fail" "note"))
    (web:close-client! c)))

(test "a quit item cancels a running item that waited behind a command waiting for its page, at the first quit"
  (let ([c (open-noting 'a)])
    (tables:set! web:input-handlers "ask" (lambda (client item) (web:await client 'ask ask!)))
    (web:post-input! c '(("type" . "ask")))
    (test-runner:wait-for-batch)
    (check-equal? '(cancelled quit ())
      (spin-and-quit! c
        (lambda ()
          (web:post-input! c '(("type" . "spin")))
          (test-runner:wait-for-batch)
          (web:post-report! c (answer)))))
    (check-equal? '(other) (taken!))
    (tables:remove! web:input-handlers "ask")
    (web:close-client! c)))

(test "web:post-input! takes only an item for an open client web:open-client opened"
  (let ([c (open-noting 'a)] [raised-by (lambda (who) (lambda (e) (and (who-condition? e) (eq? who (condition-who e)))))])
    (check-raises (raised-by 'web:post-input!) (web:post-input! c '(("type" . "x") 1)))
    (check-raises (raised-by 'web:post-input!) (web:post-input! c '((type . "x"))))
    (check-raises (raised-by 'web:post-input!) (web:post-input! c (list (cons "type" "x") (cons "v" car))))
    (check-raises (raised-by 'web:post-input!) (web:post-input! 'client '(("type" . "x"))))
    (web:close-client! c)
    (check-raises (raised-by 'web:post-input!) (web:post-input! c '(("type" . "x"))))
    (check-raises (raised-by 'web:open-client) (web:open-client void 'call))
    (check-raises (raised-by 'web:close-client!) (web:close-client! 'client))
    (check-raises (raised-by 'web:wait-for-applied) (web:wait-for-applied 'client))))

(test "items that arrive while a task waits in web:suspend-holding-input run once it continues, in order"
  (let ([c (open-noting 'a)] [waiter #f])
    (tables:set! web:input-handlers "wait"
      (lambda (client item) (note! (web:suspend-holding-input (lambda (resume) (set! waiter resume))))))
    (tables:set! web:input-handlers "note" (lambda (client item) (note! (cdr (assoc "n" item)))))
    (web:post-input! c '(("type" . "wait")))
    (test-runner:wait-for-batch)
    (web:post-input! c '(("type" . "note") ("n" . 1)))
    (web:post-input! c '(("type" . "note") ("n" . 2)))
    (test-runner:wait-for-batch)
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (waiter (lambda () 'continued))
    (wait-for-notes 3)
    (check-equal? '(continued 1 2) (taken!))
    (for-each (lambda (type) (tables:remove! web:input-handlers type)) '("wait" "note"))
    (web:close-client! c)))

(test "a quit cancels a task waiting in web:suspend-holding-input and the items after it run"
  (let ([c (open-noting 'a)])
    (tables:set! web:input-handlers "wait"
      (lambda (client item)
        (guard (e [(cancelled? e) (note! 'cancelled)])
          (web:suspend-holding-input (lambda (resume) (void))))))
    (tables:set! web:input-handlers "note" (lambda (client item) (note! (cdr (assoc "n" item)))))
    (web:post-input! c '(("type" . "wait")))
    (test-runner:wait-for-batch)
    (web:post-input! c '(("type" . "note") ("n" . 1) ("quit" . #t)))
    (wait-for-notes 2)
    (check-equal? '(cancelled 1) (taken!))
    (for-each (lambda (type) (tables:remove! web:input-handlers type)) '("wait" "note"))
    (web:close-client! c)))

(test "with no client, web:suspend-holding-input is a plain pause; it checks its argument"
  (let ([resume #f])
    (spawn-task (lambda (restore) (note! (web:suspend-holding-input (lambda (r) (set! resume r))))))
    (set! seen '())
    (test-runner:wait-until (lambda () resume))
    (resume (lambda () 'plain))
    (wait-for-notes 1)
    (check-equal? '(plain) (taken!))
    (check-raises (lambda (e) (and (who-condition? e) (eq? 'web:suspend-holding-input (condition-who e))))
      (web:suspend-holding-input 'receiver))))

(test "a quit during web:suspend-holding-input cancels the task and discards what was typed before it, saying how many: its own and one after run"
  (let ([c (open-noting 'a)])
    (tables:set! web:input-handlers "wait"
      (lambda (client item)
        (guard (e [(cancelled? e) (note! 'cancelled)])
          (web:suspend-holding-input (lambda (resume) (void))))))
    (tables:set! web:input-handlers "note" (lambda (client item) (note! (cdr (assoc "n" item)))))
    (web:post-input! c '(("type" . "wait")))
    (test-runner:wait-for-batch)
    (check-equal? '("a quit ended it, so 1 input typed after it was not run")
      (map condition-message
        (test-runner:reports-during
          (lambda ()
            (web:post-input! c '(("type" . "note") ("n" . 1)))
            (web:post-input! c '(("type" . "note") ("n" . 2) ("quit" . #t)))
            (web:post-input! c '(("type" . "note") ("n" . 3)))
            (wait-for-notes 3)))))
    (check-equal? '(cancelled 2 3) (taken!))
    (for-each (lambda (type) (tables:remove! web:input-handlers type)) '("wait" "note"))
    (web:close-client! c)))

(test "a report is not held by web:suspend-holding-input: it runs while the task waits, and the input posted before it waits for the task"
  (let ([c (open-noting 'a)] [waiter #f])
    (tables:set! web:input-handlers "wait"
      (lambda (client item) (note! (web:suspend-holding-input (lambda (resume) (set! waiter resume))))))
    (tables:set! web:input-handlers "note" (lambda (client item) (note! (cdr (assoc "n" item)))))
    (tables:set! web:input-handlers "told" (lambda (client item) (note! 'told)))
    (web:post-input! c '(("type" . "wait")))
    (test-runner:wait-for-batch)
    (web:post-input! c '(("type" . "note") ("n" . 1)))
    (web:post-report! c '(("type" . "told")))
    (wait-for-notes 1)
    (check-equal? '(told) (taken!))
    (waiter (lambda () 'continued))
    (wait-for-notes 2)
    (check-equal? '(continued 1) (taken!))
    (for-each (lambda (type) (tables:remove! web:input-handlers type)) '("wait" "note" "told"))
    (web:close-client! c)))

(test "a quit that arrives while a report's handler runs cancels the task waiting in web:suspend-holding-input, not the report, and the task never continues"
  (let ([c (open-noting 'a)] [waiter #f])
    (tables:set! web:input-handlers "wait"
      (lambda (client item)
        (guard (e [(cancelled? e) (note! 'cancelled)])
          (note! (web:suspend-holding-input (lambda (resume) (set! waiter resume)))))))
    (tables:set! web:input-handlers "note" (lambda (client item) (note! (cdr (assoc "n" item)))))
    (tables:set! web:input-handlers "told"
      (lambda (client item) (web:post-input! client '(("type" . "note") ("n" . 1) ("quit" . #t)))))
    (web:post-input! c '(("type" . "wait")))
    (test-runner:wait-for-batch)
    (web:post-report! c '(("type" . "told")))
    (wait-for-notes 2)
    (waiter (lambda () 'continued))
    (test-runner:wait-for-batch)
    (test-runner:wait-for-batch)
    (check-equal? '(cancelled 1) (taken!))
    (for-each (lambda (type) (tables:remove! web:input-handlers type)) '("wait" "note" "told"))
    (web:close-client! c)))
