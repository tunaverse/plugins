#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (views) (options) (tables) (buffers) (hooks) (layout) (ask) (echo-area)
        (mail) (mail store) (mail sync) (mail list) (mail-test maildir) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define now (time-second (current-time)))

(define (add! id subject seconds . more)
  (mail-test/maildir:add-message! "purelymail/Lists" (apply mail-test/screens:letter id id subject seconds more)))

(define (reply-to id) (list (cons "In-Reply-To" (format "<~a>" id)) (cons "References" (format "<~a>" id))))

(for-each (lambda (n) (add! (format "t~2,'0d" n) (format "Thread ~2,'0d" n) (- 1700000000 (* n 3600)))) (iota 40))
(mail-test/maildir:notmuch "new")

(define (show!) (mail/list:show! "lists" "folder:purelymail/Lists" #f))

(define b (show!))

(define (first-lines n) (list-head (mail-test/screens:lines-of b) n))

(define (reading!) (mail/list:refresh! b))

(test "g indexes the mail that has arrived and lists it, and point stays on its thread"
  (mail-test/screens:goto! "Thread 05")
  (add! "new1" "Arrived" (- now 60))
  (mail-test/screens:press-until! "g" (lambda () (member "new1 Arrived" (mail-test/screens:lines))))
  (check-equal? '("new1 Arrived" "t00 Thread 00") (first-lines 2))
  (check-equal? "t05 Thread 05" (mail-test/screens:line-at-point)))

(test "a thread below point that gets a reply goes to the top and leaves point where it was"
  (apply add! "r20" "Re: Thread 20" (- now 50) (reply-to "t20"))
  (mail/store:index!)
  (reading!)
  (check-equal? '("t20, r20 Thread 20" "new1 Arrived") (first-lines 2))
  (check-equal? "t05 Thread 05" (mail-test/screens:line-at-point)))

(test "the thread at point that gets a reply takes point with it"
  (apply add! "r05" "Re: Thread 05" (- now 40) (reply-to "t05"))
  (mail/store:index!)
  (reading!)
  (check-equal? "t05, r05 Thread 05" (car (first-lines 1)))
  (check-equal? "t05, r05 Thread 05" (mail-test/screens:line-at-point)))

(define (remove! id)
  (for-each delete-file
    (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" (string-append "id:" id)))))

(test "when the thread at point leaves the list point goes to the next, and from the last to the one before"
  (mail-test/screens:goto! "Thread 10")
  (test-user:press! "C-f C-f")
  (remove! "t10")
  (mail/store:index!)
  (reading!)
  (check-equal? "t11 Thread 11" (mail-test/screens:line-at-point))
  (mail-test/screens:goto! "Thread 39")
  (remove! "t39")
  (mail/store:index!)
  (reading!)
  (check-equal? "t38 Thread 38" (mail-test/screens:line-at-point)))

(test "a list no view shows is read again too, and keeps point for the view that shows it next"
  (mail-test/screens:goto! "Thread 12")
  (let ([view (mail-test/screens:view)])
    (layout:switch-to-buffer (buffers:make "notes" "x\n"))
    (apply add! "r30" "Re: Thread 30" (- now 30) (reply-to "t30"))
    (mail/store:index!)
    (test-runner:wait-until (lambda () (string=? "t30, r30 Thread 30" (car (first-lines 1)))))
    (layout:switch-to-buffer b)
    (check-equal? "t12 Thread 12" (mail-test/screens:line-at-point))))

(define (elsewhere-while! thunk)
  (layout:switch-to-buffer (buffers:find "notes"))
  (thunk)
  (layout:switch-to-buffer b))

(define (reply! id n seconds)
  (apply add! id (format "Re: Thread ~2,'0d" n) seconds (reply-to (format "t~2,'0d" n)))
  (mail/store:index!)
  (reading!))

(test "the thread at point that gets a reply while no view shows its list takes point with it, as do those it passes and those that pass it"
  (mail-test/screens:goto! "Thread 12")
  (elsewhere-while! (lambda () (reply! "r12" 12 (- now 29))))
  (check-equal? "t12, r12 Thread 12" (car (mail-test/screens:lines)))
  (check-equal? "t12, r12 Thread 12" (mail-test/screens:line-at-point))
  (mail-test/screens:goto! "Thread 13")
  (elsewhere-while!
    (lambda ()
      (reply! "r14" 14 (- now 28))
      (reply! "r13" 13 (- now 27))
      (reply! "r15" 15 (- now 26))))
  (check-equal? '("t15, r15 Thread 15" "t13, r13 Thread 13" "t14, r14 Thread 14" "t12, r12 Thread 12") (list-head (mail-test/screens:lines) 4))
  (check-equal? "t13, r13 Thread 13" (mail-test/screens:line-at-point)))

(test "q from another list goes back to the thread that got a reply meanwhile"
  (mail-test/screens:goto! "Thread 20")
  (mail-test/screens:press-until-shown! "j f" "*mail: starred*")
  (reply! "r20b" 20 (- now 25))
  (mail-test/screens:press-until-shown! "q" "*mail: lists*")
  (check-equal? "Thread 20" (let ([line (mail-test/screens:line-at-point)]) (substring line (- (string-length line) 9) (string-length line)))))

(test "a thread that leaves a list no view shows leaves point on the next"
  (mail-test/screens:goto! "Thread 22")
  (elsewhere-while! (lambda () (remove! "t22") (mail/store:index!) (reading!)))
  (check-equal? "t23 Thread 23" (mail-test/screens:line-at-point)))

(test "a row loses its bold when its message is marked read, with no key"
  (test-user:press! "M-<")
  (check-equal? "true" (test-user:element-attribute (mail-test/screens:row "Arrived") "data-unread"))
  (mail/store:tag! '("new1") '("-unread"))
  (mail-test/screens:wait-until (lambda () (not (test-user:element-attribute (mail-test/screens:row "Arrived") "data-unread")))))

(define searches 0)

(define (count-searches next query limit hidden?)
  (set! searches (fx+ searches 1))
  (next query limit hidden?))

(test "changes that come while a list is read are read once more, not once each"
  (advice-add! mail/store:search count-searches)
  (reading!)
  (set! searches 0)
  (let ([held #f])
    (define (hold next query limit hidden?)
      (if held (next query limit hidden?) (begin (suspend (lambda (resume) (set! held resume))) (next query limit hidden?))))
    (advice-add! mail/store:search hold)
    (mail/store:changed)
    (test-runner:wait-until (lambda () held))
    (mail/store:changed)
    (mail/store:changed)
    (mail/store:changed)
    (held void)
    (reading!)
    (advice-remove! mail/store:search hold))
  (check-equal? 2 searches)
  (advice-remove! mail/store:search count-searches))

(test "C-g ends the wait of the g that asked for a reading, not the reading"
  (let ([held #f])
    (define (hold next query limit hidden?)
      (suspend (lambda (resume) (set! held resume)))
      (next query limit hidden?))
    (add! "new2" "During a wait" (- now 15))
    (advice-add! mail/store:search hold)
    (test-user:press! "g")
    (test-runner:wait-until (lambda () held))
    (test-user:press! "C-g")
    (advice-remove! mail/store:search hold)
    (held void)
    (mail-test/screens:wait-until (lambda () (string=? "new2 During a wait" (car (mail-test/screens:lines)))))
    (remove! "new2")
    (mail-test/screens:press-until! "g" (lambda () (not (member "new2 During a wait" (mail-test/screens:lines)))))))

(test "C-g while a list is first read leaves none behind"
  (let ([held #f] [before (buffers:all)])
    (define (hold next query limit hidden?)
      (suspend (lambda (resume) (set! held resume)))
      (next query limit hidden?))
    (advice-add! mail/store:search hold)
    (test-user:press! "j u")
    (test-runner:wait-until (lambda () held))
    (test-user:press! "C-g")
    (advice-remove! mail/store:search hold)
    (check-equal? #f (mail/list:open-buffer (tables:ref mail/list:saved-searches "u")))
    (check (eq? b (mail-test/screens:shown)))))

(define (while-held! keys thunk)
  (let ([held '()])
    (define (hold next query limit hidden?)
      (let ([found (next query limit hidden?)])
        (suspend (lambda (resume) (set! held (cons resume held))))
        found))
    (define (press-until-held! keys n)
      (test-user:press! keys)
      (test-runner:wait-until (lambda () (fx= n (length held)))))
    (advice-add! mail/store:search hold)
    (press-until-held! keys 1)
    (thunk press-until-held!)
    (advice-remove! mail/store:search hold)
    (for-each (lambda (resume) (resume void)) (reverse held))))

(define (unread-lists)
  (filter (lambda (name) (mail-test/maildir:contains? name "unread")) (map buffers:name (buffers:all))))

(test "a list asked for twice before it is read is one list"
  (while-held! "j u"
    (lambda (press-until-held!) (press-until-held! "j u" 2)))
  (mail-test/screens:wait-until (lambda () (equal? "*mail: unread*" (mail-test/screens:shown-name))))
  (test-user:settle)
  (check-equal? '("*mail: unread*") (unread-lists))
  (mail-test/screens:press-until-shown! "q" "*mail: lists*"))

(test "mail that comes while a list is first read is in it"
  (while-held! "j u"
    (lambda (press-until-held!)
      (add! "new3" "During the first reading" (- now 5))
      (mail/store:index!)))
  (mail-test/screens:wait-until
    (lambda () (and (equal? "*mail: unread*" (mail-test/screens:shown-name)) (member "new3 During the first reading" (mail-test/screens:lines)))))
  (mail-test/screens:press-until-shown! "q" "*mail: lists*")
  (remove! "new3")
  (mail-test/screens:press-until! "g" (lambda () (not (member "new3 During the first reading" (mail-test/screens:lines))))))

(test "a reading that fails after C-g ended the wait for it says why"
  (let ([held #f])
    (define (hold next query limit hidden?)
      (suspend (lambda (resume) (set! held resume)))
      (next query limit hidden?))
    (advice-add! mail/store:search hold)
    (test-user:press! "g")
    (test-runner:wait-until (lambda () held))
    (test-user:press! "C-g")
    (advice-remove! mail/store:search hold)
    (options:set! mail/store:notmuch-program "no-such-notmuch")
    (let ([reports (eval-test/caught-reports:awaited 1 (lambda () (held void)))])
      (check-equal? '("could not start no-such-notmuch") (map condition-message reports)))
    (options:unset! mail/store:notmuch-program)))

(test "a refresh that fails says notmuch's reason once, and the list keeps what it had"
  (let ([before (mail-test/screens:lines)])
    (options:set! mail/store:notmuch-program "no-such-notmuch")
    (let ([reports (eval-test/caught-reports:awaited 1 (lambda () (mail/store:changed)))])
      (check-equal? '("could not start no-such-notmuch") (map condition-message reports)))
    (check (mail-test/maildir:contains? (mail-test/screens:refused-by "g") "could not start no-such-notmuch"))
    (options:unset! mail/store:notmuch-program)
    (check-equal? before (mail-test/screens:lines))))

(test "a list closed while it is read ends its reading in silence"
  (let ([held #f])
    (define (hold next query limit hidden?)
      (let ([found (next query limit hidden?)]) (suspend (lambda (resume) (set! held resume))) found))
    (advice-add! mail/store:search hold)
    (mail/store:changed)
    (test-runner:wait-until (lambda () held))
    (advice-remove! mail/store:search hold)
    (buffers:kill! b)
    (held void)
    (test-user:settle)
    (check-equal? #f (memq b (buffers:all)))))

(test "lines above the rows stand over the first thread, and RET or a click does what each says"
  (let* ([did '()] [b (show!)] [top (car (mail-test/screens:lines))])
    (check-equal? top (mail-test/screens:line-at-point))
    (mail/list:set-lines! b
      (map (lambda (text) (mail/list:line text (lambda () (set! did (cons text did))))) '("One problem" "Another")))
    (check-equal? (list "One problem" "Another" top) (list-head (mail-test/screens:lines) 3))
    (check-equal? top (mail-test/screens:line-at-point))
    (check-equal? #f (mail/list:line-act (mail-test/screens:view)))
    (test-user:press! "p RET")
    (check-equal? '("Another") did)
    (test-user:click! (mail-test/screens:view) (mail-test/screens:position-of b "One"))
    (check-equal? '("One problem" "Another") did)
    (mail/list:set-lines! b '())
    (check-equal? top (car (mail-test/screens:lines)))
    (check-equal? top (mail-test/screens:line-at-point))))

(test "a list whose last thread leaves says that there is none, and one that arrives is at point"
  (mail/list:show! "one" "id:new1" #f)
  (remove! "new1")
  (mail/store:index!)
  (mail-test/screens:wait-until (lambda () (equal? '("No mail here") (mail-test/screens:lines))))
  (check-equal? "No thread here" (let ([said (mail-test/screens:refused-by "RET")]) (substring said (- (string-length said) 14) (string-length said))))
  (add! "new1" "Again" (- now 20))
  (mail/store:index!)
  (mail-test/screens:wait-until (lambda () (equal? '("new1 Again") (mail-test/screens:lines))))
  (check-equal? "new1 Again" (mail-test/screens:line-at-point)))
