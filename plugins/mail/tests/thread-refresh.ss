#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (options) (ui) (echo-area)
        (mail) (mail store) (mail sync) (mail list) (mail view) (mail-test maildir) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define now (time-second (current-time)))

(define (reply-to id) (list (cons "In-Reply-To" (format "<~a>" id)) (cons "References" (format "<~a>" id))))

(define (add! id sender hours flags body . more)
  (apply mail-test/maildir:add-message! "purelymail/Lists"
    (mail-test/maildir:message-text
      (append (list (cons "From" (format "~a <~a@example.net>" sender id)) '("To" . "jay@example.org") '("Subject" . "Plan") (cons "Message-ID" (format "<~a>" id))
                    (cons "Date" (mail-test/screens:date-at (- now (* 3600 hours)))) '("MIME-Version" . "1.0"))
              more)
      body)
    flags))

(define (remove! id)
  (for-each delete-file (mail-test/maildir:split-lines (mail-test/maildir:notmuch "search" "--output=files" (string-append "id:" id)))))

(add! "a1" "Ann" 50 '("S") "one\n")
(apply add! "a2" "Bea" 48 '("S") "two\n" (reply-to "a1"))
(apply add! "a3" "Cal" 47 '("S") "three\nand more\n" (reply-to "a2"))
(mail-test/maildir:notmuch "new")

(define all (mail/list:show! "lists" "folder:purelymail/Lists" #f))

(define (open! id)
  (mail/view:show! (car (mail/store:search (format "id:~a" id) 1 #t)) all (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view)))
  (test-user:settle)
  (mail-test/screens:shown))

(define (names) (map (lambda (h) (substring h 0 3)) (mail-test/screens:headings)))

(define (wait-names! expected) (mail-test/screens:wait-until (lambda () (equal? expected (names)))))

(define (shown-text) (mail-test/screens:text-of (mail-test/screens:shown)))

(open! "a1")

(test "a message that arrives in an open thread appears at its end, open, and point and folds stay"
  (check-equal? '(open folded open) (mail-test/screens:open-messages))
  (test-user:press! "C-u 9 p TAB n TAB")
  (mail-test/screens:goto! "two")
  (apply add! "a4" "Dot" 46 '() "four\n" (reply-to "a3"))
  (mail/store:index!)
  (wait-names! '("Ann" "Bea" "Cal" "Dot"))
  (check-equal? '(folded open open open) (mail-test/screens:open-messages))
  (check-equal? "two" (mail-test/screens:line-at-point))
  (check (member "unread" (mail-test/maildir:message-tags "a4"))))

(test "a late message of an earlier date goes in its place, and one marked elsewhere shows it"
  (apply add! "a15" "Abe" 49 '("S") "between\n" (reply-to "a1"))
  (mail/store:index!)
  (wait-names! '("Ann" "Abe" "Bea" "Cal" "Dot"))
  (check-equal? "two" (mail-test/screens:line-at-point))
  (mail-test/maildir:notmuch "tag" "-unread" "id:a4")
  (test-user:press! "g")
  (mail-test/screens:wait-until (lambda () (not (test-user:element-attribute (car (reverse (mail-test/screens:elements "mail-message-from"))) "data-unread")))))

(test "a refresh reads the text of no message on screen again"
  (let ([read '()])
    (define (note next ids proc) (set! read (append ids read)) (next ids proc))
    (advice-add! mail/store:read-messages note)
    (mail/view:refresh! (mail-test/screens:shown))
    (advice-remove! mail/store:read-messages note)
    (check-equal? '() read)))

(test "a message that goes takes point to the next, and from the last to the one before"
  (remove! "a2")
  (mail/store:index!)
  (wait-names! '("Ann" "Abe" "Cal" "Dot"))
  (check (mail-test/maildir:contains? (mail-test/screens:heading-at-point) "Cal"))
  (check (mail-test/screens:at-heading?))
  (mail-test/screens:goto! "four")
  (remove! "a4")
  (mail/store:index!)
  (wait-names! '("Ann" "Abe" "Cal"))
  (check (mail-test/maildir:contains? (mail-test/screens:heading-at-point) "Cal")))

(test "a read mark that fails says why, and the message stays unread"
  (test-user:press! "C-u 9 p")
  (mail/store:tag! '("a3") '("+unread"))
  (mail/list:refresh! all)
  (mail/view:refresh! (mail-test/screens:shown))
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (let ([reports (eval-test/caught-reports:awaited 1 (lambda () (test-user:press! "C-u 2 n")))])
    (check-equal? '("could not start no-such-notmuch") (map condition-message reports)))
  (options:unset! mail/store:notmuch-program)
  (check (member "unread" (mail-test/maildir:message-tags "a3")))
  (check-equal? "true" (test-user:element-attribute (car (reverse (mail-test/screens:elements "mail-message-from"))) "data-unread"))
  (test-user:press! "p n")
  (mail-test/screens:wait-until (lambda () (not (member "unread" (mail-test/maildir:message-tags "a3"))))))

(test "a thread whose messages have all gone says so, and one opened from an old row does too and refreshes the list"
  (add! "b1" "Eve" 40 '("S") "alone\n")
  (mail/store:index!)
  (open! "b1")
  (remove! "b1")
  (mail/store:index!)
  (mail-test/screens:wait-until (lambda () (equal? "Plan\nThis thread is no longer here\n" (shown-text))))
  (mail-test/screens:press-until-shown! "q" "*mail: Plan*")
  (mail-test/screens:press-until-shown! "q" "*mail: lists*")
  (add! "b2" "Fay" 39 '("S") "alone\n")
  (mail-test/screens:press-until! "g" (lambda () (member "Fay Plan" (mail-test/screens:lines))))
  (remove! "b2")
  (mail-test/maildir:notmuch "new")
  (mail-test/screens:goto! "Fay")
  (mail-test/screens:press-until-said! "RET" "This thread is no longer here")
  (mail-test/screens:wait-until (lambda () (not (member "Fay Plan" (mail-test/screens:lines)))))
  (check-equal? "*mail: lists*" (mail-test/screens:shown-name)))

(test "a thread notmuch cannot read says its reason and leaves no buffer"
  (let ([before (buffers:all)])
    (mail-test/screens:goto! "Plan")
    (options:set! mail/store:notmuch-program "no-such-notmuch")
    (check (mail-test/maildir:contains? (mail-test/screens:refused-by "RET") "could not start no-such-notmuch"))
    (options:unset! mail/store:notmuch-program)
    (check-equal? (length before) (length (buffers:all)))))

(test "a message of a thread in the trash is left out of it, and shown when the list it is opened from shows the trash"
  (let ([trash (mail/list:show! "trash" "path:\"personal-gmail/[Gmail]/Trash/**\"" #t)] [thread (car (mail/store:search "id:g1@example.com" 1 #f))]
        [open! (lambda (list thread) (mail/view:show! thread list (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view))))])
    (open! all thread)
    (check-equal? 2 (length (names)))
    (open! trash thread)
    (check-equal? 3 (length (names)))))

(define (repeat n s) (apply string-append (map (lambda (i) s) (iota n))))

(define (chain! prefix n flags body . headers)
  (for-each
    (lambda (i)
      (apply add! (format "~a~a" prefix i) (format "~a~3,'0d" prefix i) (+ 100 (/ (- n i) 60)) flags body
        (append headers (if (= i 0) '() (reply-to (format "~a~a" prefix (- i 1)))))))
    (iota n)))

(define (older-line) (cadr (mail-test/screens:lines)))

(chain! "c" 230 '("S") "short\n")
(chain! "p" 25 '() (repeat 20000 "<p>a") '("Content-Type" . "text/html"))
(chain! "t" 4 '("S") (repeat 90000 "123456789\n"))
(mail/store:index!)

(test "a thread of 230 messages shows the newest 100, and RET or a click on its first line 100 more, until it shows all"
  (open! "c0")
  (check-equal? 100 (length (names)))
  (check-equal? "130 older messages. Show more" (older-line))
  (check (mail-test/maildir:contains? (car (mail-test/screens:headings)) "c130"))
  (let ([here (mail-test/screens:heading-at-point)])
    (mail/view:more! (mail-test/screens:shown))
    (check-equal? here (mail-test/screens:heading-at-point)))
  (check-equal? '(200 "30 older messages. Show more") (list (length (names)) (older-line)))
  (mail-test/screens:goto! "30 older")
  (mail-test/screens:press-until! "RET" (lambda () (fx= 230 (length (names)))))
  (check (mail-test/maildir:contains? (older-line) "c000")))

(test "older messages asked for while a refresh goes on are shown"
  (let ([held #f] [b (mail-test/screens:shown)])
    (define (hold next ids)
      (unless held (suspend (lambda (resume) (set! held resume))))
      (next ids))
    (buffers:kill! b)
    (open! "c0")
    (check-equal? 100 (length (names)))
    (advice-add! mail/store:messages hold)
    (mail/store:changed)
    (test-runner:wait-until (lambda () held))
    (mail-test/screens:goto! "Show more")
    (test-user:press! "RET")
    (held void)
    (mail-test/screens:wait-until (lambda () (fx= 200 (length (names)))))
    (advice-remove! mail/store:messages hold)
    (check-equal? "30 older messages. Show more" (older-line))))

(test "what is on screen stays when mail arrives past the limit"
  (open! "c0")
  (buffers:kill! (mail-test/screens:shown))
  (open! "c0")
  (apply add! "c230" "New" 1 '() "new\n" (reply-to "c229"))
  (mail/store:index!)
  (mail-test/screens:wait-until (lambda () (fx= 101 (length (names)))))
  (check-equal? "130 older messages. Show more" (older-line)))

(test "a thread of messages of 20,000 pieces shows the newest alone, and one more each time"
  (open! "p0")
  (check-equal? '(1 "24 older messages. Show more") (list (length (names)) (older-line)))
  (test-user:click! (mail-test/screens:view) (mail-test/screens:position-of (mail-test/screens:shown) "Show more"))
  (mail-test/screens:wait-until (lambda () (equal? "23 older messages. Show more" (older-line))))
  (check-equal? 2 (length (names))))

(test "a thread of long texts stops past 2,000,000 characters"
  (open! "t0")
  (check-equal? '(3 "1 older message. Show more") (list (length (names)) (older-line))))

(test "C-g while more is read shows no more"
  (let ([held #f])
    (define (hold next id hidden?) (suspend (lambda (resume) (set! held resume))) (next id hidden?))
    (mail-test/screens:goto! "Show more")
    (advice-add! mail/store:thread-message-ids hold)
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () held))
    (test-user:press! "C-g")
    (advice-remove! mail/store:thread-message-ids hold)
    (held void)
    (mail/view:refresh! (mail-test/screens:shown))
    (check-equal? '(3 "1 older message. Show more") (list (length (names)) (older-line)))))

(test "keys are served between one message and the next while a thread is read"
  (let ([served 0] [at '()] [convert (eval-in-module '%make-shown '(mail view))])
    (define (note next . arguments) (set! at (cons served at)) (apply next arguments))
    (for-each (lambda (b) (when (mail-test/maildir:contains? (buffers:name b) "*mail: Plan*") (buffers:kill! b))) (buffers:all))
    (advice-add! convert note)
    (let ([reading (spawn-task (lambda (restore) (open! "c5")))])
      (let loop ()
        (unless (eq? 'done (task-state reading))
          (set! served (+ served 1))
          (suspend (lambda (resume) (resume void)))
          (loop))))
    (advice-remove! convert note)
    (check-equal? 100 (length at))
    (check (for-all (lambda (later earlier) (> later earlier)) (list-head at 99) (cdr at)))))
