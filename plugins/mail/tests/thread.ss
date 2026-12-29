#!tuna
(import (modes) (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (ui) (options) (tables) (keys) (commands)
        (echo-area) (isearch) (mail) (mail store) (mail sync) (mail list) (mail view) (mail-test maildir) (mail-test memory) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(mail-test/maildir:stub-msmtp! "--file=/none")
(options:set! mail/sync:command #f)

(define now (time-second (current-time)))

(define (reply-to id) (list (cons "In-Reply-To" (format "<~a>" id)) (cons "References" (format "<~a>" id))))

(define (add! id sender subject hours flags . more)
  (apply mail-test/maildir:add-message! "purelymail/INBOX"
    (apply mail-test/screens:letter id sender subject (- now (* 3600 hours)) more) flags))

(add! "q1" "Ann" "Quarterly plan" 40 '("S"))
(mail-test/maildir:add-message! "purelymail/INBOX"
  (mail-test/maildir:message-text
    (append (list '("From" . "Bea <q2@example.net>") '("To" . "jay@example.org") '("Subject" . "Re: Quarterly plan") '("Message-ID" . "<q2>")
                  (cons "Date" (mail-test/screens:date-at (- now (* 3600 39)))))
            (reply-to "q1"))
    "The budget holds.\n")
  "S")
(apply add! "q3" "Cal" "Re: Quarterly plan" 38 '() (reply-to "q2"))
(apply add! "q4" "Dot" "Re: Quarterly plan" 37 '() (reply-to "q3"))
(apply add! "q5" "Eli" "Other matters" 36 '() (reply-to "q4"))
(add! "s1" "Fay" "Settled" 50 '("S"))
(apply add! "s2" "Gus" "Re: Settled" 49 '("S") (reply-to "s1"))
(mail-test/maildir:notmuch "new")

(define (unread? id) (and (member "unread" (mail-test/maildir:message-tags id)) #t))

(define (wait-read! . ids) (mail-test/screens:wait-until (lambda () (not (exists unread? ids)))))

(define (press-until-point-at! keys heading)
  (mail-test/screens:press-until! keys (lambda () (let ([h (mail-test/screens:heading-at-point)]) (and h (mail-test/maildir:contains? h heading))))))

(define (starts? s start) (and (fx>= (string-length s) (string-length start)) (string=? start (substring s 0 (string-length start)))))

(define (names) (map (lambda (h) (substring h 0 3)) (mail-test/screens:headings)))

(mail:mail)

(test "RET opens the thread, its messages oldest first, the unread ones and the newest open, with point on the first unread one"
  (mail-test/screens:open-thread! "Other matters")
  (check-equal? "*mail: Other matters*" (mail-test/screens:shown-name))
  (check-equal? '("Ann" "Bea" "Cal" "Dot" "Eli") (names))
  (check-equal? '(folded folded open open open) (mail-test/screens:open-messages))
  (check (starts? (mail-test/screens:heading-at-point) "Cal  q3@example.net"))
  (check (mail-test/screens:at-heading?)))

(test "a heading shows the sender, the address beside the name and the date, bold while unread; below stand to, and the subject when it is another"
  (check-equal? "Eli  q5@example.net" (car (reverse (mail-test/screens:headings))))
  (check-equal? '(#f #f "true" "true")
    (map (lambda (e) (test-user:element-attribute e "data-unread"))
         (let ([all (mail-test/screens:elements "mail-message-from")]) (list (car all) (cadr all) (cadddr all) (car (reverse all))))))
  (check-equal? 5 (length (mail-test/screens:elements "mail-message-date")))
  (check (mail-test/maildir:contains? (caddr (mail-test/screens:message-texts)) "to jay@example.org\nsubject Re: Quarterly plan\nText of Re: Quarterly plan."))
  (check-equal? #f (mail-test/maildir:contains? (car (reverse (mail-test/screens:message-texts))) "subject")))

(test "a message is marked read when point enters it, and not before"
  (wait-read! "q3")
  (check-equal? '(#t #t) (map unread? '("q4" "q5")))
  (press-until-point-at! "n" "Dot")
  (wait-read! "q4")
  (check (unread? "q5"))
  (press-until-point-at! "n" "Eli")
  (wait-read! "q5"))

(test "n and p go to the next and previous message, p first to the heading of its own, and at an end they say so"
  (mail-test/screens:press-until-said! "n" "No next message")
  (test-user:press! "C-n C-n")
  (check-equal? #f (mail-test/screens:at-heading?))
  (press-until-point-at! "p" "Eli")
  (check (mail-test/screens:at-heading?))
  (press-until-point-at! "p" "Dot")
  (press-until-point-at! "C-u 9 p" "Ann")
  (mail-test/screens:press-until-said! "p" "No previous message")
  (press-until-point-at! "C-u 2 n" "Cal"))

(test "TAB folds a message, S-TAB folds and unfolds them all, and one that opens around point is marked read"
  (mail/store:tag! '("q1" "q3") '("+unread"))
  (mail-test/screens:wait-until (lambda ()
      (equal? '("true" #f "true" #f #f)
        (map (lambda (e) (test-user:element-attribute e "data-unread")) (mail-test/screens:elements "mail-message-from")))))
  (press-until-point-at! "C-u 9 p" "Ann")
  (test-user:settle)
  (check (unread? "q1"))
  (test-user:press! "TAB")
  (check-equal? '(open folded open open open) (mail-test/screens:open-messages))
  (wait-read! "q1")
  (test-user:press! "S-TAB")
  (check-equal? '(open open open open open) (mail-test/screens:open-messages))
  (test-user:press! "S-TAB")
  (check-equal? '(folded folded folded folded folded) (mail-test/screens:open-messages))
  (check (unread? "q3"))
  (press-until-point-at! "C-u 2 n" "Cal")
  (test-user:settle)
  (check (unread? "q3"))
  (test-user:press! "S-TAB")
  (wait-read! "q3"))

(test "SPC and DEL scroll and leave the thread as it is"
  (let ([b (mail-test/screens:shown)] [files (mail-test/maildir:folder-files "purelymail/INBOX")])
    (test-user:press! "M-<")
    (mail-test/screens:refused-by "DEL")
    (test-user:press! "M->")
    (mail-test/screens:refused-by "SPC")
    (check (eq? b (mail-test/screens:shown)))
    (check-equal? files (mail-test/maildir:folder-files "purelymail/INBOX"))))

(test "C-s finds text in a folded message and opens it, and a message found so is marked read"
  (mail/store:tag! '("q2") '("+unread"))
  (mail-test/screens:wait-until (lambda () (test-user:element-attribute (cadr (mail-test/screens:elements "mail-message-from")) "data-unread")))
  (press-until-point-at! "C-u 9 p" "Ann")
  (unless (equal? (cadr (mail-test/screens:open-messages)) 'folded)
    (test-user:press! "n TAB p"))
  (check-equal? 'folded (cadr (mail-test/screens:open-messages)))
  (test-user:press! "C-s")
  (test-user:type! "budget")
  (test-user:press! "C-s RET")
  (check (starts? (mail-test/screens:heading-at-point) "Bea"))
  (check-equal? 'open (cadr (mail-test/screens:open-messages)))
  (wait-read! "q2"))

(test "a thread takes no typed text"
  (let ([before (mail-test/screens:message-texts)])
    (mail-test/screens:refused-by "x")
    (check-equal? before (mail-test/screens:message-texts))))

(test "q closes the thread and goes back to its row in the list, no longer bold"
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (check-equal? #f (buffers:find "*mail: Other matters*"))
  (check (mail-test/maildir:contains? (mail-test/screens:line-at-point) "Other matters"))
  (mail-test/screens:wait-until (lambda () (not (test-user:element-attribute (mail-test/screens:row "Other matters") "data-unread")))))

(test "a thread with nothing unread opens with point on its newest message"
  (mail-test/screens:open-thread! "Settled")
  (check-equal? '(folded open) (mail-test/screens:open-messages))
  (check (starts? (mail-test/screens:heading-at-point) "Gus"))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(test "opened from a search made with s, the messages it found are open too, and from the list of a key they are not"
  (test-user:press! "s")
  (test-user:type! "from:s1@example.net")
  (mail-test/screens:press-until! "RET" (lambda () (equal? '("Fay, Gus Settled") (mail-test/screens:lines))))
  (mail-test/screens:open-thread! "Settled")
  (check-equal? '(open open) (mail-test/screens:open-messages))
  (mail-test/screens:press-until-shown! "q" "*mail: from:s1@example.net*")
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(test "a click on a row opens its thread"
  (test-user:click! (mail-test/screens:view) (mail-test/screens:position-of (mail-test/screens:shown) "Settled"))
  (mail-test/screens:wait-until mail-test/screens:thread?)
  (check-equal? "*mail: Settled*" (mail-test/screens:shown-name))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(define (inbox-subjects) (map mail/store:thread-subject (mail/store:search (mail/store:role-query (mail/store:role inbox)) 100 #f)))

(define (press-until-thread! keys subject)
  (mail-test/screens:press-until! keys (lambda () (and (mail-test/screens:thread?) (equal? (format "*mail: ~a*" subject) (mail-test/screens:shown-name))))))

(test "M-n and M-p open the next and previous thread in place of this one, and the list's point follows"
  (let ([subjects (inbox-subjects)] [before (length (buffers:all))])
    (test-user:press! "M-<")
    (press-until-thread! "RET" (car subjects))
    (press-until-thread! "M-n" (cadr subjects))
    (press-until-thread! "C-u 2 M-n" (cadddr subjects))
    (press-until-thread! "M-p" (caddr subjects))
    (check-equal? (fx+ before 1) (length (buffers:all)))
    (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
    (check (mail-test/maildir:contains? (mail-test/screens:line-at-point) (caddr subjects)))
    (check-equal? before (length (buffers:all)))))

(test "at the end of the list M-n says that there is no next thread, and at its start M-p that there is none before"
  (test-user:press! "M-<")
  (press-until-thread! "RET" (car (inbox-subjects)))
  (mail-test/screens:press-until-said! "M-p" "No previous thread")
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (mail-test/screens:goto! (car (reverse (inbox-subjects))))
  (press-until-thread! "RET" (car (reverse (inbox-subjects))))
  (mail-test/screens:press-until-said! "M-n" "No next thread")
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(test "a thread that left its list when it was read goes on to the one that stood after it"
  (mail/store:tag! '("m4@shop.example" "m5@example.net" "m7@example.net") '("+unread"))
  (mail-test/screens:press-until-shown! "j u" "*mail: unread*")
  (check-equal? '("Frank Re: Re: plans" "Dan Report" "Shop Sale") (list-head (mail-test/screens:lines) 3))
  (mail-test/screens:open-thread! "Re: Re: plans")
  (wait-read! "m7@example.net")
  (mail-test/screens:wait-until (lambda () (not (member "Frank Re: Re: plans" (mail-test/screens:lines-of (buffers:find "*mail: unread*"))))))
  (press-until-thread! "M-n" "Report")
  (wait-read! "m5@example.net")
  (press-until-thread! "M-n" "Sale")
  (mail-test/screens:press-until-shown! "q" "*mail: unread*")
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(define (other-view) (car (layout:other-views)))

(test "C-o shows the thread in the other view, leaves the list selected and marks nothing read"
  (mail/store:tag! '("m5@example.net") '("+unread"))
  (mail-test/screens:goto! "Report")
  (mail-test/screens:press-until! "C-o" (lambda () (buffers:find "*mail: Report*")))
  (check-equal? "*mail: inbox*" (mail-test/screens:shown-name))
  (check-equal? "*mail: Report*" (buffers:name (views:buffer (other-view))))
  (test-user:press! "n p")
  (check (unread? "m5@example.net"))
  (test-user:press! "C-x o")
  (check-equal? "*mail: Report*" (mail-test/screens:shown-name))
  (wait-read! "m5@example.net"))

(test "with the list beside it, M-n moves the list's point where it stands"
  (press-until-thread! "M-n" "Sale")
  (test-user:press! "C-x o")
  (check-equal? "*mail: inbox*" (mail-test/screens:shown-name))
  (check-equal? "Shop Sale" (mail-test/screens:line-at-point))
  (test-user:press! "C-x 1")
  (buffers:kill! (buffers:find "*mail: Sale*")))

(test "o opens the thread in the other view and selects that"
  (mail-test/screens:goto! "Settled")
  (press-until-thread! "o" "Settled")
  (check-equal? 2 (length (layout:other-views)))
  (test-user:press! "C-x 1")
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (check-equal? #f (buffers:find "*mail: Settled*")))

(test "two threads of one subject have a buffer each, and one thread opened twice has one"
  (add! "dup1" "Hal" "Invoice" 10 '("S"))
  (add! "dup2" "Ida" "Invoice" 9 '("S"))
  (mail-test/screens:press-until! "g" (lambda () (member "Ida Invoice" (mail-test/screens:lines))))
  (let* ([inbox (mail-test/screens:shown)] [threads (mail/store:search "subject:invoice and (id:dup1 or id:dup2)" 10 #f)]
         [open (lambda (t) (mail/view:show! t inbox (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view))))]
         [first (open (car threads))] [second (open (cadr threads))])
    (check-equal? '("*mail: Invoice*" "*mail: Invoice*<2>") (map buffers:name (list first second)))
    (check (eq? first (open (car threads))))
    (for-each buffers:kill! (list first second))
    (layout:switch-to-buffer inbox)))

(define (while-held thunk)
  (let ([held '()])
    (define (hold next id hidden?) (suspend (lambda (resume) (set! held (cons resume held)))) (next id hidden?))
    (advice-add! mail/store:thread-message-ids hold)
    (thunk (lambda (n) (test-runner:wait-until (lambda () (fx= n (length held))))))
    (advice-remove! mail/store:thread-message-ids hold)
    (for-each (lambda (resume) (resume void)) held)))

(test "a thread asked for twice before it is read is one buffer"
  (let ([inbox (mail-test/screens:shown)] [thread (car (mail/store:search "id:s1" 1 #f))] [shown '()])
    (while-held
      (lambda (wait-held!)
        (for-each
          (lambda (n)
            (spawn-task (lambda (restore) (set! shown (cons (mail/view:show! thread inbox (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view))) shown))))
            (wait-held! n))
          '(1 2))))
    (test-runner:wait-until (lambda () (fx= 2 (length shown))))
    (check (eq? (car shown) (cadr shown)))
    (check-equal? '("*mail: Settled*") (filter (lambda (name) (starts? name "*mail: Settled")) (map buffers:name (buffers:all))))
    (mail-test/screens:press-until-shown! "q" "*mail: inbox*")))

(test "keys typed while a thread is read go to the thread"
  (mail/store:tag! '("q4" "q5") '("+unread"))
  (mail-test/screens:goto! "Other matters")
  (while-held
    (lambda (wait-held!)
      (test-user:press! "RET")
      (wait-held! 1)
      (spawn-task (lambda (restore) (test-user:press! "n")))))
  (mail-test/screens:wait-until (lambda () (and (mail-test/screens:thread?) (mail-test/screens:heading-at-point) (starts? (mail-test/screens:heading-at-point) "Eli"))))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (check (mail-test/maildir:contains? (mail-test/screens:line-at-point) "Other matters")))

(test "C-g while a thread is read opens nothing"
  (while-held
    (lambda (wait-held!)
      (mail-test/screens:goto! "Settled")
      (test-user:press! "RET")
      (wait-held! 1)
      (test-user:press! "C-g")))
  (test-user:settle)
  (check-equal? "*mail: inbox*" (mail-test/screens:shown-name))
  (check-equal? #f (buffers:find "*mail: Settled*")))

(test "a thread that is open shows the messages a new search found open too"
  (let ([thread (car (mail/store:search "id:s1" 1 #f))] [here (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view))])
    (mail/view:show! thread (mail/list:open-buffer mail/list:inbox) here)
    (check-equal? '(folded open) (mail-test/screens:open-messages))
    (let ([found (mail/list:show! "from:fay" "id:s1" #f)])
      (mail/view:show! thread found here)
      (check-equal? '(open open) (mail-test/screens:open-messages)))))

(test "from the last row, read and gone from the list beside it, M-n finds no next thread and M-p the one before"
  (mail/store:tag! '("m4@shop.example" "m5@example.net") '("+unread"))
  (mail-test/screens:press-until-shown! "j u" "*mail: unread*")
  (mail/list:refresh! (mail-test/screens:shown))
  (let ([last (car (reverse (mail-test/screens:lines)))] [unread (mail-test/screens:shown)])
    (test-user:press! "M-> p n C-a")
    (check-equal? last (mail-test/screens:line-at-point))
    (mail-test/screens:press-until! "o" mail-test/screens:thread?)
    (let ([opened (mail-test/screens:shown-name)])
      (mail-test/screens:wait-until (lambda () (not (member last (mail-test/screens:lines-of unread)))))
      (mail-test/screens:press-until-said! "M-n" "No next thread")
      (check-equal? opened (mail-test/screens:shown-name))
      (let ([before (mail/store:thread-subject (mail/list:neighbour unread (mail/view:thread-id (mail-test/screens:shown)) -1))])
        (check (mail-test/maildir:contains? (car (reverse (mail-test/screens:lines-of unread))) before))
        (press-until-thread! "M-p" before)
        (buffers:kill! (mail-test/screens:shown)))
      (buffers:kill! unread)))
  (test-user:press! "C-x 1")
  (layout:switch-to-buffer (mail/list:open-buffer mail/list:inbox)))

(test "C-o of a thread that is open, from a search that found a folded message, unfolds it and marks nothing read"
  (mail/store:tag! '("q3" "q5") '("+unread"))
  (mail-test/screens:goto! "Other matters")
  (mail-test/screens:press-until! "C-o" (lambda () (buffers:find "*mail: Other matters*")))
  (let ([inbox (mail-test/screens:shown)] [found (mail/list:show! "from:ann" "id:q1" #f)] [thread (buffers:find "*mail: Other matters*")])
    (test-user:press! "C-o")
    (mail-test/screens:wait-until
      (lambda ()
        (let ([view (find (lambda (v) (eq? thread (views:buffer v))) (layout:views))])
          (and view (not (ui:section-hidden? view (car (ui:top-sections thread))))))))
    (check (eq? found (mail-test/screens:shown)))
    (mail/view:refresh! thread)
    (check-equal? '(#t #t) (map unread? '("q3" "q5")))
    (buffers:kill! thread)
    (test-user:press! "C-x 1")
    (layout:switch-to-buffer inbox)
    (buffers:kill! found)))

;; A re-read writes a heading anew when its message's read mark changes, which
;; leaves point on the node's start, where no cursor stands, until the batch
;; ends. A key can be handled before that.
(test "n and p go on from the message point is in while its heading has just been written anew"
  (mail-test/screens:open-thread! "Settled")
  (press-until-point-at! "C-u 9 p" "Fay")
  (let* ([view (mail-test/screens:view)] [b (mail-test/screens:shown)]
         [written-anew!
           (lambda ()
             (let* ([start (ui:section-heading-start (ui:section-at view))] [end (document:node-end (document:token (buffers:document b) start))]
                    [heading (buffers:piece b start end)])
               (buffers:splice! b start end (document:from-datum ""))
               (buffers:splice! b start start heading)
               (check-equal? start (views:point view))))])
    (written-anew!)
    (mail/view:go-to-message! view 1)
    (check (starts? (mail-test/screens:heading-at-point) "Gus"))
    (written-anew!)
    (mail/view:go-to-message! view -1)
    (check (starts? (mail-test/screens:heading-at-point) "Fay")))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(define (closed-buffers-alive open)
  (let ([closed '()])
    (for-each
      (lambda (i)
        (let ([b (open)]) (set! closed (cons (weak-cons b #f) closed)) (buffers:kill! b)))
      (iota 4))
    (test-user:settle)
    (mail-test/memory:collect-all!)
    (length (filter (lambda (p) (not (bwp-object? (car p)))) closed))))

(test "a closed thread and a closed list are let go"
  (let ([inbox (mail-test/screens:shown)] [thread (car (mail/store:search "id:s1" 1 #f))])
    ;; The view and the last command can hold on to the last one.
    (check (<= (closed-buffers-alive (lambda () (mail/view:show! thread inbox (lambda (b) (layout:switch-to-buffer b) (mail-test/screens:view))))) 1))
    (check (<= (closed-buffers-alive (lambda () (mail/list:show! "sale" "subject:sale" #f))) 1))
    (layout:switch-to-buffer inbox)))

(test "M-x offers a thread's commands only in a thread"
  (check-equal? #t
    (for-all (lambda (c) (equal? (list mail/view:mode) (modes:command-modes c)))
             (list mail:next-message mail:previous-message mail:next-thread mail:previous-thread mail:toggle-form mail:show-raw mail:follow-link
                   mail:save-attachments mail:load-pictures mail:open-in-browser))))
