#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (views) (options) (tables) (buffers) (layout) (keys) (commands)
        (echo-area) (undo) (mail) (mail store) (mail sync) (mail list) (mail-test maildir) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define now (time-second (current-time)))

(define (add! folder id subject age . more)
  (mail-test/maildir:add-message! folder (apply mail-test/screens:letter id id subject (- now age) more)))

(for-each (lambda (n) (add! "purelymail/INBOX" (format "a~a" n) (format "Act ~a" n) (* 60 n))) (iota 9))
(mail-test/maildir:notmuch "new")
(mail:mail)

(define (acts) (filter (lambda (line) (mail-test/maildir:contains? line " Act ")) (mail-test/screens:lines)))

(define (act n) (format "a~a Act ~a" n n))

(define (folders id) (mail-test/maildir:message-folders id))

(define (archived? . ns) (for-all (lambda (n) (equal? '("purelymail/Archive") (folders (format "a~a" n)))) ns))

(define (in-inbox? . ns) (for-all (lambda (n) (equal? '("purelymail/INBOX") (folders (format "a~a" n)))) ns))

(define (at-point) (mail-test/screens:line-at-point))

;; What a step does goes on after its key, so it is held here, as a slow
;; disk holds it.
(define (while-steps-wait! proc)
  (let ([held '()])
    (define (hold next ids)
      (suspend (lambda (resume) (set! held (append held (list resume)))))
      (next ids))
    (advice-add! mail/store:%stored hold)
    (proc (lambda ()
            (test-runner:wait-until (lambda () (pair? held)))
            (let ([resume (car held)]) (set! held (cdr held)) (resume void))))
    (advice-remove! mail/store:%stored hold)
    (for-each (lambda (resume) (resume void)) held)))

(define (settled!) (mail/list:refresh! (mail-test/screens:shown)) (test-user:settle))

(test "a archives the thread at point: its row leaves at once and point goes to the next"
  (mail-test/screens:goto! "Act 0")
  (while-steps-wait!
    (lambda (let-one!)
      (test-user:press! "a")
      (check-equal? (map act '(1 2 3 4 5 6 7 8)) (acts))
      (check-equal? (act 1) (at-point))
      (check (in-inbox? 0))
      (let-one!)
      (mail-test/screens:wait-until (lambda () (equal? "Archived 1 thread" (echo-area:current-message))))))
  (check (archived? 0))
  (settled!)
  (check-equal? (map act '(1 2 3 4 5 6 7 8)) (acts))
  (check-equal? (act 1) (at-point)))

(test "C-/ takes the last act back: the row returns and point goes to it"
  (mail-test/screens:goto! "Act 7")
  (mail-test/screens:press-until! "C-/" (lambda () (equal? (act 0) (at-point))))
  (check-equal? "Undid archive of 1 thread" (echo-area:current-message))
  (check-equal? (act 0) (car (acts)))
  (check (in-inbox? 0)))

(test "C-/ leaves point where it has been moved to since"
  (mail-test/screens:press-until-said! "a" "Archived 1 thread")
  (let ([held #f])
    (define (hold next) (let ([ids (next)]) (suspend (lambda (resume) (set! held resume))) ids))
    (advice-add! mail/store:undo hold)
    (test-user:press! "C-/")
    (test-runner:wait-until (lambda () held))
    (test-user:press! "n n")
    (advice-remove! mail/store:undo hold)
    (held void))
  (mail-test/screens:wait-until (lambda () (equal? (map act (iota 9)) (acts))))
  (settled!)
  (check-equal? (act 3) (at-point)))

(test "a pressed four times fast archives four threads, in order, and C-/ brings them back one by one"
  (mail-test/screens:goto! "Act 0")
  (while-steps-wait!
    (lambda (let-one!)
      (test-user:press! "a a a a")
      (check-equal? (map act '(4 5 6 7 8)) (acts))
      (check-equal? (act 4) (at-point))
      (let-one!)
      (mail-test/screens:wait-until (lambda () (archived? 0)))
      (check (in-inbox? 1 2 3))
      (settled!)
      (check-equal? (map act '(4 5 6 7 8)) (acts))))
  (mail-test/screens:wait-until (lambda () (archived? 0 1 2 3)))
  (mail-test/screens:press-until! "C-/" (lambda () (equal? (act 3) (at-point))))
  (test-user:press! "C-/ C-/ C-/")
  (mail-test/screens:wait-until (lambda () (equal? (act 0) (at-point))))
  (check-equal? (map act (iota 9)) (acts)))

(test "ESC and C-g do not stop an act"
  (mail-test/screens:goto! "Act 0")
  (while-steps-wait!
    (lambda (let-one!)
      (test-user:press! "a")
      (test-user:press! "ESC")
      (test-user:press! "a")
      (test-user:press! "C-g")))
  (mail-test/screens:wait-until (lambda () (archived? 0 1)))
  (settled!)
  (check-equal? (map act '(2 3 4 5 6 7 8)) (acts))
  (test-user:press! "C-/ C-/")
  (mail-test/screens:wait-until (lambda () (equal? (map act (iota 9)) (acts)))))

(test "a list read while an act waits its turn leaves the row out, another list opened meanwhile too, and new mail brings it back"
  (mail-test/screens:goto! "Act 5")
  (tables:set! mail/list:saved-searches "p" (mail/list:saved-search "purelymail inbox" "folder:purelymail/INBOX" #f))
  (while-steps-wait!
    (lambda (let-one!)
      (test-user:press! "a")
      (mail/store:changed)
      (settled!)
      (check-equal? #f (member (act 5) (acts)))
      (mail-test/screens:press-until-shown! "j p" "*mail: purelymail inbox*")
      (check-equal? #f (member (act 5) (acts)))
      (mail-test/screens:press-until-shown! "j a" "*mail: all mail*")
      (check (member (act 5) (acts)))
      (mail-test/screens:press-until-shown! "j i" "*mail: inbox*")
      (add! "purelymail/INBOX" "late" "Re: Act 5" -60 (cons "In-Reply-To" "<a5>"))
      (mail-test/maildir:notmuch "new")
      (mail/store:changed)
      (mail-test/screens:wait-until (lambda () (equal? "a5, late Act 5" (car (acts)))))))
  (mail-test/screens:wait-until (lambda () (archived? 5)))
  (settled!)
  (check-equal? "late, a5 Act 5" (car (acts)))
  (check-equal? '("purelymail/INBOX") (folders "late"))
  (check-equal? '("unread") (mail-test/maildir:message-tags "late"))
  (mail/store:undo)
  (delete-file (mail-test/maildir:file-in "purelymail/INBOX" "late") #t)
  (mail/store:index!)
  (mail-test/screens:wait-until (lambda () (equal? (map act (iota 9)) (acts)))))

(test "a reading that began before an act ended does not bring its row back"
  (mail-test/screens:goto! "Act 1")
  (let ([held #f])
    (define (hold next query limit hidden?)
      (let ([found (next query limit hidden?)])
        (unless held (suspend (lambda (resume) (set! held resume))))
        found))
    (advice-add! mail/store:search hold)
    (mail/store:changed)
    (test-runner:wait-until (lambda () held))
    (mail-test/screens:press-until-said! "a" "Archived 1 thread")
    (let ([shown '()])
      (define (note next . arguments) (apply next arguments) (set! shown (cons (acts) shown)))
      (advice-add! mail/list:%write! note)
      (held void)
      (settled!)
      (advice-remove! mail/list:%write! note)
      (check (pair? shown))
      (check-equal? #f (exists (lambda (lines) (member (act 1) lines)) shown)))
    (advice-remove! mail/store:search hold))
  (mail/store:undo)
  (settled!))

(test "an act that fails brings its row back and says why, and a later one still runs"
  (let ([junk (string-append (mail-test/maildir:mail-root) "/purelymail/Junk/cur")])
    (mail-test/maildir:run! "chmod" "555" junk)
    (mail-test/screens:goto! "Act 2")
    (while-steps-wait!
      (lambda (let-one!)
        (test-user:press! "!")
        (test-user:press! "a")
        (check-equal? (map act '(0 1 4 5 6 7 8)) (acts))
        (let-one!)
        (mail-test/screens:wait-until (lambda () (mail-test/maildir:contains? (or (echo-area:current-message) "") "Could not mark spam: ")))
        (check-equal? (map act '(0 1 2 4 5 6 7 8)) (acts))
        (check-equal? (act 4) (at-point))))
    (mail-test/screens:wait-until (lambda () (archived? 3)))
    (mail-test/maildir:run! "chmod" "755" junk))
  (check (in-inbox? 2))
  (mail-test/screens:press-until! "C-/" (lambda () (equal? (act 3) (at-point)))))

(test "an act whose program is gone brings its row back though the list cannot be read"
  (for-each (lambda (name) (buffers:kill! (buffers:find name))) '("*mail: purelymail inbox*" "*mail: all mail*"))
  (mail-test/screens:goto! "Act 2")
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (let ([reports (eval-test/caught-reports:awaited 1 (lambda () (test-user:press! "a")))])
    (check-equal? '("could not start no-such-notmuch") (map condition-message reports)))
  (mail-test/screens:wait-until (lambda () (equal? (map act (iota 9)) (acts))))
  (options:unset! mail/store:notmuch-program)
  (settled!))

(test "a key acts on every thread the region touches, not on the one it ends before, and the region ends"
  (mail-test/screens:goto! "Act 3")
  (test-user:press! "C-a C-SPC n n n")
  (mail-test/screens:press-until-said! "d" "Deleted 3 threads")
  (check-equal? (map act '(0 1 2 6 7 8)) (acts))
  (check-equal? (act 6) (at-point))
  (check-equal? '() (views:region-bounds (mail-test/screens:view)))
  (check-equal? '("purelymail/Trash") (folders "a4")))

(test "d deletes and C-u d in the trash brings back, there and in the inbox"
  (mail-test/screens:press-until-shown! "j t" "*mail: trash*")
  (check-equal? (map act '(3 4 5)) (acts))
  (mail-test/screens:goto! "Act 4")
  (while-steps-wait!
    (lambda (let-one!)
      (test-user:press! "C-u d")
      (check-equal? (map act '(3 5)) (acts))))
  (mail-test/screens:wait-until (lambda () (equal? "Moved 1 thread to the inbox" (echo-area:current-message))))
  (check (in-inbox? 4))
  (mail-test/screens:wait-until (lambda () (member (act 4) (mail-test/screens:lines-of (buffers:find "*mail: inbox*")))))
  (mail-test/screens:press-until-said! "a" "Nothing to archive")
  (check-equal? (map act '(3 5)) (acts))
  (test-user:press! "C-/ C-/")
  (mail-test/screens:wait-until (lambda () (in-inbox? 3 4 5)))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (mail-test/screens:wait-until (lambda () (equal? (map act (iota 9)) (acts)))))

(test "! marks spam, which leaves the inbox and comes back from the spam list, and C-u ! in the inbox says it is there"
  (mail-test/screens:goto! "Act 6")
  (mail-test/screens:press-until-said! "!" "Marked 1 thread spam")
  (check-equal? '("purelymail/Junk") (folders "a6"))
  (mail-test/screens:press-until-shown! "j !" "*mail: spam*")
  (mail-test/screens:goto! "Act 6")
  (mail-test/screens:press-until-said! "C-u !" "Moved 1 thread to the inbox")
  (check-equal? '() (acts))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*")
  (mail-test/screens:wait-until (lambda () (member (act 6) (acts))))
  (mail-test/screens:goto! "Act 6")
  (mail-test/screens:press-until-said! "C-u !" "Already in the inbox"))

(define (search! query)
  (test-user:press! "s")
  (test-user:type! query)
  (mail-test/screens:press-until-shown! "RET" (format "*mail: ~a*" query)))

(test "in a search, where an archived thread's row stays, a goes on to the next row, and C-u a brings back what has been archived"
  (search! "subject:act")
  (mail-test/screens:goto! "Act 0")
  (test-user:press! "a a")
  (check-equal? (act 2) (at-point))
  (mail-test/screens:wait-until (lambda () (archived? 0 1)))
  (check (in-inbox? 2))
  (check-equal? (map act (iota 9)) (acts))
  (mail-test/screens:goto! "Act 0")
  (test-user:press! "C-a C-SPC n n")
  (mail-test/screens:press-until-said! "C-u a" "Moved 2 threads to the inbox")
  (check (in-inbox? 0 1))
  (mail-test/screens:goto! "Act 8")
  (mail-test/screens:press-until-said! "d" "Deleted 1 thread")
  (check-equal? (map act (iota 8)) (acts))
  (mail-test/screens:press-until! "C-/" (lambda () (equal? (act 8) (at-point))))
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(define (mark part name) (test-user:element-attribute (mail-test/screens:row part) name))

(define (starred? part) (not (null? (filter (lambda (t) (string=? t "★")) (mail-test/screens:row-text part "mail-row-star")))))

(test "u takes the bold from the thread and puts it back, and * the star, leaving point"
  (mail-test/screens:goto! "Act 3")
  (mail-test/screens:press-until! "u" (lambda () (not (mark "Act 3" "data-unread"))))
  (check-equal? "Marked 1 thread read" (echo-area:current-message))
  (check-equal? (act 3) (at-point))
  (mail-test/screens:press-until! "u" (lambda () (mark "Act 3" "data-unread")))
  (check-equal? "Marked 1 thread unread" (echo-area:current-message))
  (mail-test/screens:press-until! "*" (lambda () (starred? "Act 3")))
  (check-equal? "Starred 1 thread" (echo-area:current-message))
  (mail-test/screens:press-until! "C-/" (lambda () (not (starred? "Act 3"))))
  (check-equal? "Undid star of 1 thread" (echo-area:current-message)))

(define (row-tags part) (mail-test/screens:row-text part "mail-row-tag"))

(test "+ and - ask for a tag, completing those there are, and act on the threads meant when the key was pressed"
  (mail/store:tag! '("a8") '("+receipts"))
  (mail-test/screens:goto! "Act 1")
  (test-user:press! "C-a C-SPC n n +")
  (test-user:type! "rec")
  (test-user:press! "TAB")
  (mail-test/screens:press-until! "RET" (lambda () (equal? '("receipts") (row-tags "Act 2"))))
  (check-equal? '("receipts") (row-tags "Act 1"))
  (check-equal? "Tagged 2 threads +receipts" (echo-area:current-message))
  (mail-test/screens:goto! "Act 1")
  (test-user:press! "-")
  (test-user:type! "receipts")
  (mail-test/screens:press-until! "RET" (lambda () (null? (row-tags "Act 1"))))
  (check-equal? "Untagged 1 thread -receipts" (echo-area:current-message))
  (check-equal? '("receipts") (row-tags "Act 2")))

(test "an undo from another mail screen takes the last change back, and with none left says so"
  (mail-test/screens:goto! "Act 0")
  (mail-test/screens:press-until-said! "a" "Archived 1 thread")
  (mail-test/screens:press-until-shown! "j u" "*mail: unread*")
  (mail-test/screens:press-until! "C-/" (lambda () (in-inbox? 0)))
  (let take-all-back () (unless (null? (mail/store:undo)) (take-all-back)))
  (mail-test/screens:press-until-said! "C-/" "No further mail undo information")
  (mail-test/screens:press-until-shown! "q" "*mail: inbox*"))

(test "on a line that is no thread, a key says so and acts on none"
  (let ([b (mail-test/screens:shown)] [before (acts)])
    (mail/list:set-lines! b (list (mail/list:line "One problem" void)))
    (mail-test/screens:goto! "One problem")
    (for-each
      (lambda (key) (check (mail-test/maildir:contains? (mail-test/screens:refused-by key) "No thread here")))
      '("a" "d" "!" "u"))
    (settled!)
    (check-equal? before (acts))
    (mail/list:set-lines! b '())))

(test "with no thread at point a key says so"
  (search! "id:nothing")
  (for-each
    (lambda (key) (check (mail-test/maildir:contains? (mail-test/screens:refused-by key) "No thread here")))
    '("a" "C-u d" "u" "+")))
