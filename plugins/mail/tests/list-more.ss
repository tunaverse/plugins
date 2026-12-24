#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (views) (options) (buffers)
        (mail) (mail store) (mail sync) (mail list) (mail-test maildir) (mail-test screens))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define (thread n) (format "S~3,'0d Thread ~3,'0d" n n))

(for-each
  (lambda (n)
    (mail-test/maildir:add-message! "purelymail/Lists"
      (mail-test/screens:letter (format "s~3,'0d" n) (format "S~3,'0d" n) (format "Thread ~3,'0d" n) (- 1700000000 (* n 3600)))))
  (iota 60))
(mail-test/maildir:notmuch "new")

(define list-of-sixty (mail/list:saved-search "sixty" "folder:purelymail/Lists" #f))

(define (show!) (mail/list:show! "sixty" "folder:purelymail/Lists" #f))

(define (line n) (list-ref (mail-test/screens:lines) n))

(test "a list longer than mail/list:limit ends with a line that shows as many more"
  (options:set! mail/list:limit 25)
  (show!)
  (check-equal? 26 (length (mail-test/screens:lines)))
  (check-equal? (thread 24) (line 24))
  (check-equal? "25 threads shown. Show 25 more" (line 25)))

(test "RET on that line shows them, with point on the first of them"
  (mail-test/screens:goto! "Show 25")
  (mail-test/screens:press-until! "RET" (lambda () (fx= 51 (length (mail-test/screens:lines)))))
  (check-equal? (thread 25) (mail-test/screens:line-at-point))
  (check-equal? "50 threads shown. Show 25 more" (line 50)))

(test "a click on it shows the rest, and with no more to show the line goes"
  (test-user:press! "M->")
  (test-user:click! (mail-test/screens:view) (mail-test/screens:position-of (mail-test/screens:shown) "Show 25"))
  (mail-test/screens:wait-until (lambda () (fx= 60 (length (mail-test/screens:lines)))))
  (check-equal? (thread 50) (mail-test/screens:line-at-point))
  (check-equal? (thread 59) (line 59)))

(test "a list keeps how many it shows when it is refreshed, and a list closed and shown again starts from the limit"
  (mail-test/screens:press-until! "g" (lambda () (not (mail/sync:running?))))
  (mail/list:refresh! (mail-test/screens:shown))
  (check-equal? 60 (length (mail-test/screens:lines)))
  (check (eq? (mail-test/screens:shown) (mail/list:open-buffer list-of-sixty)))
  (buffers:kill! (mail-test/screens:shown))
  (check-equal? #f (mail/list:open-buffer list-of-sixty))
  (show!)
  (check-equal? 26 (length (mail-test/screens:lines))))

(test "a list as long as its limit has no line for more"
  (buffers:kill! (mail-test/screens:shown))
  (options:set! mail/list:limit 60)
  (show!)
  (check-equal? 60 (length (mail-test/screens:lines))))

(test "when more cannot be read the list says why and keeps what it had"
  (buffers:kill! (mail-test/screens:shown))
  (options:set! mail/list:limit 25)
  (show!)
  (mail-test/screens:goto! "Show 25")
  (options:set! mail/store:notmuch-program "no-such-notmuch")
  (check (mail-test/maildir:contains? (mail-test/screens:refused-by "RET") "could not start no-such-notmuch"))
  (options:unset! mail/store:notmuch-program)
  (check-equal? "25 threads shown. Show 25 more" (line 25))
  (mail-test/screens:press-until! "RET" (lambda () (fx= 51 (length (mail-test/screens:lines))))))

(test "a list whose rows are all being deleted does not say that it is empty, and point on its last line stays there when they come back"
  (buffers:kill! (mail-test/screens:shown))
  (show!)
  (mail-test/screens:goto! "Show 25")
  (let ([taking (mail/list:take-out! (map (lambda (n) (format "s~3,'0d" n)) (iota 25)) (mail/store:role trash))])
    (check-equal? '("25 threads shown. Show 25 more") (mail-test/screens:lines))
    (mail/list:put-back! taking)
    (check-equal? 26 (length (mail-test/screens:lines)))
    (check-equal? "25 threads shown. Show 25 more" (mail-test/screens:line-at-point))))

(test "C-g while more is read shows no more"
  (buffers:kill! (mail-test/screens:shown))
  (show!)
  (mail-test/screens:goto! "Show 25")
  (let ([held #f])
    (define (hold next query limit hidden?)
      (suspend (lambda (resume) (set! held resume)))
      (next query limit hidden?))
    (advice-add! mail/store:search hold)
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () held))
    (test-user:press! "C-g")
    (advice-remove! mail/store:search hold)
    (held void))
  (mail/list:refresh! (mail-test/screens:shown))
  (check-equal? 26 (length (mail-test/screens:lines)))
  (check-equal? "25 threads shown. Show 25 more" (line 25)))

(test "a list stops at 5,000 threads, where its last line says to search"
  (let ([text (lambda (shown step)
                (options:set! mail/list:limit step)
                (eval-in-module `(%more-text (%make-list "x" "*" #f ,shown '() '() '() #t '() #f #f)) '(mail list)))])
    (check-equal? '("500 threads shown. Show 500 more" "4,800 threads shown. Show 200 more" "5,000 threads shown. Search to find older ones")
      (list (text 500 500) (text 4800 500) (text 5000 500))))
  (check-equal? #f (guard (c [#t #f]) (options:set! mail/list:limit 5001) #t)))
