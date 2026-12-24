#!tuna
(plugin (mail-test writing))
(import (tables) (buffers) (views) (layout) (files) (test-runner) (test-user) (minibuffer) (buffer-picker) (mail) (mail store) (mail send) (mail compose)
        (mail-test maildir) (mail-test sending) (mail-test screens))

;; Under names of their own, since a table keeps the place of one it had.
(define (use-accounts!)
  (for-each (lambda (e) (tables:remove! mail/store:accounts (car e))) (tables:entries mail/store:accounts))
  (tables:set! mail/store:accounts "work"
    (mail/store:account [maildir "purelymail"] [addresses "jay@example.org" "hello@example.org"] [signature "Jay"]))
  (tables:set! mail/store:accounts "own"
    (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [from-name "Jay \"JB\" B."] [preset gmail])))

(define (use-server! name . modes)
  (let ([server (apply mail-test/sending:start! name modes)])
    (mail-test/sending:write-msmtprc!
      (map (lambda (name address) (list name address (mail-test/sending:port server))) '("work" "hello" "gmail") '("jay@example.org" "hello@example.org" "me@gmail.com")))
    server))

(define (draft-shown?)
  (let ([b (mail-test/screens:shown)]) (and b (mail/compose:folder b) #t)))

(define (press-until-draft! keys)
  (let ([before (mail-test/screens:shown)])
    (mail-test/screens:press-until! keys (lambda () (and (draft-shown?) (not (eq? before (mail-test/screens:shown))))))))

(define (press-until-closed! keys) (mail-test/screens:press-until! keys (lambda () (not (draft-shown?)))))

(define (folder) (mail/compose:folder (mail-test/screens:shown)))

(define (text) (mail-test/screens:text-of (mail-test/screens:shown)))

(define (file-text folder) (utf8->string (mail-test/maildir:read-file (string-append folder "/draft.tunamail"))))

(define (folders) (if (file-directory? mail/send:drafts-folder) (list-sort string<? (directory-list mail/send:drafts-folder)) '()))

(define (asked) (let ([p (minibuffer:current-prompt)]) (and p (minibuffer:prompt-question p))))

(define (press-until-asked! keys question) (mail-test/screens:press-until! keys (lambda () (equal? (string-append question "(y or n) ") (asked)))))

(define (replace! part text)
  (let* ([b (mail-test/screens:shown)] [at (mail-test/screens:position-of b part)])
    (buffers:replace! b at (fx+ at (string-length part)) text)
    (test-user:settle)))

(define (sent-with? server n part) (mail-test/maildir:contains? (mail-test/sending:data server n) part))

(define (wait-until-empty!) (mail-test/screens:wait-until (lambda () (null? (mail/send:items)))))
