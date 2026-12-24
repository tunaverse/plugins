#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (ask) (mail store) (mail send) (mail-test sending))

(options:set! ask:message-writer (lambda (text) (void)))
(tables:set! mail/store:accounts "personal-gmail"
  (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [preset gmail]))

(define (submit id draft)
  (mail/send:submit (tables:ref mail/store:accounts "personal-gmail") (mail-test/sending:message id "me@gmail.com" "bob@example.org")
    "me@gmail.com" '("bob@example.org") #f (mail-test/sending:make-draft! draft)))

(define t1 (submit "t1@gmail.com" "t1"))
(define t2 (submit "t2@gmail.com" "t2"))

(test "the first Tuna sends its first message, and finds its second sent by the other"
  (check-equal? 'accepted (mail-test/sending:outcome t1))
  (test-runner:wait-until (lambda () (not (memq t2 (mail/send:items)))))
  (check-equal? 'queued (mail/send:item-state t2))
  (check-equal? '(#f #f) (map (lambda (name) (mail/send:draft-item (mail-test/sending:draft-path name))) '("t1" "t2"))))
