#!tuna
(import (tuna) (test) (tables) (options) (ask) (mail store) (mail send) (mail-test maildir) (mail-test sending))

(define said '())
(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))
(tables:set! mail/store:accounts "personal-gmail"
  (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [preset gmail]))

(define (holding id)
  (find (lambda (item) (mail-test/maildir:contains? (utf8->string (mail/send:item-bytes item)) (format "<~a>" id)))
        (mail/send:items)))

(define before (map (lambda (item) (list (mail/send:item-state item) (mail/send:item-error item))) (mail/send:items)))
(define t1 (holding "t1@gmail.com"))
(define t2 (holding "t2@gmail.com"))

(test "the second Tuna leaves the message the first sends alone, and sends the one waiting"
  (check-equal? '((submitting #f) (queued #f)) before)
  (check-equal? 'accepted (mail-test/sending:outcome t2))
  (check-equal? (list t1) (mail/send:items))
  (check-equal? 'submitting (mail/send:item-state t1))
  (check-equal? 'submitting (mail/send:item-state (mail/send:draft-item (mail-test/sending:draft-path "t1"))))
  (check-equal? '(#t #f) (map (lambda (name) (file-exists? (mail-test/sending:draft-path name))) '("t1" "t2")))
  (check-equal? '("Sending mail…" "Mail sent") (reverse said)))
