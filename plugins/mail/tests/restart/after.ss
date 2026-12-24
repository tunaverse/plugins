#!tuna
(import (tuna) (test) (tables) (mail-test maildir) (options) (hooks) (ask) (mail store) (mail send) (mail-test sending))

(define said '())
(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))
(tables:set! mail/store:accounts "personal-gmail"
  (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [preset gmail]))
(tables:set! mail/store:accounts "work-gmail"
  (mail/store:account [maildir "work-gmail"] [addresses "work@gmail.com"] [preset gmail]))

(define changes 0)
(hooks:add! mail/send:changed (lambda () (set! changes (fx+ changes 1))))

(define (holding id)
  (find (lambda (item) (mail-test/maildir:contains? (utf8->string (mail/send:item-bytes item)) (format "<~a>" id)))
        (mail/send:items)))

(define before (map mail/send:item-state (mail/send:items)))
(define ended (holding "d1@gmail.com"))
(define queued (holding "d2@gmail.com"))

(test "the outbox is as Tuna left it, the message being sent now unknown"
  (check-equal? '(failed unknown queued) before)
  (check-equal? "cannot connect to 127.0.0.1, port 1: Connection refused" (mail/send:item-error (holding "d0@gmail.com")))
  (check-equal? "Tuna ended while it was being sent" (mail/send:item-error ended)))

(test "the queued message goes out by itself; the unknown one is told once and stays"
  (check-equal? 'accepted (mail-test/sending:outcome queued))
  (check (fx> changes 0))
  (check-equal? 'unknown (mail/send:item-state ended))
  (check (member "Not known whether 1 message went out before Tuna ended; it is in the outbox" said))
  (check-equal? '(failed unknown) (map mail/send:item-state (mail/send:items))))
