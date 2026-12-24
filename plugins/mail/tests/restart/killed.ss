#!tuna
(import (tuna) (test-runner) (tables) (options) (ask) (processes) (mail store) (mail send) (mail-test sending))

(options:set! ask:message-writer (lambda (text) (void)))
(tables:set! mail/store:accounts "personal-gmail"
  (mail/store:account [maildir "personal-gmail"] [addresses "me@gmail.com"] [preset gmail]))
(tables:set! mail/store:accounts "work-gmail"
  (mail/store:account [maildir "work-gmail"] [addresses "work@gmail.com"] [preset gmail]))

(define (submit account id from)
  (mail/send:submit (tables:ref mail/store:accounts account) (mail-test/sending:message id from "bob@example.org")))

(mail-test/sending:outcome (submit "work-gmail" "d0@gmail.com" "work@gmail.com"))
(submit "personal-gmail" "d1@gmail.com" "me@gmail.com")
(submit "personal-gmail" "d2@gmail.com" "me@gmail.com")
(test-runner:wait-until
  (lambda () (file-exists? (string-append (path-parent (getenv "HOME")) "/smtp-restart/session-0.held"))))
(processes:run "kill" (list "-KILL" (number->string (get-process-id))))
