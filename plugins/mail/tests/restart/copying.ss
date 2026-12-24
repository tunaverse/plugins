#!tuna
(import (tuna) (tables) (options) (ask) (processes) (mail store) (mail send) (mail-test maildir) (mail-test sending))

(options:set! ask:message-writer (lambda (text) (void)))
(mail-test/maildir:sample!)

(advice-add! mail/store:insert!
  (lambda (next . arguments)
    (processes:run "kill" (list "-KILL" (number->string (get-process-id))))))

(mail-test/sending:outcome
  (mail/send:submit (tables:ref mail/store:accounts "purelymail")
    (mail-test/sending:message "copy@example.org" "jay@example.org" "bob@example.org")))
