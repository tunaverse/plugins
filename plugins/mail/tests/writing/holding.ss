#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (mail) (mail store) (mail send) (mail sync) (mail compose)
        (mail-test maildir) (mail-test sending) (mail-test screens) (mail-test writing))

(mail-test/maildir:sample!)
(mail-test/writing:use-accounts!)
(options:set! mail/sync:command #f)

(advice-add! mail/send:submit
  (lambda (next . arguments)
    (mail-test/maildir:write-file! (mail-test/maildir:home "held") "")
    (test-runner:wait-until (lambda () (file-exists? (mail-test/maildir:home "refused"))))
    (apply next arguments)))

(test "the Tuna that holds the draft sends it"
  (mail:compose)
  (test-user:settle)
  (let ([b (mail-test/screens:shown)])
    (buffers:replace! b 1 (fx- (document:length (buffers:document b)) 1) "From: jay@example.org\nTo: dee@x.org\nSubject: Once\n\nOnce\n"))
  (mail-test/writing:press-until-closed! "C-c C-c")
  (mail-test/writing:wait-until-empty!)
  (check-equal? '() (mail-test/writing:folders)))
