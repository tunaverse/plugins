#!tuna
(import (tuna) (test-runner) (test-user) (options) (buffers) (document) (views) (ask) (mail) (mail store) (mail disk) (mail send) (mail sync) (mail compose)
        (mail-test maildir) (mail-test sending) (mail-test screens) (mail-test writing))

(mail-test/maildir:sample!)
(mail-test/writing:use-accounts!)
(options:set! mail/sync:command #f)

(define-values (act point)
  (apply values (get-datum (open-string-input-port (utf8->string (mail-test/maildir:read-file (mail-test/maildir:home "point")))))))

(define (at! name) (when (string=? name point) (mail-test/sending:kill-tuna!)))

;; What each act does is watched from here on, not the making of the draft.
(define (watch!)
  (advice-add! mail/send:submit
    (lambda (next . arguments)
      (at! "before it is queued")
      (let ([item (apply next arguments)]) (at! "once it is queued") item)))
  (advice-add! mail/store:insert!
    (lambda (next . arguments) (at! "before the copy is written") (let ([id (apply next arguments)]) (at! "once the copy is written") id)))
  (advice-add! mail/store:remove-from-folder! (lambda (next . arguments) (at! "before the copy in Drafts goes") (apply next arguments)))
  (advice-add! mail/send:delete-draft! (lambda (next draft) (at! "before the draft goes") (next draft)))
  (advice-add! mail/disk:delete-tree!
    (lambda (next path) (next path) (when (mail-test/maildir:contains? path "draft.tunamail") (at! "with its text deleted"))))
  (advice-add! mail/compose:%write-new!
    (lambda (next folder name bytes) (let ([written (next folder name bytes)]) (at! (if (string=? name "draft.tunamail") "once its text is written" "with a file written")) written))))

(define (write!)
  (mail:compose)
  (test-user:settle)
  (let ([b (mail-test/screens:shown)])
    (buffers:replace! b 1 (fx- (document:length (buffers:document b)) 1) "From: jay@example.org\nTo: dee@x.org\nSubject: Kept\n\nWords to keep\n")
    (mail-test/screens:press-until! "C-x C-s" (lambda () (not (buffers:modified? b))))))

(define drafted
  (string-append "From: jay@example.org\nTo: dee@x.org\nSubject: Kept\nMessage-ID: <begun@x.org>\nDate: Mon, 07 Dec 2026 09:00:00 +0000\n\nWords to keep\n"))

(options:set! ask:y-or-n-reader (lambda (question) #t))
(case act
  [(send)
   (write!)
   (watch!)
   (test-user:press! "C-c C-c")]
  [(put-away)
   (write!)
   (watch!)
   (test-user:press! "C-c C-p")]
  [(discard)
   (write!)
   (watch!)
   (test-user:press! "C-c C-k")]
  [(edit)
   (mail-test/maildir:add-message! "purelymail/Drafts" drafted "DS")
   (mail-test/maildir:notmuch "new")
   (watch!)
   (mail/compose:edit! (car (mail/store:messages '("begun@x.org"))))]
  [(forward)
   (watch!)
   (mail/compose:forward! (car (mail/store:messages '("m5@example.net"))))])
(test-runner:wait-until (lambda () #f))
