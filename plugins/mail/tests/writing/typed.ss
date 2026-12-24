#!tuna
;; A test's home is in a temporary folder, whose files keep no log, and the
;; files of the last session open as soon as files loads.
(import (tuna) (options))
(import (echo-area) (undo-log))
(options:set! undo-log:keep-log? (lambda (path) #t))
(import (test) (test-runner) (test-user) (buffers) (modes) (layout) (files) (undo-log) (auto-mode) (mail) (mail store) (mail sync) (mail compose)
        (mail-test maildir) (mail-test screens) (mail-test writing))

(mail-test/writing:use-accounts!)
(options:set! mail/sync:command #f)

(define (draft) (find (lambda (b) (mail/compose:folder b)) (files:buffers)))

(test "the draft is open again as it was, in its mode and under its name, and its edits can be taken back"
  (test-runner:wait-until draft)
  (let ([b (draft)])
    (check-equal? "From: Jay B <jay@example.org>\nTo: dee\nnever saved\nCc: \nSubject: \n\n\n\n-- \nJay\n" (mail-test/screens:text-of b))
    (check (buffers:modified? b))
    (check-equal? (list mail/compose:mode "*draft: no subject*") (list (modes:major-mode b) (buffers:name b)))
    (layout:switch-to-buffer b)
    (test-user:settle)
    (mail-test/screens:press-until! "C-/" (lambda () (not (mail-test/maildir:contains? (mail-test/writing:text) "never saved"))))
    (mail-test/writing:press-until-closed! "C-x k RET")
    (check-equal? 1 (length (mail/compose:drafts)))))
