#!tuna
(plugin (mail-test two-clearing))
(import (test) (test-runner) (mail store) (mail-test maildir))

(define ids (map (lambda (n) (format "both~a@x" n)) (iota 40)))

(define (%meet! name other)
  (mail-test/maildir:write-file! (mail-test/maildir:home name) "")
  (test-runner:wait-until (lambda () (file-exists? (mail-test/maildir:home other)))))

(define (%check-in-one-of folders)
  (check-equal? '()
    (filter (lambda (found) (not (and (fx= 1 (length found)) (member (car found) folders)))) (map mail-test/maildir:message-folders ids)))
  (check-equal? '() (filter (lambda (text) (mail-test/maildir:contains? text "Could not")) (mail-test/maildir:said))))

(define (run! name other act)
  (define (meet! step) (%meet! (string-append name step) (string-append other step)))
  (mail-test/maildir:use-accounts!)
  (mail-test/maildir:hear!)
  (meet! ".ready")
  (for-each (lambda (id) (act (list id) "1 thread")) ids)
  (meet! ".moved")
  (mail/store:index!)
  (test (string-append name ": each message is in one of the two folders")
    (%check-in-one-of '("purelymail/Archive" "purelymail/Trash")))
  (meet! ".seen")
  (let undo-all () (unless (null? (mail/store:undo)) (undo-all)))
  (meet! ".undone")
  (mail/store:index!)
  ;; One archived here and deleted there before both undid it is back in
  ;; the archive, where the deletion found it.
  (test (string-append name ": each message is back where the last move that still stood found it")
    (%check-in-one-of '("purelymail/INBOX" "purelymail/Archive")))
  (meet! ".checked"))
