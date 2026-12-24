#!tuna
(import (tuna) (test-runner) (mail store) (mail accounts) (mail disk) (mail drives) (mail-test maildir) (mail-test sending) (mail-test kept))

(define point (utf8->string (mail-test/maildir:read-file (mail-test/maildir:home "point"))))

(define (at! name) (when (string=? name point) (mail-test/sending:kill-tuna!)))

(mail-test/kept:stub-mbsync!)
(mail-test/kept:add-accounts!)

(advice-add! mail/accounts:%run!
  (lambda (next program . arguments)
    (when (string=? program "sync") (at! "once the copy is written"))
    (when (and (string=? program "cp") (string=? point "with half of it copied"))
      (next "cp" "-pPR" (cadr arguments) (car (last-pair arguments)))
      (at! point))
    (apply next program arguments)))

(advice-add! mail/accounts:%settle-copy! (lambda (next . arguments) (apply next arguments) (at! "once the copy stands in its place")))
(advice-add! mail/accounts:%turn-to! (lambda (next to) (at! "before it turns to the new folder") (next to) (at! "once it has turned to the new folder")))

(advice-add! mail/disk:delete-tree!
  (lambda (next path)
    (when (string=? point "with half of the old mail deleted")
      (let ([folder (string-append path "/" (car mail-test/kept:addresses) "/INBOX/new")])
        (when (file-directory? folder)
          (for-each (lambda (name) (delete-file (string-append folder "/" name))) (list-head (directory-list folder) 5))
          (at! point))))
    (next path)))

(if (string=? point "with half of a removed account's mail deleted")
    (begin
      (advice-add! mail/disk:delete-tree!
        (lambda (next path)
          (let ([folder (string-append path "/" (car mail-test/kept:addresses) "/INBOX/new")])
            (when (file-directory? folder)
              (for-each (lambda (name) (delete-file (string-append folder "/" name))) (list-head (directory-list folder) 5))
              (at! point)))
          (next path)))
      (mail/accounts:remove! (car (mail/accounts:all)) #t))
    (begin
      (when (string=? (utf8->string (mail-test/maildir:read-file (mail-test/maildir:home "drive"))) "another")
        (override-set! mail/drives:same? (lambda (a b) #f)))
      (mail/accounts:move! mail-test/kept:new)))
