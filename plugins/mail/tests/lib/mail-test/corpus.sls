#!tuna
(plugin (mail-test corpus))
(import (tables) (mail store) (mail-test maildir))

(define (make!)
  (mail-test/maildir:run! "rm" "-rf" (mail-test/maildir:mail-root))
  (mail-test/maildir:run! "python3" (string-append (path-parent (module-file '(mail-test corpus))) "/corpus.py") (mail-test/maildir:home "Mail" "work"))
  (mail-test/maildir:notmuch-config! '(other-email . "robin@work.example"))
  (mail-test/maildir:notmuch "new")
  (tables:set! mail/store:accounts "work"
    (mail/store:account [maildir "work"] [addresses "robin@work.example"] [folders [inbox "Inbox"] [spam "Spam"]])))
