#!tuna
(import (tuna) (test) (sqlite) (calendar store) (calendar-test events))

(define folder (string-append (getenv "HOME") "/.local/share/tuna/calendar"))

(define (file-bytes path) (call-with-port (open-file-input-port path) get-bytevector-all))

(test "a database with another number is refused with its path, and left as it is"
  (for-each (lambda (f) (unless (file-directory? f) (mkdir f)))
    (list (string-append (getenv "HOME") "/.local") (string-append (getenv "HOME") "/.local/share")
      (string-append (getenv "HOME") "/.local/share/tuna") folder))
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write create))])
    (sqlite-execute db "create table other (x)")
    (sqlite-execute db "pragma user_version = 7")
    (sqlite-close db))
  (let ([before (file-bytes (calendar/store:database-path))])
    (check-raises (lambda (c) (string=? (format "~a is not a calendar database this Tuna reads (its number is 7); it is left as it is"
                                          (calendar/store:database-path))
                                (calendar-test/events:reason c)))
      (calendar/store:open!))
    (check-equal? before (file-bytes (calendar/store:database-path)))))
