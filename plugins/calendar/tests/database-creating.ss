#!tuna
(import (tuna) (test) (test-runner) (sqlite) (timers) (only (store) lock-file! unlock! lock-mode) (calendar store))

(define folder (string-append (getenv "HOME") "/.local/share/tuna/calendar"))

;; As a second Tuna finds a database while the first is still making it:
;; locked, and with nothing in it yet.
(test "a Tuna waits while another makes the database, and then reads it"
  (for-each (lambda (f) (unless (file-directory? f) (mkdir f)))
    (list (string-append (getenv "HOME") "/.local") (string-append (getenv "HOME") "/.local/share")
      (string-append (getenv "HOME") "/.local/share/tuna") folder))
  (let ([lock (lock-file! (string-append folder "/sync.lock") (lock-mode exclusive))]
        [db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write create))])
    (sqlite-execute db "begin immediate")
    (let ([opening (spawn-task (lambda (restore) (calendar/store:open!) (map calendar/store:calendar-name (calendar/store:calendars))))])
      (timers:sleep 0.3)
      (sqlite-execute db "rollback")
      (sqlite-close db)
      (unlock! lock)
      (let-values ([(how names) (join-task opening)])
        (check-equal? (list 'returned '(("On this computer"))) (list how names))))))
