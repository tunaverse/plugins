#!tuna
(import (tuna) (test) (test-runner) (sqlite) (activities-test files) (activities-test made))

(define path activities-test/files:path)

(define (in-home home file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" errors)
    (check-equal? 0 status)))

;; Takes from a database what keeping shape 2 and derived shape 2 add, so that
;; it is as shape 1 made it, and writes into it what the user decided.
(define (make-shape-1! home)
  (let ([db (sqlite-open (string-append home "/.local/share/tuna/activities/activities.sqlite"))])
    (define (run . statements) (for-each (lambda (s) (sqlite-execute db s)) statements))
    (run "pragma foreign_keys = on")
    (run "drop table borrowed_series" "drop table lender" "drop table borrowed_figure" "drop table given" "drop table source"
         "drop index activity_workout" "drop index activity_others" "drop index activity_length" "drop index entry_deleted"
         "alter table activity drop column length" "alter table activity drop column workout" "alter table activity drop column main"
         "alter table entry drop column workout" "alter table entry drop column chosen" "alter table entry drop column start"
         "alter table entry drop column length" "alter table entry drop column sport"
         "update shape set kept = 1, derived = 1")
    (let ([entry (lambda (name) (format "(select e.id from entry e join original o on o.hash = e.original where o.name = '~a')" name))])
      (run (format "update entry set name = 'Mine', notes = 'on the computer' where id = ~a" (entry "c.lst"))
           (format "update entry set notes = 'on the watch' where id = ~a" (entry "d.lst"))
           (format "update entry set name = 'Alone' where id = ~a" (entry "a.lst"))
           (format "update entry set deleted = 1, name = 'Gone', notes = 'gone too' where id = ~a" (entry "e.lst"))
           (format "delete from activity where id = ~a" (entry "e.lst"))))
    (sqlite-close db)))

(test "a database of shape 1 is changed in place, keeping names, notes, numbers and deletions"
  (let ([home (path "old")])
    (unless (file-directory? home) (mkdir home))
    (in-home home "shape1/first.ss")
    (make-shape-1! home)
    (in-home home "shape1/upgraded.ss")))
