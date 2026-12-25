#!tuna
(import (tuna) (test) (test-runner) (tables) (sqlite) (activities store) (activities importing) (activities-test files))

(define write! activities-test/files:write!)
(define path activities-test/files:path)
(define recording activities-test/files:recording)
(define wait! activities-test/files:wait!)

(define (leg place) (recording (+ 1700000000 (* place 1000)) 100 'running place))

(define reads 0)

(define (register! version places)
  (tables:set! activities/store:formats "lst"
    (activities/store:file-format
      (lambda (bytes)
        (set! reads (+ reads 1))
        (when (eq? places 'broken) (error 'versions "the newer reader cannot"))
        (map leg places))
      version)))

(define (all) (list-sort (lambda (a b) (< (activities/store:activity-start a) (activities/store:activity-start b))) (activities/store:activities)))

(define (read-again!)
  (set! reads 0)
  (activities/importing:read-stale!)
  (wait!))

(define ids car)

(test "a format's higher number reads its files again, each activity keeping its id, name and deletion"
  (register! 1 '(1 3))
  (activities/store:import-file! (write! (path "tri.lst") "legs"))
  (let ([first (all)])
    (activities/store:rename! (cadr first) "Run off the bike")
    (let ([first-ids (map activities/store:activity-id first)])
      (register! 2 '(1 2 3))
      (read-again!)
      (check-equal? 1 reads)
      (let ([after (all)])
        (check-equal? 3 (length after))
        (check-equal? (car first-ids) (activities/store:activity-id (car after)))
        (check-equal? (cadr first-ids) (activities/store:activity-id (caddr after)))
        (check-equal? "Run off the bike" (activities/store:activity-name (caddr after))))
      (activities/store:delete! (car (all)))
      (register! 3 '(1 2 3))
      (read-again!)
      (check-equal? '(2 3) (map (lambda (a) (quotient (- (activities/store:activity-start a) 1700000000) 1000)) (all)))
      (check-equal? (cadr first-ids) (activities/store:activity-id (cadr (all)))))))

(test "a file that now fails keeps its activities, says why and is not read again"
  (register! 4 'broken)
  (read-again!)
  (check-equal? 1 reads)
  (check-equal? 1 (activities/importing:read-again-count))
  (check-equal? '(("tri.lst" unread)) (activities-test/files:statuses (activities/importing:results)))
  (check-equal? "the newer reader cannot" (activities/store:outcome-reason (cdr (car (activities/importing:results)))))
  (check-equal? 2 (length (all)))
  (read-again!)
  (check-equal? 0 reads))

(test "a format not loaded makes nothing stale"
  (register! 5 '(1 2 3))
  (tables:remove! activities/store:formats "lst")
  (let ([before (activities/importing:results)])
    (read-again!)
    (check-equal? 0 reads)
    (check-equal? before (activities/importing:results))))

(define (in-home home file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (database home) (string-append home "/.local/share/tuna/activities/activities.sqlite"))

(define (shape! home kept derived)
  (let ([db (sqlite-open (database home))])
    (sqlite-execute db "update shape set kept = ?, derived = ?" kept derived)
    (sqlite-close db)))

(test "derived tables of another shape are made again, and every file read again"
  (let ([home (path "reshaped")])
    (in-home home "versions/first.ss")
    (shape! home 1 0)
    (in-home home "versions/reshaped.ss")))

(test "kept tables of a higher number are refused"
  (let ([home (path "newer")])
    (in-home home "versions/first.ss")
    (shape! home 2 1)
    (in-home home "versions/newer.ss")))

(test "a kept file that is no longer what was imported is said to be damaged, and its activity kept"
  (tables:set! activities/store:formats "lst"
    (activities/store:file-format (lambda (bytes) (list (leg (if (equal? bytes (string->utf8 "\"other\"")) 9 1)))) 1))
  (activities/store:import-file! (write! (path "one.lst") "one"))
  (let* ([a (find (lambda (a) (equal? "one.lst" (activities/store:activity-file a))) (all))]
         [hash (activities/store:activity-hash a)])
    (write! (string-append (getenv "HOME") "/.local/share/tuna/activities/originals/" hash ".lst") "other")
    (tables:set! activities/store:formats "lst"
      (activities/store:file-format (lambda (bytes) (list (leg (if (equal? bytes (string->utf8 "\"other\"")) 9 1)))) 2))
    (read-again!)
    (let ([failed (filter (lambda (r) (equal? "one.lst" (car r))) (activities/importing:results))])
      (check-equal? '("the kept file is damaged") (map (lambda (r) (activities/store:outcome-reason (cdr r))) failed)))
    (check-equal? (activities/store:activity-start a)
      (activities/store:activity-start (activities/store:activity (activities/store:activity-id a))))))

(test "importing the file again mends its kept copy, which is read again"
  (let* ([a (find (lambda (a) (equal? "one.lst" (activities/store:activity-file a))) (all))]
         [kept (string-append (getenv "HOME") "/.local/share/tuna/activities/originals/" (activities/store:activity-hash a) ".lst")]
         [mended (lambda ()
                   (check-equal? 'known (activities/store:outcome-status (activities/store:import-file! (path "one.lst"))))
                   (check-equal? "\"one\"" (call-with-input-file kept get-string-all))
                   (read-again!)
                   (check-equal? 1 (activities/importing:read-again-count))
                   (check-equal? '() (activities/importing:results)))])
    (check-equal? "\"other\"" (call-with-input-file kept get-string-all))
    (mended)
    (delete-file kept)
    (mended)))
