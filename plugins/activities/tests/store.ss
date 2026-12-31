#!tuna
(import (tuna) (test) (test-runner) (tables) (hooks) (activities store) (activities importing) (activities-test files))

(define register! activities-test/files:register!)
(define write! activities-test/files:write!)
(define path activities-test/files:path)
(define recording activities-test/files:recording)
(define folder! activities-test/files:folder!)
(define import-folder! activities-test/files:import-folder!)
(define statuses activities-test/files:statuses)

(register! 1)

(define changes 0)
(define changed '())
(hooks:add! activities/store:changed (lambda (ids) (set! changes (+ changes 1)) (set! changed (append changed ids))))

(define (gzip! from to)
  (let ([bytes (call-with-port (open-file-input-port from) get-bytevector-all)])
    (parameterize ([compress-format 'gzip])
      (call-with-port (open-file-output-port to (file-options no-fail compressed))
        (lambda (p) (put-bytevector p bytes))))
    to))

(define (import! path) (activities/store:import-file! path))

(define (names activities) (map activities/store:activity-file activities))

(define (day n) (+ 1700000000 (* n 100000)))

(define one (write! (path "one.lst") (list (recording (day 0) 600))))

(test "a file is added once, plain or gzipped, and kept with its activity"
  (let ([first (import! one)])
    (check-equal? 'added (activities/store:outcome-status first))
    (let ([a (car (activities/store:outcome-activities first))])
      (check-equal? (list 'running (day 0) "one.lst" "lst" 1800. 600.)
        (list (activities/store:activity-sport a) (activities/store:activity-start a) (activities/store:activity-file a)
              (activities/store:activity-format a) (activities/store:figure a 'distance)
              (activities/store:figure a 'elapsed-time)))
      (check (file-exists? (string-append (getenv "HOME") "/.local/share/tuna/activities/originals/"
                             (activities/store:activity-hash a) ".lst")))))
  (check-equal? 'known (activities/store:outcome-status (import! one)))
  (let ([again (import! (gzip! one (path "packed.lst.gz")))])
    (check-equal? 'known (activities/store:outcome-status again))
    (check-equal? '("one.lst") (names (activities/store:outcome-activities again))))
  (check-equal? 1 (length (activities/store:activities)))
  (test-runner:wait-until (lambda () (> changes 0))))

(test "samples come as flvectors, those named or all"
  (let ([a (car (activities/store:activities))])
    (check-equal? '(speed time) (map car (activities/store:samples a 'speed 'time 'nothing)))
    (check-equal? '(distance speed stretch time) (map car (activities/store:samples a)))
    (check-equal? 60. (flvector-ref (cdr (car (activities/store:samples a 'time))) 6))))

(test "laps come with their figures"
  (let* ([outcome (import! (write! (path "laps.lst")
                             (list (cons '(laps ((start . 0)) ((start . 100))) (recording (day 1) 200)))))]
         [laps (activities/store:laps (car (activities/store:outcome-activities outcome)))])
    (check-equal? '(0. 100.) (map (lambda (l) (cdr (assq 'start l))) laps))
    (check-equal? '(100. 100.) (map (lambda (l) (cdr (assq 'elapsed-time l))) laps))
    (check-equal? '(300. 300.) (map (lambda (l) (cdr (assq 'distance l))) laps))))

(test "a file whose reading fails is not kept, and says why"
  (let ([bad (import! (write! (path "bad.lst") 'broken))])
    (check-equal? '(unread "cannot make this out") (list (activities/store:outcome-status bad) (activities/store:outcome-reason bad))))
  (check-equal? "no such file" (activities/store:outcome-reason (import! (path "gone.lst"))))
  (check-equal? "no format reads it" (activities/store:outcome-reason (import! (write! (path "a.xyz") '()))))
  (check-equal? 'unread (activities/store:outcome-status (import! (write! (path "n.lst") '((sport . running))))))
  (call-with-port (open-file-output-port (path "cut.lst.gz") (file-options no-fail))
    (lambda (p)
      (let ([whole (call-with-port (open-file-input-port (gzip! one (path "w.gz"))) get-bytevector-all)])
        (put-bytevector p whole 0 (div (bytevector-length whole) 2)))))
  (check-equal? 'unread (activities/store:outcome-status (import! (path "cut.lst.gz"))))
  ;; The CRC32 stands eight bytes from a gzip file's end.
  (let ([bytes (call-with-port (open-file-input-port (path "w.gz")) get-bytevector-all)])
    (bytevector-u8-set! bytes (- (bytevector-length bytes) 8) (mod (+ 1 (bytevector-u8-ref bytes (- (bytevector-length bytes) 8))) 256))
    (call-with-port (open-file-output-port (path "crc.lst.gz") (file-options no-fail))
      (lambda (p) (put-bytevector p bytes))))
  (check-equal? "reading it failed, as damaged gzip does" (activities/store:outcome-reason (import! (path "crc.lst.gz"))))
  (check-equal? 2 (length (activities/store:activities))))

(test "a file past 256 MB is refused unread"
  (parameterize ([compress-format 'gzip])
    (call-with-port (open-file-output-port (path "huge.lst.gz") (file-options no-fail compressed))
      (lambda (p)
        (let ([zeros (make-bytevector (* 1024 1024) 32)])
          (do ([i 0 (+ i 1)]) ((= i 257)) (put-bytevector p zeros))))))
  (let ([o (import! (path "huge.lst.gz"))])
    (check-equal? '(unread "larger than 256 MB") (list (activities/store:outcome-status o) (activities/store:outcome-reason o)))))

(test "activities sharing half the shorter overlap, and less does not"
  (define (overlaps start length) (activities/store:outcome-overlaps (import! (write! (path (format "o~a.lst" start)) (list (recording start length))))))
  (check-equal? '() (overlaps (day 10) 1000))
  ;; 49% of the shorter, 100 s long
  (check-equal? '() (names (overlaps (- (day 10) 51) 100)))
  (check-equal? (list (format "o~a.lst" (day 10))) (names (overlaps (+ (day 10) 950) 100)))
  (check-equal? (list (format "o~a.lst" (day 10))) (names (activities/store:overlapping (car (activities/store:activities (+ (day 10) 950) (+ (day 10) 951))))))
  (check-equal? '() (names (overlaps (+ (day 10) 1001) 100))))

(test "activities are listed newest first, those of a range of seconds"
  (check-equal? (list (day 10)) (map activities/store:activity-start (activities/store:activities (day 10) (+ (day 10) 1))))
  (let ([starts (map activities/store:activity-start (activities/store:activities))])
    (check-equal? (list-sort > starts) starts)))

(define (find-file name) (find (lambda (a) (equal? name (activities/store:activity-file a))) (activities/store:activities)))

(test "a name and notes of the user's own stand over the file's, and #f takes them back"
  (let* ([o (import! (write! (path "named.lst") (list (cons '(name . "Theirs") (recording (day 20) 100)))))]
         [a (car (activities/store:outcome-activities o))])
    (check-equal? "Theirs" (activities/store:activity-name a))
    (activities/store:rename! a "Mine")
    (activities/store:set-notes! a "hot")
    (let ([b (activities/store:activity (activities/store:activity-id a))])
      (check-equal? '("Mine" "hot") (list (activities/store:activity-name b) (activities/store:activity-notes b))))
    (activities/store:rename! a #f)
    (check-equal? "Theirs" (activities/store:activity-name (activities/store:activity (activities/store:activity-id a))))))

(test "a deleted activity goes, its file stays; a folder leaves it deleted and naming the file brings it back"
  (let* ([a (find-file "named.lst")]
         [original (string-append (getenv "HOME") "/.local/share/tuna/activities/originals/"
                     (activities/store:activity-hash a) ".lst")]
         [folder (folder! "again" '())]
         [copy (string-append folder "/copy.lst")])
    (activities/store:set-notes! a "keep me")
    (activities/store:delete! a)
    (check-equal? #f (activities/store:activity (activities/store:activity-id a)))
    (check (file-exists? original))
    (write! copy (list (cons '(name . "Theirs") (recording (day 20) 100))))
    (check-equal? '(("copy.lst" deleted)) (statuses (import-folder! folder)))
    (check-equal? #f (find-file "named.lst"))
    (let ([back (import! (path "named.lst"))])
      (check-equal? 'added (activities/store:outcome-status back))
      (let ([b (car (activities/store:outcome-activities back))])
        (check-equal? (list (activities/store:activity-id a) "keep me")
          (list (activities/store:activity-id b) (activities/store:activity-notes b)))))))

(test "naming a file brings back a deleted activity of several"
  (let* ([file (write! (path "legs.lst") (list (recording (day 30) 100 'running 1) (recording (+ (day 30) 500) 100 'cycling 2)))]
         [legs (activities/store:outcome-activities (import! file))])
    (check-equal? '(1 2) (map activities/store:activity-place legs))
    (activities/store:delete! (car legs))
    (let ([back (import! file)])
      (check-equal? 'added (activities/store:outcome-status back))
      (check-equal? (map activities/store:activity-id legs)
        (map activities/store:activity-id (activities/store:outcome-activities back))))))

(define (raising thunk)
  (tables:set! activities/store:formats "raw" (activities/store:file-format (lambda (bytes) (thunk)) 1))
  (let ([o (import! (write! (path "a.raw") 'x))])
    (list (activities/store:outcome-status o) (string? (activities/store:outcome-reason o)))))

(define two-places "~a and ~a")

(test "whatever a reader raises, the file is unread and says why in words"
  (define circle (list 'a))
  (set-cdr! circle circle)
  (for-each (lambda (thunk) (check-equal? '(unread #t) (raising thunk)))
    (list (lambda () (error 'r "bad" circle))
          (lambda () (raise circle))
          (lambda () (raise (condition (make-message-condition 5))))
          (lambda () (errorf 'r two-places 1)))))

(test "a change says which activities changed"
  (let* ([path (write! (path "told.lst") (list (recording (day 40) 600)))]
         [a (car (activities/store:outcome-activities (import! path)))]
         [id (activities/store:activity-id a)]
         [told (lambda (change!)
                 (test-runner:wait-until (lambda () (memv id changed)))
                 (set! changed '())
                 (change!)
                 (test-runner:wait-until (lambda () (pair? changed)))
                 changed)])
    (check-equal? (list id) (told (lambda () (activities/store:rename! a "Named"))))
    (check-equal? (list id) (told (lambda () (activities/store:set-notes! a "noted"))))
    (check-equal? (list id) (told (lambda () (activities/store:delete! a))))))
