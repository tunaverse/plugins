#!tuna
(import (tuna) (test) (test-runner) (processes) (plugins) (buffers) (document)
        (activities store) (activities-fit) (activities-gpx) (echo-area) (keys)
        (activities-garmin) (activities-garmin sync) (activities-garmin ledger)
        (activities-garmin-test server))

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define server (activities-garmin-test/server:start! "--workouts" "0"))
(define other (activities-garmin-test/server:start! "--workouts" "0"))
(define key activities-garmin-test/server:key)
(define control! (lambda (action . pairs) (apply activities-garmin-test/server:control! server action pairs)))
(define (requests) (activities-garmin-test/server:requests server))
(define (clear-log!) (control! "clear-log"))

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (requests-of part) (filter (lambda (line) (contains? line part)) (requests)))
(define (downloads) (requests-of "/download-service/"))
(define (downloads-of id) (requests-of (format "/files/activity/~a " id)))

(define (settle!) (activities-garmin/sync:wait!))
(define (check!) (activities-garmin/sync:check!) (settle!))
(define (go!) (activities-garmin/sync:run! 'now) (settle!))

(define (status name) (cdr (assq name (activities-garmin/sync:status))))

(define (add! . pairs) (string->number (apply control! "add" pairs)))
(define (change! id . pairs) (apply control! "change" (cons "id" id) pairs))

;; Each made-up workout a test adds has a time of its own.
(define next-day 0)
(define (a-time)
  (set! next-day (+ next-day 1))
  (- (time-second (current-time 'time-utc)) (* 86400 (+ 200 (* 2 next-day)))))

(define (all) (activities/store:activities))

(define (named title)
  (find (lambda (a) (equal? title (activities/store:activity-name a))) (all)))

(define (given a) (activities/store:recording-given (car (activities/store:recordings a))))

(define (messages)
  (let* ([b (buffers:find "*Messages*")] [doc (buffers:document b)])
    (document:text doc 0 (document:length doc))))

(define (times-said message)
  (let ([text (messages)] [n (string-length message)])
    (let loop ([from 0] [count 0])
      (cond [(> (+ from n) (string-length text)) count]
            [(string=? message (substring text from (+ from n))) (loop (+ from n) (+ count 1))]
            [else (loop (+ from 1) count)]))))

(define (counts)
  (map status '(listed held deleted failed wanted)))

(define (counts-add-up)
  (let ([c (counts)])
    (check-equal? (car c) (apply + (cdr c)))))

(define (fault! on . pairs) (apply control! "fault" (cons "on" on) pairs))

(options:set! activities-garmin/sync:host (activities-garmin-test/server:host server))

(test "a key Garmin refuses is not kept"
  (control! "reset" '("count" . 0))
  (let-values ([(kind text) (activities-garmin/sync:try-key! "wrong-key-000000000")])
    (check-equal? 'refused kind))
  (check-equal? #f (status 'key)))

(test "the first history comes over several pages, newest first, with Garmin's figures"
  (control! "reset" '("count" . 40))
  (control! "cap" '("value" . 15))
  (clear-log!)
  (let-values ([(kind text) (activities-garmin/sync:try-key! key)])
    (check-equal? 'accepted kind))
  (settle!)
  (check-equal? '(40 40 0 0 0) (counts))
  (check-equal? 40 (length (all)))
  (check-equal? #t (> (length (requests-of "search/activities")) 2))
  (let ([ids (map (lambda (line) (string->number (substring line (+ 4 (string-length "/download-service/files/activity/"))
                                                           (- (string-length line) (string-length " Bearer")))))
               (downloads))])
    (check-equal? (map (lambda (i) (+ 1000 i)) (iota 40)) ids))
  (let ([ride (named "Evening ride 1001")])
    (check-equal? "Garmin Connect" (cdr (assq 'giver (given ride))))
    (let ([figures (cdr (assq 'figures (given ride)))])
      (check-equal? "3.2" (cdr (assoc "Aerobic training effect" figures)))
      (check-equal? "0.82" (cdr (assoc "Intensity factor" figures)))
      (check-equal? "51 mL/kg/min" (cdr (assoc "VO2 max" figures)))
      (check-equal? #f (assoc "numberOfActivityLikes" figures)))))

(test "a check asks only for what is new, and a new workout arrives"
  (clear-log!)
  (let ([id (add! '("title" . "Fresh") (cons "start" (- (time-second (current-time 'time-utc)) 20000)))])
    (check!)
    (check-equal? (list (format "GET /download-service/files/activity/~a Bearer" id)) (downloads))
    (check-equal? #t (and (named "Fresh") #t))
    (check-equal? '(41 41 0 0 0) (counts))))

(test "a new workout arrives by the timer, with nothing asked and no page open"
  (options:set! activities-garmin/sync:interval 1)
  (let ([id (add! '("title" . "On its own") (cons "start" (- (time-second (current-time 'time-utc)) 40000)))])
    (test-runner:wait-until (lambda () (named "On its own")) (lambda () (format "~s" (counts))))
    (options:set! activities-garmin/sync:interval 900)
    (settle!)
    (check-equal? '(42 42 0 0 0) (counts))))

(test "a title changed on Garmin changes here, without fetching anything, unless the user named the workout"
  (let* ([id 1002] [a (named "Hill walk 1002")])
    (change! id '("title" . "A better title") '("description" . "Windy."))
    (clear-log!)
    (check!)
    (let ([now (activities/store:activity (activities/store:activity-id a))])
      (check-equal? "A better title" (activities/store:activity-name now))
      (check-equal? "Windy." (cdr (assq 'description (given now)))))
    (check-equal? '() (downloads))
    (activities/store:rename! (activities/store:activity (activities/store:activity-id a)) "Mine")
    (change! id '("title" . "Another"))
    (check!)
    (check-equal? "Mine" (activities/store:activity-name (activities/store:activity (activities/store:activity-id a))))))

(test "each part of a multisport workout gets the title, and none the figures of the whole"
  (let ([id (add! '("title" . "Triathlon") '("type" . "multi_sport") (cons "start" (a-time))
                  '("legs" . #(#("running" 1200 4000) #("cycling" 3600 30000))))])
    (check!)
    (let ([parts (filter (lambda (a) (equal? "Triathlon" (activities/store:activity-name a))) (all))])
      (check-equal? 2 (length parts))
      (check-equal? '(() ()) (map (lambda (a) (cdr (assq 'figures (given a)))) parts)))))

(test "a zip with sizes of 0 in its local header, a stored one and an uploaded GPX are read"
  (add! '("title" . "Zeros") '("zip" . "zeros") (cons "start" (a-time)))
  (add! '("title" . "Stored") '("zip" . "stored") (cons "start" (a-time)))
  (add! '("title" . "Uploaded") '("kind" . "gpx") (cons "start" (a-time)))
  (check!)
  (check-equal? '("fit" "fit" "gpx")
    (map (lambda (title) (activities/store:activity-format (named title))) '("Zeros" "Stored" "Uploaded")))
  (counts-add-up))

(test "a damaged zip fails with its reason, and is fetched when tried again"
  (let ([id (add! '("title" . "Broken") '("kind" . "damaged") (cons "start" (a-time)))])
    (check!)
    (check-equal? 1 (status 'failed))
    (check-equal? '("the zip file is damaged")
      (map (lambda (f) (cdr (assq 'reason f))) (status 'failures)))
    (counts-add-up)
    (change! id '("kind" . "fit"))
    (check!)
    (check-equal? 1 (status 'failed))
    (activities-garmin/sync:retry! id)
    (settle!)
    (check-equal? 0 (status 'failed))
    (check-equal? #t (and (named "Broken") #t))))

(test "a workout typed by hand comes from the summary, and its correction keeps its id, name and notes"
  (let* ([start (a-time)]
         [id (add! '("title" . "By hand") '("kind" . "manual") (cons "start" start) '("distance" . 5000.0) '("sport" . "running")
               '("duration" . 1800))])
    (check!)
    (let* ([a (named "By hand")]
           [n (activities/store:activity-id a)]
           [hash (activities/store:activity-hash a)])
      (check-equal? 'running (activities/store:activity-sport a))
      (check-equal? 5000. (activities/store:figure a 'distance))
      (check-equal? "Garmin Connect" (activities/store:activity-device a))
      (change! id '("title" . "Typed by hand"))
      (check!)
      (check-equal? hash (activities/store:activity-hash (activities/store:activity n)))
      (check-equal? "Typed by hand" (activities/store:activity-name (activities/store:activity n)))
      (activities/store:rename! (activities/store:activity n) "My run")
      (activities/store:set-notes! (activities/store:activity n) "Felt good.")
      (change! id '("distance" . 6000.0) '("duration" . 2100))
      (check!)
      (let ([a (activities/store:activity n)])
        (check-equal? (list 6000. 2100. "My run" "Felt good.")
          (list (activities/store:figure a 'distance) (activities/store:figure a 'elapsed-time)
            (activities/store:activity-name a) (activities/store:activity-notes a)))
        (check-equal? 2 (length (activities/store:activity-keys a)))
        (check-equal? #t (and (assoc hash (activities/store:activity-keys a)) #t)))
      (check-equal? 1 (length (filter (lambda (a) (equal? "My run" (activities/store:activity-name a))) (all))))
      (change! id '("distance" . 5000.0) '("duration" . 1800))
      (check!)
      (check-equal? 5000. (activities/store:figure (activities/store:activity n) 'distance)))))

(test "an empty reply and an empty zip are no file either, and a server's fault is not"
  (add! '("title" . "Empty") '("kind" . "empty") (cons "start" (a-time)))
  (add! '("title" . "Nothing") '("kind" . "nothing") (cons "start" (a-time)))
  (check!)
  (check-equal? #t (and (named "Empty") (named "Nothing") #t))
  (let ([id (add! '("title" . "Faulty") '("kind" . "manual") '("manual" . 500) (cons "start" (a-time)))])
    (check!)
    (check-equal? #f (named "Faulty"))
    (check-equal? 1 (status 'wanted))
    (change! id '("manual" . 404))
    (go!)
    (check-equal? #t (and (named "Faulty") #t))))

(test "a workout deleted here stays deleted, and nothing is fetched for it again"
  (let ([a (named "Stored")])
    (activities/store:delete! a)
    (clear-log!)
    (check!)
    (check-equal? #f (named "Stored"))
    (check-equal? '() (downloads))
    (check-equal? 1 (status 'deleted))
    (counts-add-up)))

(test "a workout deleted on Garmin is kept here"
  (let ([listed (status 'listed)])
    (control! "remove" '("id" . 1000))
    (check!)
    (check-equal? #t (and (named "Morning run 1000") #t))
    (check-equal? (- listed 1) (status 'listed))
    (counts-add-up)))

(test "after a 500 Tuna waits longer each time, then goes on"
  (let ([id (add! '("title" . "After 500") (cons "start" (a-time)))])
    (fault! "download" '("status" . 500))
    (check!)
    (let ([wait (- (status 'wait-until) (time-second (current-time 'time-utc)))])
      (check-equal? #t (<= 55 wait 60)))
    (check-equal? "Garmin answered 500" (status 'wait-text))
    (fault! "download" '("status" . 500))
    (go!)
    (let ([wait (- (status 'wait-until) (time-second (current-time 'time-utc)))])
      (check-equal? #t (<= 115 wait 120)))
    (go!)
    (check-equal? #t (and (named "After 500") #t))
    (check-equal? #f (status 'wait-until))))

(test "429 with Retry-After waits as long as it says, and goes on by itself"
  (add! '("title" . "After 429") (cons "start" (a-time)))
  (fault! "download" '("status" . 429) '("retry" . 2))
  (check!)
  (check-equal? "Garmin asked to wait" (status 'wait-text))
  (clear-log!)
  (go!)
  (check-equal? '() (requests))
  (test-runner:wait-until (lambda () (and (named "After 429") (not (activities-garmin/sync:running?))))))

(test "429 without Retry-After waits a minute, unless the user asks for a check"
  (add! '("title" . "After bare 429") (cons "start" (a-time)))
  (fault! "list" '("status" . 429))
  (check!)
  (let ([wait (- (status 'wait-until) (time-second (current-time 'time-utc)))])
    (check-equal? #t (<= 55 wait 60)))
  (go!)
  (check-equal? #t (and (named "After bare 429") #t)))

(test "an expired token is replaced once"
  (control! "expire")
  (clear-log!)
  (check!)
  (check-equal? 1 (length (requests-of "personal-api-key/token")))
  (check-equal? #f (status 'wait-until)))

(test "a redirect is not followed, so no key or token goes elsewhere"
  (add! '("title" . "Redirected") (cons "start" (a-time)))
  (fault! "download" '("status" . 302)
    (cons "location" (string-append (activities-garmin-test/server:host other) "/stolen")))
  (check!)
  (check-equal? '() (activities-garmin-test/server:requests other))
  (check-equal? "Garmin answered with a redirect, which is not followed" (status 'wait-text))
  (go!)
  (check-equal? #t (and (named "Redirected") #t)))

(test "a refused key stops every request and is said once, until there is another"
  (control! "key" '("value" . "the-next-key-0123456789"))
  (clear-log!)
  (check!)
  (check-equal? #t (status 'refused))
  (check-equal? 1 (times-said "Garmin refused your key"))
  (clear-log!)
  (check!)
  (go!)
  (check-equal? '() (requests))
  (check-equal? 1 (times-said "Garmin refused your key"))
  (add! '("title" . "With the next key") (cons "start" (a-time)))
  (let-values ([(kind text) (activities-garmin/sync:try-key! "the-next-key-0123456789")])
    (check-equal? 'accepted kind))
  (settle!)
  (check-equal? #f (status 'refused))
  (check-equal? #t (and (named "With the next key") #t))
  (counts-add-up)
  (control! "key" (cons "value" key))
  (let-values ([(kind text) (activities-garmin/sync:try-key! key)])
    (check-equal? 'accepted kind))
  (settle!))

(test "while paused nothing is asked, and forgetting the key keeps every workout"
  (let ([n (length (all))])
    (activities-garmin/sync:set-paused! #t)
    (clear-log!)
    (check!)
    (check-equal? '() (requests))
    (activities-garmin/sync:set-paused! #f)
    (settle!)
    (check-equal? #t (pair? (requests)))
    (activities-garmin/sync:forget-key!)
    (check-equal? #f (status 'key))
    (check-equal? n (length (all)))
    (let-values ([(kind text) (activities-garmin/sync:try-key! key)])
      (check-equal? 'accepted kind))
    (settle!)))

(test "a second Tuna on the same data leaves the syncing to the first"
  (add! '("title" . "While two run") (cons "start" (a-time)))
  (control! "delay" '("value" . 0.5))
  (activities-garmin-test/server:control! other "reset" '("count" . 0))
  (activities-garmin-test/server:control! other "key" (cons "value" key))
  (activities-garmin-test/server:control! other "clear-log")
  (putenv "GARMIN_OTHER" (activities-garmin-test/server:host other))
  (activities-garmin/sync:check!)
  (let ([second (spawn-task
                  (lambda (restore)
                    (let-values ([(status errors)
                                  (test-runner:run-file "two/second.ss" (getenv "HOME"))])
                      (list status errors))))])
    (check-equal? '(0 "") (test-runner:join second)))
  (settle!)
  (control! "delay" '("value" . 0.0))
  (check-equal? '() (activities-garmin-test/server:requests other))
  (check-equal? #t (and (named "While two run") #t)))

(test "a key pasted at the page, not at the prompt, is kept nowhere"
  (activities-garmin:show)
  (check-equal? #t (buffers:with-buffer (buffers:find "*Garmin*") (keys:secret?))))

(test "the key is in its own file alone, of mode 600, and in no other file, message or database"
  (let* ([file (string-append (plugins:data-folder) "/activities-garmin/key")]
         [found '()])
    (check-equal? #o600 (fxlogand (get-mode file) #o777))
    (let walk ([path (getenv "HOME")])
      (cond
        [(file-symbolic-link? path) (void)]
        [(file-directory? path)
         (for-each (lambda (name) (walk (string-append path "/" name))) (directory-list path))]
        [(file-regular? path)
         (let ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)])
           (unless (eof-object? bytes)
             (when (contains? (list->string (map integer->char (bytevector->u8-list bytes))) key)
               (set! found (cons path found)))))]))
    (check-equal? (list file) found)
    (check-equal? #f (contains? (messages) key))
    (for-each (lambda (b)
                (let ([doc (buffers:document b)])
                  (check-equal? #f (contains? (document:text doc 0 (document:length doc)) key))))
      (buffers:all))))
