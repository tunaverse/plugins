#!tuna
(import (tuna) (test) (test-runner) (test-user) (ask) (options) (tables) (commands) (buffers) (document) (views) (layout)
        (activities) (activities store) (activities importing) (activities text) (activities-test files))

(define write! activities-test/files:write!)
(define path activities-test/files:path)
(define recording activities-test/files:recording)
(define wait! activities-test/files:wait!)

(activities-test/files:register! 1)

(putenv "TZ" "UTC")

(define said '())
(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(define answer #f)
(options:set! ask:file-name-reader (lambda (question . rest) answer))

;; 2023-11-15 at HOUR:00 UTC
(define (at hour) (+ 1700006400 (* hour 3600)))

(define (import-file! file)
  (set! answer file)
  (set! said '())
  (commands:run activities:import-file)
  (car said))

(define (file name . recordings) (write! (path name) recordings))

(define (string-search text part)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length part)) (string-length text)) #f]
      [(string=? part (substring text i (+ i (string-length part)))) i]
      [else (loop (+ i 1))])))

(test "one new activity is named by its hour and sport, and its distance told"
  (check-equal? "Imported Morning run, 1.8 km" (import-file! (file "a.lst" (recording (at 8) 600)))))

(test "a file already here, another recording of a workout and a file of several are said"
  (check-equal? "Already here: Morning run" (import-file! (path "a.lst")))
  (check-equal? "Imported another recording of Morning run"
    (import-file! (file "b.lst" (recording (+ (at 8) 10) 600 'running 1))))
  (check-equal? "Imported 3 activities from tri.lst"
    (import-file! (file "tri.lst" (recording (at 12) 100 'open-water-swimming 1) (recording (+ (at 12) 200) 100 'cycling 2)
                        (recording (+ (at 12) 400) 100 'running 3)))))

(test "what cannot be read says why, and no times says a route"
  (check-equal? "broken.lst cannot be read: cannot make this out" (import-file! (write! (path "broken.lst") 'broken)))
  (check-equal? "loop.lst has no times: a route, not a workout"
    (import-file! (file "loop.lst" '((sport . running) (start . 0)))))
  (check-equal? "Nothing reads .kml files" (import-file! (path "x.kml")))
  (check-equal? "Nothing reads notes" (import-file! (path "notes")))
  (check-equal? "Activities are imported from this computer only" (import-file! "/ssh:box:/a.lst")))

(test "names follow the hour in the activity's zone, and a name of the file's stands"
  (for-each (lambda (hour word)
              (check-equal? (format "~a walk" word)
                (activities/text:title (car (activities/store:outcome-activities
                                              (activities/store:import-file!
                                                (file (format "h~a.lst" hour)
                                                  (recording (+ (at hour) 86400) 100 'walking 1))))))))
    '(3 4 10 11 14 17 21) '("Night" "Morning" "Morning" "Midday" "Afternoon" "Evening" "Night"))
  (check-equal? "Imported Lunch, 0.3 km"
    (import-file! (file "named.lst" (cons '(name . "Lunch") (recording (+ (at 8) 200000) 100)))))
  (check-equal? "Imported Night run, 0.3 km"
    (import-file! (file "zoned.lst" (cons '(zone . "+14:00") (recording (+ (at 8) 345600) 100))))))

(test "units are metric or imperial"
  (check-equal? '("1.0 km" "1.6 km") (list (activities/text:distance 1000) (activities/text:distance 1609.344)))
  (options:set! activities/text:units 'imperial)
  (check-equal? "1.0 mi" (activities/text:distance 1609.344))
  (options:set! activities/text:units 'metric))

(define (shown)
  (let* ([b (buffers:find "*activities import*")] [doc (buffers:document b)])
    (buffers:text-between doc 1 (- (document:length doc) 1))))

;; A run ends on its own thread, so its end may be said before the buffer
;; is written for the last time.
(define (wait-until-shown!)
  (test-runner:wait-until (lambda () (and (pair? said) (string-search (shown) (car said))))))

(test "a folder's import shows *activities import* without selecting it, and says how it ended"
  (let ([folder (activities-test/files:folder! "folder" (list (cons "a.lst" (list (recording (at 8) 600)))
                                                              (cons "new.lst" (list (recording (+ (at 8) 518400) 600)))
                                                              (cons "over.lst" (list (recording (+ (at 8) 518410) 600)))
                                                              (cons "bad.lst" 'broken)))]
        [here (layout:selected-view)])
    (set! said '())
    (set! answer folder)
    (commands:run activities:import-folder)
    (check-equal? here (layout:selected-view))
    (check (pair? (views:showing (buffers:find "*activities import*"))))
    (wait!)
    (wait-until-shown!)
    (check-equal? "Imported 2; 1 here already, 1 joined another, 1 unread" (car said))
    (check-equal? (format "Imported 2; 1 here already, 1 joined another, 1 unread\n~a/bad.lst cannot be read: cannot make this out\n~a/over.lst is another recording of Morning run\n"
                    folder folder)
      (shown))))

(test "stop-import stops the run"
  (check-equal? 'activities:stop-import (commands:command-name activities:stop-import))
  (let ([folder (activities-test/files:folder! "stop" (list (cons "a.lst" 'never) (cons "b.lst" (list (recording 1 100)))))]
        [begun (activities-test/files:readings)])
    (set! said '())
    (set! answer folder)
    (commands:run activities:import-folder)
    (test-runner:wait-until (lambda () (> (activities-test/files:readings) begun)))
    (test-runner:wait-for-value "Importing 0 of 2\n" shown)
    (commands:run activities:stop-import)
    (commands:run activities:stop-import)
    (wait!)
    (test-runner:wait-until (lambda () (pair? said)))
    (check-equal? "Stopped with 2 files left. Imported 0" (car said))))

(test "*activities import* says a run is reading originals again"
  (let ([begun (activities-test/files:readings)])
    (tables:set! activities/store:formats "lst"
      (activities/store:file-format (lambda (bytes) (let loop () (loop))) 2))
    (activities/importing:read-stale!)
    (test-runner:wait-until (lambda () (activities-test/files:running?)))
    (test-runner:wait-until
      (lambda () (let ([text (shown)]) (and (> (string-length text) 13) (string=? "Reading again" (substring text 0 13))))))
    (activities/importing:stop!)
    (activities/importing:stop!)
    (wait!)
    (activities-test/files:register! 1)))

(define held? #f)

(define (gated bytes)
  (let ([datum (read (open-input-string (utf8->string bytes)))])
    (let wait () (when (and held? (eq? datum 'held)) (sleep (make-time 'time-duration 1000000 0)) (wait)))
    (if (memq datum '(broken held)) (error 'commands "cannot make this out") datum)))

(define (view-of-buffer)
  (car (views:showing (buffers:find "*activities import*"))))

(define (after-point)
  (let ([v (view-of-buffer)] [doc (buffers:document (buffers:find "*activities import*"))])
    (buffers:text-between doc (views:point v) (- (document:length doc) 1))))

(test "point stays in *activities import* while a run rewrites it"
  (tables:set! activities/store:formats "lst" (activities/store:file-format gated 3))
  (set! held? #t)
  (set! answer (activities-test/files:folder! "point" (list (cons "a.lst" 'broken) (cons "b.lst" 'held))))
  (set! said '())
  (commands:run activities:import-folder)
  (test-runner:wait-until (lambda () (string-search (shown) "/point/a.lst")))
  (let* ([doc (buffers:document (buffers:find "*activities import*"))]
         [at (document:position doc (string-search (shown) "/point/a.lst") (document:unit characters))])
    (views:set-point! (view-of-buffer) at)
    (let ([before (after-point)])
      (set! held? #f)
      (wait!)
      (wait-until-shown!)
      (check-equal? before (substring (after-point) 0 (string-length before)))
      (check (string-search (shown) "/point/b.lst")))))

(test "importing one file leaves a folder's results in *activities import*"
  (let ([before (shown)])
    (import-file! (file "single.lst" (recording (+ (at 8) 9000000) 100)))
    (wait!)
    (test-user:settle)
    (check-equal? before (shown))))

(test "a folder dropped by a stop is said"
  (set! held? #t)
  (set! answer (activities-test/files:folder! "first" (list (cons "a.lst" 'held))))
  (set! said '())
  (commands:run activities:import-folder)
  (test-runner:wait-until (lambda () (string-search (shown) "Importing 0 of 1")))
  (set! answer (activities-test/files:folder! "second" (list (cons "a.lst" 'broken))))
  (commands:run activities:import-folder)
  (commands:run activities:stop-import)
  (set! held? #f)
  (wait!)
  (test-runner:wait-until (lambda () (pair? said)))
  (check-equal? "Stopped before a folder was read. Imported 0; 1 unread" (car said)))
