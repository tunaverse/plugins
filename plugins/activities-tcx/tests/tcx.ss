#!tuna
(import (tuna) (test) (activities store) (activities-tcx))

(define (path name) (string-append (getenv "HOME") "/" name))

(define (write! name text)
  (call-with-output-file (path name) (lambda (p) (put-string p text)) 'replace)
  (path name))

(define (tcx . activities)
  (apply string-append "<?xml version=\"1.0\"?>\n<TrainingCenterDatabase xmlns=\"http://www.garmin.com/xmlschemas/TrainingCenterDatabase/v2\" xmlns:ns3=\"urn:ext\"><Activities>"
    (append activities '("</Activities></TrainingCenterDatabase>\n"))))

(define (activity sport . laps)
  (string-append "<Activity Sport=\"" sport "\"><Id>2023-11-15T08:00:00Z</Id>" (apply string-append laps)
    "<Creator><Name>Watch</Name></Creator></Activity>"))

(define (lap at seconds metres . tracks)
  (format "<Lap StartTime=\"2023-11-15T08:~2,'0d:00Z\"><TotalTimeSeconds>~a</TotalTimeSeconds><DistanceMeters>~a</DistanceMeters><Calories>10</Calories>~a</Lap>"
    at seconds metres (apply string-append tracks)))

(define (track . points) (string-append "<Track>" (apply string-append points) "</Track>"))

(define (point minute second metres . extension)
  (format "<Trackpoint><Time>2023-11-15T08:~2,'0d:~2,'0dZ</Time><DistanceMeters>~a</DistanceMeters><HeartRateBpm><Value>130</Value></HeartRateBpm>~a</Trackpoint>"
    minute second metres (if (pair? extension) (car extension) "")))

(define (import! name text) (activities/store:import-file! (write! name text)))

;; The files share their times, so what one test left would be joined with
;; the next one's.
(define (forget!) (for-each activities/store:delete! (activities/store:activities)))

(define (the o)
  (check-equal? 'added (activities/store:outcome-status o))
  (car (activities/store:outcome-activities o)))

(define (values-of a name)
  (let ([v (cdr (car (activities/store:samples a name)))])
    (map (lambda (i) (let ([x (flvector-ref v i)]) (if (flnan? x) #f x))) (iota (flvector-length v)))))

(test "laps give the activity's totals; a second Track in a lap starts a stretch, a new lap does not"
  (let* ([tpx "<Extensions><ns3:TPX><ns3:Speed>3</ns3:Speed><ns3:Watts>210</ns3:Watts><ns3:RunCadence>85</ns3:RunCadence></ns3:TPX></Extensions>"]
         [a (the (import! "laps.tcx"
                   (tcx (activity "Running"
                          (lap 0 60 180 (track (point 0 0 0 tpx) (point 0 30 90)) (track (point 0 50 100) (point 1 0 180)))
                          (lap 1 60 200 (track (point 1 10 210) (point 2 0 380)))))))])
    (check-equal? '(running "Watch") (list (activities/store:activity-sport a) (activities/store:activity-device a)))
    (check-equal? '(0. 0. 1. 1. 1. 1.) (values-of a 'stretch))
    (check-equal? '(120. 380. 83680.) (map (lambda (n) (activities/store:figure a n)) '(timer-time distance energy)))
    (check-equal? '(210. #f #f #f #f #f) (values-of a 'power))
    (check-equal? '(85. #f #f #f #f #f) (values-of a 'cadence))
    (check-equal? '(0. 60.) (map (lambda (l) (cdr (assq 'start l))) (activities/store:laps a)))))

(test "with no trackpoints the laps say how long, and white space may stand before the declaration"
  (forget!)
  (let ([a (the (import! "gym.tcx" (string-append "\n  " (tcx (activity "Other" (lap 0 60 0) (lap 2 30 0))))))])
    (check-equal? '(other 150. 90. 83680.)
      (list (activities/store:activity-sport a) (activities/store:figure a 'elapsed-time) (activities/store:figure a 'timer-time)
            (activities/store:figure a 'energy)))
    (check-equal? '() (activities/store:samples a 'time))))

(test "a file that is not TCX, cut short or gzipped and cut short is unread, and no activity is no times"
  (check-equal? "not a TCX file" (activities/store:outcome-reason (import! "not.tcx" "<gpx/>")))
  (check-equal? activities/store:no-times (activities/store:outcome-reason (import! "empty.tcx" (tcx))))
  (let ([whole (tcx (activity "Running" (lap 0 60 180 (track (point 0 0 0) (point 0 30 90)))))])
    (check-equal? 'unread (activities/store:outcome-status (import! "cut.tcx" (substring whole 0 (- (string-length whole) 40)))))
    (parameterize ([compress-format 'gzip])
      (call-with-port (open-file-output-port (path "cut.tcx.gz") (file-options no-fail compressed))
        (lambda (p) (put-bytevector p (string->utf8 whole)))))
    (let ([packed (call-with-port (open-file-input-port (path "cut.tcx.gz")) get-bytevector-all)])
      (call-with-port (open-file-output-port (path "cut.tcx.gz") (file-options no-fail))
        (lambda (p) (put-bytevector p packed 0 (div (bytevector-length packed) 2)))))
    (check-equal? 'unread (activities/store:outcome-status (activities/store:import-file! (path "cut.tcx.gz"))))))

(test "an activity starts at its first lap or its first point, whichever is earlier"
  (forget!)
  (let ([late (the (import! "late.tcx" (tcx (activity "Running" (lap 1 60 180 (track (point 0 30 0) (point 1 30 180)))))))]
        [early (the (import! "early.tcx" (tcx (activity "Running" (lap 2 60 180 (track (point 2 30 0) (point 3 30 180)))))))])
    (check-equal? '(0. 60.) (values-of late 'time))
    (check-equal? 30. (cdr (assq 'start (car (activities/store:laps late)))))
    (check-equal? '(30. 90.) (values-of early 'time))
    (check-equal? 0. (cdr (assq 'start (car (activities/store:laps early)))))))

(test "an extension written once for each value, as Garmin's export does, is read from all of them"
  (let* ([several "<Extensions><ns3:LX><ns3:AvgSpeed>3</ns3:AvgSpeed></ns3:LX><ns3:LX><ns3:AvgRunCadence>88</ns3:AvgRunCadence></ns3:LX><ns3:LX><ns3:AvgWatts>250</ns3:AvgWatts></ns3:LX></Extensions>"]
         [tpx "<Extensions><ns3:TPX><ns3:Speed>3</ns3:Speed></ns3:TPX><ns3:TPX><ns3:Watts>210</ns3:Watts></ns3:TPX></Extensions>"]
         [a (the (import! "several.tcx"
                   (tcx (activity "Running"
                          (lap 4 60 180 (track (point 4 0 0 tpx) (point 5 0 180)) several)))))]
         [l (car (activities/store:laps a))])
    (check-equal? '(88. 250.) (list (cdr (assq 'average-cadence l)) (cdr (assq 'average-power l))))
    (check-equal? '(210. #f) (values-of a 'power))))
