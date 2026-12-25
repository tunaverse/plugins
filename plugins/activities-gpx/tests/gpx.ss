#!tuna
(import (tuna) (test) (activities store) (activities-gpx))

(define (path name) (string-append (getenv "HOME") "/" name))

(define (write! name text)
  (call-with-output-file (path name) (lambda (p) (put-string p text)) 'replace)
  (path name))

(define (gpx . tracks)
  (apply string-append "<?xml version=\"1.0\"?>\n<gpx version=\"1.1\" creator=\"Recorder\" xmlns=\"http://www.topografix.com/GPX/1/1\" xmlns:gx=\"urn:x\">"
    (append tracks '("</gpx>\n"))))

(define (track name type . segments)
  (string-append "<trk><name>" name "</name><type>" type "</type>"
    (apply string-append segments) "</trk>"))

(define (segment . points) (string-append "<trkseg>" (apply string-append points) "</trkseg>"))

;; A point at LAT and second S of 2023-11-15 08:00 UTC, with extensions.
(define point
  (case-lambda
    [(lat s) (point lat s "")]
    [(lat s extensions)
     (format "<trkpt lat=\"~a\" lon=\"10\"><ele>100</ele><time>2023-11-15T08:00:~2,'0dZ</time>~a</trkpt>" lat s extensions)]))

(define (import! name text)
  (activities/store:import-file! (write! name text)))

(define (activities-of o)
  (check-equal? 'added (activities/store:outcome-status o))
  (list-sort (lambda (a b) (< (activities/store:activity-start a) (activities/store:activity-start b)))
    (activities/store:outcome-activities o)))

(define (values-of a name)
  (let ([v (cdr (car (activities/store:samples a name)))])
    (map (lambda (i) (let ([x (flvector-ref v i)]) (if (flnan? x) #f x))) (iota (flvector-length v)))))

(test "each track is an activity with its name, sport, device and samples; a point with no time is left out"
  (let* ([o (import! "two.gpx"
              (gpx (track "Loop" "Running"
                     (segment (point 50 0 "<extensions><gx:p><gx:hr>120</gx:hr><gx:cad>80</gx:cad><gx:atemp>9</gx:atemp><power>200</power></gx:p></extensions>")
                              "<trkpt lat=\"50.0001\" lon=\"10\"><ele>100</ele></trkpt>"
                              (point 50.0002 10))
                     (segment (point 50.0004 20)))
                   (track "Home" "cycling" (segment (point 51 30) (point 51.001 40)))))]
         [found (activities-of o)]
         [run (car found)])
    (check-equal? '("Loop" "Home") (map activities/store:activity-name found))
    (check-equal? '(running cycling) (map activities/store:activity-sport found))
    (check-equal? "Recorder" (activities/store:activity-device run))
    (check-equal? '(0. 10. 20.) (values-of run 'time))
    (check-equal? '(120. #f #f) (values-of run 'heart-rate))
    (check-equal? '(80. #f #f) (values-of run 'cadence))
    (check-equal? '(9. #f #f) (values-of run 'temperature))
    (check-equal? '(200. #f #f) (values-of run 'power))
    (check-equal? '(0. 0. 1.) (values-of run 'stretch))
    (check (< 20 (activities/store:figure run 'distance) 25))))

(test "a file with no times is a route, not a workout"
  (let ([o (import! "route.gpx" (gpx "<rte><rtept lat=\"1\" lon=\"2\"/></rte>"))])
    (check-equal? (list 'unread activities/store:no-times)
      (list (activities/store:outcome-status o) (activities/store:outcome-reason o))))
  (check-equal? activities/store:no-times
    (activities/store:outcome-reason
      (import! "untimed.gpx" (gpx (track "x" "run" (segment "<trkpt lat=\"1\" lon=\"2\"/>")))))))

(test "a number written as Scheme reads it is not one of GPX's"
  (let* ([o (import! "odd.gpx" (gpx (track "x" "run" (segment "<trkpt lat=\"#x32\" lon=\"10\"><time>2023-11-15T09:00:00Z</time></trkpt>"
                                                        "<trkpt lat=\"1e99999999\" lon=\"10\"><time>2023-11-15T09:00:10Z</time></trkpt>"
                                                        "<trkpt lat=\"50\" lon=\"10\"><time>2023-11-15T09:00:20</time></trkpt>"))))]
         [a (car (activities-of o))])
    (check-equal? '(#f #f 50.) (values-of a 'latitude))
    (check-equal? '(0. 10. 20.) (values-of a 'time))))

(test "a file that is not GPX, one cut short and a gzipped one cut short are unread"
  (check-equal? "not a GPX file" (activities/store:outcome-reason (import! "not.gpx" "<kml/>")))
  (let* ([whole (gpx (track "x" "run" (segment (point 50 0) (point 50.001 10))))])
    (check-equal? 'unread (activities/store:outcome-status (import! "cut.gpx" (substring whole 0 (- (string-length whole) 20)))))
    (parameterize ([compress-format 'gzip])
      (call-with-port (open-file-output-port (path "cut.gpx.gz") (file-options no-fail compressed))
        (lambda (p) (put-bytevector p (string->utf8 whole)))))
    (let ([packed (call-with-port (open-file-input-port (path "cut.gpx.gz")) get-bytevector-all)])
      (call-with-port (open-file-output-port (path "cut.gpx.gz") (file-options no-fail))
        (lambda (p) (put-bytevector p packed 0 (div (bytevector-length packed) 2)))))
    (check-equal? 'unread (activities/store:outcome-status (activities/store:import-file! (path "cut.gpx.gz"))))))
