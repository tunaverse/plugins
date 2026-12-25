#!tuna
(plugin (activities-test files))
(import (activities store) (activities importing) (tables) (test-runner))

;; The made-up format .lst holds the recordings as a datum, so these tests
;; need no format plugin.
(define %readings 0)

(define (readings) %readings)

(define (read-list bytes)
  (set! %readings (+ %readings 1))
  (let ([datum (read (open-input-string (utf8->string bytes)))])
    (when (eq? datum 'never) (let loop () (loop)))
    (when (eq? datum 'broken) (error 'activities-test "cannot make this out"))
    datum))

(define (register! version)
  (tables:set! activities/store:formats "lst" (activities/store:file-format read-list version)))

(define (path name) (string-append (getenv "HOME") "/" name))

(define (write! path datum)
  (call-with-output-file path (lambda (p) (write datum p)) 'replace)
  path)

(define recording
  (case-lambda
    [(start length) (recording start length 'running 1)]
    [(start length sport place)
     (let ([times (let loop ([t 0] [out '()])
                    (if (> t length) (reverse out) (loop (+ t 10) (cons t out))))])
       `((sport . ,sport) (start . ,start) (place . ,place)
         (series (time . ,(list->vector times)) (distance . ,(list->vector (map (lambda (t) (* 3 t)) times))))))]))

(define (folder! name files)
  (let ([folder (path name)])
    (unless (file-directory? folder) (mkdir folder))
    (for-each (lambda (file) (write! (string-append folder "/" (car file)) (cdr file))) files)
    folder))

(define (running?)
  (let-values ([(done total again?) (activities/importing:progress)])
    (and done #t)))

(define (wait!)
  (test-runner:wait-until (lambda () (not (running?)))))

(define (import-folder! folder)
  (activities/importing:import-folder! folder)
  (wait!)
  (activities/importing:results))

(define (statuses results)
  (map (lambda (r) (list (path-last (car r)) (activities/store:outcome-status (cdr r)))) results))
