#!tuna
(plugin (activities-test made))
(import (activities store) (tables) (activities-test files))

;; Made-up recordings in .fit and .lst files, both holding a datum.
(define (read-datum bytes) (read (open-input-string (utf8->string bytes))))

(define (register! version)
  (for-each (lambda (extension) (tables:set! activities/store:formats extension (activities/store:file-format read-datum version)))
    '("fit" "lst")))

(define (at second) (+ 1700000000 second))

;; SECONDS of SPORT from START, a sample each ten seconds. Each of SERIES is a
;; name and a value, or a procedure of the sample's time.
(define (made sport start seconds device . series)
  (let ([times (let loop ([t 0] [out '()]) (if (> t seconds) (reverse out) (loop (+ t 10) (cons t out))))])
    `((sport . ,sport) (start . ,(at start)) (zone . "+00:00") ,@(if device `((device . ,device)) '())
      (series (time . ,(list->vector times))
              ,@(map (lambda (entry)
                       (cons (car entry)
                             (list->vector (map (lambda (t) (if (procedure? (cdr entry)) ((cdr entry) t) (cdr entry))) times))))
                  series)))))

(define (along metres-a-second) (cons 'distance (lambda (t) (* metres-a-second t))))

(define (file! name . recordings)
  (activities-test/files:write! (activities-test/files:path name) recordings))

(define (import! name . recordings)
  (activities/store:import-file! (apply file! name recordings)))

;; The activity that the recording of the file NAME is of.
(define (of name)
  (find (lambda (a) (exists (lambda (r) (string=? name (activities/store:recording-file r))) (activities/store:recordings a)))
    (activities/store:activities)))

(define (files a) (map activities/store:recording-file (activities/store:recordings a)))

(define (sorted names) (list-sort string<? names))

;; Each activity as the files of its recordings, the main one's first.
(define (grouping)
  (list-sort (lambda (a b) (string<? (car (sorted a)) (car (sorted b))))
    (map (lambda (a) (let ([names (files a)]) (cons (car names) (sorted (cdr names))))) (activities/store:activities))))

(define (recording a name)
  (find (lambda (r) (string=? name (activities/store:recording-file r))) (activities/store:recordings a)))
