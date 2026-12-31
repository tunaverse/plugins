#!tuna
(plugin (activities-garmin summary))
(import (activities store) (tables) (json))

(define extension "garmin-summary")

;; The file holds only what the workout is, so that a changed title or
;; description makes no new file.
(define (%read bytes)
  (let* ([object (bytevector->json bytes)]
         [field (lambda (name) (let ([found (assoc name object)]) (and found (cdr found))))]
         [start (field "start")]
         [sport (field "sport")]
         [figures (filter values
                    (map (lambda (pair)
                           (let ([v (field (car pair))])
                             (and (real? v) (cons (cdr pair) v))))
                      '(("elapsed" . elapsed-time) ("timer" . timer-time) ("moving" . moving-time) ("distance" . distance)
                        ("climb" . climb) ("descent" . descent) ("heart-rate" . average-heart-rate)
                        ("cadence" . average-cadence) ("power" . average-power))))])
    (unless (and (real? start) (string? sport)) (errorf #f "not a workout's summary"))
    (list
      (append
        `((sport . ,(string->symbol sport)) (start . ,start) (figures . ,figures) (device . "Garmin Connect"))
        (let ([zone (field "zone")]) (if (string? zone) `((zone . ,zone)) '()))))))

(tables:set! activities/store:formats extension (activities/store:file-format %read 1))
