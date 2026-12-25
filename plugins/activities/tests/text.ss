#!tuna
(import (tuna) (test) (options) (tables) (activities store) (activities text))

(define-syntax in-units (syntax-rules () [(_ units body) (begin (options:set! activities/text:units units) (let ([v body]) (options:set! activities/text:units 'metric) v))]))

(test "a time is told in minutes under an hour, and with hours from there"
  (check-equal? '("0:00" "0:59" "1:00" "59:59" "1:00:00" "11:06:39") (map activities/text:clock '(0 58.6 60 3599 3600 39999))))

(test "lengths and heights are told in the units chosen"
  (check-equal? '("10.00" "1,000") (list (activities/text:length-text 10000) (activities/text:height-text 1000)))
  (check-equal? '("6.21" "3,281") (in-units 'imperial (list (activities/text:length-text 10000) (activities/text:height-text 1000)))))

(define (rate sport speed) (string-append (activities/text:rate-text sport speed) (activities/text:rate-unit sport)))

(test "each sport tells its speed its own way, and a stop as no pace"
  (check-equal? '("5:33/km" "10.8km/h" "2:47/500 m" "0:33/100 m" "–/km") (map rate '(running cycling rowing pool-swimming running) '(3 3 3 3 0.1)))
  (check-equal? '("8:56/mi" "6.7mph" "2:47/500 m") (in-units 'imperial (map rate '(running cycling rowing) '(3 3 3)))))

(test "a runner's steps are both feet's, and a rower's strokes are strokes"
  (check-equal? '("170 spm Cadence" "85 /min Cadence" "28 /min Stroke rate")
    (map (lambda (sport turns) (format "~a ~a ~a" (activities/text:cadence-text sport turns) (activities/text:cadence-unit sport) (activities/text:cadence-name sport)))
      '(running cycling rowing) '(85 85 28))))

(test "a list tells a sport in a word, and a sport nobody described by its name"
  (check-equal? '("Run" "Ride" "Row" "Swim" "Strength" "" "Kayaking") (map activities/text:sport-word '(trail-running virtual-cycling indoor-rowing pool-swimming strength other kayaking)))
  (check-equal? '("Trail run" "Virtual ride" "kayaking") (map activities/text:sport-name '(trail-running virtual-cycling kayaking)))
  (tables:set! activities/store:sports 'kayaking (activities/store:sport-kind "Sea kayaking" "paddle" (activities/store:rate speed) (activities/store:cadence strokes)))
  (check-equal? '("Paddle" "Sea kayaking") (list (activities/text:sport-word 'kayaking) (activities/text:sport-name 'kayaking))))
