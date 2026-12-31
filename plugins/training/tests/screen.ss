#!tuna
(import (tuna) (test) (test-runner) (tables) (options) (activities store) (training model) (training figures) (training screen))

(tables:set! activities/store:formats "lst"
  (activities/store:file-format (lambda (bytes) (read (open-input-string (utf8->string bytes)))) 1))

(define today (date->day (training/model:today)))

;; So that a workout dated tomorrow is of this week.
(options:set! training/model:first-day-of-week (list-ref weekdays (mod (+ today 4) 7)))

(define (run! ago seconds)
  (let ([path (format "~a/~a-~a.lst" (getenv "HOME") ago seconds)]
        [times (iota (+ seconds 1))])
    (call-with-output-file path
      (lambda (p)
        (write `(((sport . running) (start . ,(+ (* 86400 (- today ago)) 3600)) (zone . "+00:00")
                  (series (time . ,(list->vector times)) (distance . ,(list->vector (map (lambda (t) (* 3 t)) times))))))
          p))
      'replace)
    (activities/store:activity-id (car (activities/store:outcome-activities (activities/store:import-file! path))))))

(define (get key alist) (cdr (assq key alist)))

(define run #f)
(define tomorrow #f)

(define (screen range)
  (test-runner:wait-until (lambda () (= 0 (training/model:pending))))
  (training/screen:compute range (list (get 'start (car (training/model:weeks 1)))) 26 #f))

(define (workout-row screen id)
  (cdr (find (lambda (row) (and (eq? 'workout (car row)) (eqv? id (get 'id (cdr row)))))
         (training/screen:screen-rows screen))))

(define (column name screen)
  (vector->list (cdr (assoc name (training/screen:chart-data (training/screen:screen-chart screen))))))

(test "a workout dated after today is listed in its week"
  (run! 520 3600)
  (for-each (lambda (ago) (run! ago (+ 1800 (* 40 ago)))) '(2 9 16 23 30 44 58))
  (set! run (run! 0 2400))
  (set! tomorrow (run! -1 1200))
  (check (workout-row (screen '3-months) tomorrow)))

(test "a row says an effort that does not make its load"
  (check-equal? "from pace, estimated threshold" (get 'how (workout-row (screen '3-months) run)))
  (training/model:set-effort! run 6)
  (check-equal? "from pace, estimated threshold; effort 6" (get 'how (workout-row (screen '3-months) run))))

(test "every Form shown is the fitness shown less the fatigue shown"
  (let* ([s (screen '3-months)]
         [shown (map (lambda (fit fat) (training/screen:signed (- (string->number fit) (string->number fat))))
                  (column "fit" s) (column "fat" s))]
         [today-shown (list-ref shown (- (length shown) 1))])
    (check-equal? shown (column "frm" s))
    (check-equal? today-shown (training/screen:chart-form-now (training/screen:screen-chart s)))
    (check-equal? today-shown (cadr (assoc "Form" (training/screen:screen-figures s))))
    ;; The days tried must include one where rounding the difference differs.
    (check (exists (lambda (day text) (not (equal? text (training/screen:signed (exact (round (get 'form day)))))))
             (training/model:days (day->date (- today 90)) (day->date today))
             shown))))

(define (ticks range) (training/screen:chart-months (training/screen:screen-chart (screen range))))

(define (narrow-labels range) (map cadr (remp cadddr (ticks range))))

(test "a narrow page is left at most seven month labels, the years among them"
  (for-each
    (lambda (range)
      (check (<= (length (narrow-labels (car range))) 7))
      (check (not (exists (lambda (tick) (and (caddr tick) (cadddr tick))) (ticks (car range))))))
    training/screen:ranges))

(test "a narrow page is left at most seven years of a long history"
  (run! 2900 3600)
  (test-runner:wait-until (lambda () (= 0 (training/model:pending))))
  (check (<= 2 (length (narrow-labels 'all)) 7)))
