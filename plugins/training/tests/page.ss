#!tuna
(import (tuna) (test) (test-runner) (test-user) (tables) (activities store) (training) (training model) (training figures)
        (training page) (buffers) (views) (layout) (commands) (minibuffer) (completion) (command-picker) (editing))

(tables:set! activities/store:formats "lst"
  (activities/store:file-format (lambda (bytes) (read (open-input-string (utf8->string bytes)))) 1))

(define today (date->day (training/model:today)))

(define (record! sport ago hour seconds metres-a-second)
  (let ([path (format "~a/~a-~a-~a.lst" (getenv "HOME") sport ago hour)]
        [times (iota (+ seconds 1))])
    (call-with-output-file path
      (lambda (p)
        (write `(((sport . ,sport) (start . ,(+ (* 86400 (- today ago)) (* 3600 hour))) (zone . "+00:00")
                  (series (time . ,(list->vector times))
                          ,@(if metres-a-second
                                `((distance . ,(list->vector (map (lambda (t) (* metres-a-second t)) times))))
                                '()))))
          p))
      'replace)
    (car (activities/store:outcome-activities (activities/store:import-file! path)))))

(define (elements class) (test-user:elements (test-user:screen) class))

(define (texts class) (map test-user:element-text (elements class)))

(define (contains? text part)
  (let ([n (string-length text)] [k (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i k) n) (or (string=? part (substring text i (+ i k))) (loop (+ i 1)))))))

(define (shown? class part) (exists (lambda (text) (contains? text part)) (texts class)))

(define (wait class part) (test-runner:wait-until (lambda () (shown? class part))))

(define (at-point)
  (let ([row (training/page:row-at (layout:selected-view))])
    (and row (cdr (assq 'key row)))))

(define weights #f)

(test "an empty page says how to import, and an import fills it by itself"
  (test-user:press! "M-x")
  (test-user:type! "training:show")
  (test-user:press! "RET")
  (wait "training-head" "Nothing imported yet")
  (check (shown? "training-empty" "Import a folder"))
  (record! 'running 0 1 1800 3)
  (wait "training-week" "This week")
  (wait "training-limits" "5:33 /km"))

(test "a week opens to its workouts, and point stays on one as another is imported"
  (check-equal? 'week (car (at-point)))
  (test-user:press! "RET")
  (wait "training-workout" "from pace")
  (test-user:press! "n")
  (let ([run (at-point)])
    (check-equal? 'workout (car run))
    (set! weights (record! 'strength 0 5 3600 #f))
    (wait "training-workout" "Give ")
    (check-equal? run (at-point))))

(test "an effort given with the keys gives a workout its load"
  (test-user:press! "p")
  (test-user:press! "e")
  (wait "training-effort" "10")
  (test-user:press! "6")
  (wait "training-workout" "from effort 6"))

(test "the form keeps what was typed through an import, and its threshold changes the loads"
  (test-user:press! "t")
  (wait "ui-form-row" "Time for each kilometre")
  (test-user:type! "4:00")
  (wait "ui-form-row" "4:00 a kilometre")
  (record! 'running 0 9 600 3)
  (check (shown? "ui-form-row" "4:00 a kilometre"))
  (test-user:press! "C-c C-c")
  (wait "training-limits" "since"))

(test "the form marks what it cannot read"
  (test-user:press! "t")
  (wait "ui-form-row" "Time for each kilometre")
  (test-user:press! "C-a")
  (test-user:press! "C-k")
  (test-user:type! "fast")
  (wait "ui-form-row" "Not minutes and seconds")
  (test-user:press! "C-c C-k")
  (test-user:type! "y")
  (wait "training-limits" "since"))

(test "a workout deleted leaves the page by itself, and the range chosen is remembered"
  (check (shown? "training-workout" "from effort 6"))
  (activities/store:delete! weights)
  (test-runner:wait-until (lambda () (not (shown? "training-workout" "from effort 6"))))
  (test-user:press! "r")
  (test-runner:wait-until (lambda () (eq? '6-months (training/page:range)))))
