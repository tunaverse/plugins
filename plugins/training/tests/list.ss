#!tuna
(import (tuna) (test) (test-runner) (test-user) (tables) (activities store) (training) (training model) (training figures)
        (buffers) (document) (layout) (minibuffer) (completion) (command-picker) (editing))

(tables:set! activities/store:formats "lst"
  (activities/store:file-format (lambda (bytes) (read (open-input-string (utf8->string bytes)))) 1))

(define today (date->day (training/model:today)))

(define (record! sport ago seconds metres-a-second)
  (let ([path (format "~a/~a-~a.lst" (getenv "HOME") sport ago)]
        [times (iota (+ seconds 1))])
    (call-with-output-file path
      (lambda (p)
        (write `(((sport . ,sport) (start . ,(+ (* 86400 (- today ago)) 36000)) (zone . "+00:00")
                  (series (time . ,(list->vector times))
                          ,@(if metres-a-second
                                `((distance . ,(list->vector (map (lambda (t) (* metres-a-second t)) times))))
                                '()))))
          p))
      'replace)
    (car (activities/store:outcome-activities (activities/store:import-file! path)))))

(define (shown)
  (let ([b (buffers:find "*Training*")])
    (buffers:text-between (buffers:document b) 0 (document:length (buffers:document b)))))

(define (contains? text part)
  (let ([n (string-length text)] [k (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i k) n) (or (string=? part (substring text i (+ i k))) (loop (+ i 1)))))))

(define (wait-shown part) (test-runner:wait-until (lambda () (contains? (shown) part))))

(define (row part)
  (find (lambda (e) (contains? (test-user:element-text e) part))
    (reverse (test-user:elements (test-user:screen) "ui-section-heading"))))

(define strength #f)

(test "the list follows what is imported"
  (test-user:press! "M-x")
  (test-user:type! "training:show")
  (test-user:press! "RET")
  (wait-shown "No workouts yet")
  (record! 'running 2 1800 3)
  (wait-shown "load 50 from pace")
  (set! strength (record! 'strength 1 3600 #f))
  (wait-shown "no load: nothing to work it from")
  (check (contains? (shown) "Running threshold pace: 5:33 /km, estimated")))

(test "a threshold and an effort given in the list change it"
  (test-user:press! "t")
  (test-user:type! "Running threshold pace")
  (test-user:press! "RET")
  (test-user:type! "4:00")
  (test-user:press! "RET")
  (test-user:press! "C-a")
  (test-user:press! "C-k")
  (test-user:type! (day->date (- today 3)))
  (test-user:press! "RET")
  (wait-shown "Running threshold pace: 4:00 /km, from")
  (wait-shown "load 26 from pace")
  (test-user:click-element! (row "Strength  "))
  (test-user:press! "e")
  (test-user:type! "5")
  (test-user:press! "RET")
  (wait-shown "effort 5  load 60 from effort"))

(test "a workout deleted leaves the list by itself"
  (activities/store:delete! strength)
  (test-runner:wait-until (lambda () (not (contains? (shown) "Strength")))))
