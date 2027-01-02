#!tuna
(import (tuna) (test) (test-runner) (test-user) (health) (health data) (health measure) (health series) (health days) (health text) (health store) (health receiver) (on-thread) (tables) (options)
        (minibuffer) (completion) (command-picker) (echo-area) (layout-split) (status-line))

(options:set! health/receiver:port (+ 20000 (mod (get-process-id) 20000)))
(tables:set! health/receiver:sources "/made-up"
  (health/receiver:source "Made up" "Made up app" (lambda (body) #f) (lambda (url secret) "madeup://")))

(define (shows? text)
  (let ([screen (test-user:element-text (test-user:screen))] [n (string-length text)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length screen))
           (or (string=? text (substring screen i (+ i n))) (loop (+ i 1)))))))

(define (wait-for text)
  (test-runner:wait-until (lambda () (test-user:settle) (shows? text)) (lambda () text)))

(define (run! command)
  (test-user:press! "M-x")
  (test-user:type! command)
  (test-user:press! "RET"))

(define now (* 1000 (time-second (current-time 'time-utc))))
(define (days-ago n) (- now (* n 86400000)))

(define delivered 0)

(define (deliver! . samples)
  (set! delivered (+ delivered 1))
  (let ([phone (car (health/store:phones))])
    (on-thread:call
      (lambda ()
        (health/store:deliver! (health/store:phone-id phone) (string->utf8 (number->string delivered))
          (health/store:delivery delivered delivered #f samples '() '()))))))

(define (sample type uid start . options) (health/store:sample type uid start options))

(test "the overview of nothing offers to pair a phone"
  (run! "health:show")
  (wait-for "No data yet")
  (wait-for "Pair a phone"))

(test "the pairing page shows a phone that has sent, and offers to pair another"
  (run! "health:pair-phone")
  (wait-for "Pair this phone")
  (check-equal? '("Copy" "Copy") (map test-user:element-text (test-user:elements-with (test-user:screen) "data-copies")))
  (deliver! (sample "made_up" "one" (days-ago 1) '(number . 7)))
  (wait-for "Paired phones")
  (wait-for "Pair another phone"))

(test "the overview draws each type, and a key opens the one at point, changes its time and leaves it"
  (deliver! (sample "steps" "a" (days-ago 1) '(number . 4321) '(app . "watch"))
            (sample "weight" "w" (days-ago 2) '(number . 71) '(unit . "kg")))
  (run! "health:show")
  (wait-for "Steps")
  (wait-for "4,321")
  (wait-for "Weight")
  (wait-for "Made up")
  (test-user:press! "RET")
  (wait-for "steps a day")
  (test-user:press! "d")
  (wait-for "4,321")
  (test-user:press! "q")
  (wait-for "Made up")
  (test-user:press! "n")
  (test-user:press! "RET")
  (wait-for "71.0"))

(define (click-text! class text)
  (test-user:click-element!
    (find (lambda (e) (string=? (test-user:element-text e) text)) (test-user:elements (test-user:screen) class))))

(test "the newest year ends today, b and f go by whole years, and a year in Every day is the calendar's"
  (define first (- (today) 800))
  (define (year-label at)
    (let-values ([(from to) (span-bounds 'year at #f first (today))])
      (span-label 'year from to)))
  (define year-before
    (let-values ([(from to) (span-bounds 'year (today) #f first (today))])
      (year-label (- from 1))))
  (deliver! (sample "steps" "long" (days-ago 800) '(number . 5) '(app . "watch")))
  (run! "health:show")
  (wait-for "Last synced")
  (test-user:click-element! (car (test-user:elements-with (test-user:screen) "data-row")))
  (test-user:press! "y")
  (wait-for (year-label (today)))
  (test-user:press! "b")
  (wait-for year-before)
  (test-user:press! "f")
  (wait-for (year-label (today)))
  (let ([year (number->string (day-year first))])
    (click-text! "health-link" year)
    (wait-for (string-append "1 Jan – 31 Dec " year))))

(define (ids prefix)
  (filter (lambda (id) (and id (> (string-length id) (string-length prefix))
                            (string=? prefix (substring id 0 (string-length prefix)))))
    (map (lambda (e) (test-user:element-attribute e "id"))
      (test-user:elements-with (test-user:screen) "src"))))

(test "a click in a view that is not selected acts there"
  (run! "health:show")
  (wait-for "Steps")
  (run! "layout-split:split-right")
  (test-runner:wait-until (lambda () (test-user:settle) (= 2 (length (ids "health-overview-")))))
  (let ([views (ids "health-overview-")])
    (test-user:click-element! (car (reverse (test-user:elements-with (test-user:screen) "data-row"))))
    (test-runner:wait-until (lambda () (test-user:settle) (= 1 (length (ids "health-measure-")))))
    (check-equal? (list (car views)) (ids "health-overview-"))
    (check-equal? (string-append "health-measure-" (substring (cadr views) 16 (string-length (cadr views))))
      (car (ids "health-measure-")))))

(test "a drawing asked for before a newer one is not shown"
  (let ([b (health/measure:make "*stale*" "steps" "Steps")])
    (health/measure:fill! b (health/data:read! #f) "steps" 'year (today) #f (today) (lambda () #f))
    (check (not (health/measure:filled? b)))
    (health/measure:fill! b (health/data:read! #f) "steps" 'year (today) #f (today) (lambda () #t))
    (check (health/measure:filled? b))
    (health/measure:forget! b)))
