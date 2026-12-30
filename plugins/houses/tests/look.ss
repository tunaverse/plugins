#!tuna
(import (tuna) (test) (test-runner) (hooks) (options) (houses city) (houses county) (houses store) (houses zillow)
        (houses look) (houses-test fixtures))

(define progressed 0)
(define outcomes '())
(hooks:add! houses/look:progressed (lambda () (set! progressed (+ progressed 1))))
(hooks:add! houses/look:finished (lambda (outcome) (set! outcomes (cons outcome outcomes))))

;; The county's file is refused: nothing listens on port 1.
(options:set! houses/county:download-address "http://127.0.0.1:1/All.ZIP")

(override-set! houses/city:send (houses-test/fixtures:city-service '()))
(override-set! houses/zillow:fetch-photo (lambda (url) (string->utf8 url)))

(define homes
  (map (lambda (i) (houses-test/fixtures:home i (format "~a N Birch Ln" (+ 10 (* 2 i))) (+ 200000 (* 1000 i))))
    '(1 2 3 4 5 6)))

(define (service homes)
  (houses-test/fixtures:search-service homes 4 (lambda (lowest highest asked) (void))))

(define (finish! task)
  (let ([before (length outcomes)])
    (join-task task)
    (test-runner:wait-until (lambda () (> (length outcomes) before)))
    (let ([outcome (car outcomes)])
      (list (houses/look:outcome-found outcome) (houses/look:outcome-new outcome)
            (houses/look:outcome-different outcome) (houses/look:outcome-gone outcome)
            (houses/look:outcome-whole? outcome) (length (houses/look:outcome-failures outcome))))))

(define (failures) (apply string-append (houses/look:outcome-failures (car outcomes))))

(define (says? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (statuses) (map houses/store:home-status (houses/store:homes)))

(test "a look stores what Zillow returned, also when the county file cannot be had"
  (override-set! houses/zillow:send (service homes))
  (check-equal? '(6 6 0 0 #t 1) (finish! (houses/look:look!)))
  (check (says? (failures) "county file could not be downloaded"))
  (check-equal? 6 (length (houses/store:homes)))
  (check-equal? #f (houses/county:ready?))
  (check-equal? #f (houses/look:running))
  (check (> progressed 0)))

(test "one look runs at a time, off the main thread, and the stored homes are read meanwhile"
  (let ([answer (service homes)]
        [release? #f])
    (houses/county:build! (houses-test/fixtures:small-county! (houses-test/fixtures:path "All.ZIP")))
    (override-set! houses/zillow:send
      (lambda (body)
        (let loop ()
          (unless release?
            (sleep (make-time 'time-duration 10000000 0))
            (loop)))
        (answer body)))
    (let ([task (houses/look:look!)])
      (check (houses/look:running))
      (check-equal? #f (houses/look:look!))
      (check-equal? #f (houses/look:fetch-county!))
      (check-equal? 6 (length (houses/store:homes)))
      (set! release? #t)
      (check-equal? '(6 0 0 0 #t 0) (finish! task)))))

(test "a look that fails partway marks nothing gone"
  (let ([answer (service (cdr homes))]
        [requests 0])
    (override-set! houses/zillow:send
      (lambda (body)
        (set! requests (+ requests 1))
        (if (= requests 1) (answer body) (values 403 "Forbidden"))))
    (check-equal? '(4 0 0 0 #f 1) (finish! (houses/look:look!)))
    (check (says? (failures) "Zillow refused (HTTP 403)"))
    (check-equal? (make-list 6 "active") (statuses)))
  (override-set! houses/zillow:send (service (cdr homes)))
  (check-equal? '(5 0 0 1 #t 0) (finish! (houses/look:look!)))
  (check-equal? (cons "not listed" (make-list 5 "active")) (statuses)))

(test "a county file that cannot be fetched says so and leaves the one in use"
  (check-equal? '(#f #f #f #f #f 1) (finish! (houses/look:fetch-county!)))
  (check (says? (failures) "county file could not be downloaded"))
  (check (houses/county:ready?)))

(test "a photo that cannot be copied leaves the others to be copied, and is told"
  (let ([asked 0]
        [new (map (lambda (i) (houses-test/fixtures:home i (format "~a N Birch Ln" (+ 10 (* 2 i))) (+ 200000 (* 1000 i))))
               '(11 12 13))])
    (override-set! houses/zillow:fetch-photo
      (lambda (url)
        (set! asked (+ asked 1))
        (when (= asked 1) (errorf 'houses/zillow "Zillow refused a photo (HTTP ~a)" 404))
        (string->utf8 url)))
    (override-set! houses/zillow:send (service (append (cdr homes) new)))
    (check-equal? '(8 3 0 0 #t 1) (finish! (houses/look:look!)))
    (check-equal? "1 of 3 photos could not be copied: Zillow refused a photo (HTTP 404)" (failures))
    (check-equal? 3 asked)
    (check-equal? 2 (length (filter (lambda (zpid) (file-exists? (houses/store:photo-file zpid))) '(11 12 13))))))
