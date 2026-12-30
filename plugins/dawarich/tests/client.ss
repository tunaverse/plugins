#!tuna
(import (tuna) (test) (test-runner) (dawarich client) (dawarich-test server) (processes)
        (only (datetime) iso8601->plain-date plain-date->iso8601))

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define server (dawarich-test/server:start!))
(define address (dawarich-test/server:address server))
(define key dawarich-test/server:key)

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (words c) (call-with-string-output-port (lambda (port) (display-condition c port))))

(define (day date) (dawarich/client:fetch-day address key (iso8601->plain-date date)))

(define (starts entries) (map (lambda (e) (substring (dawarich/client:entry-start e) 11 16)) entries))

(define (near? a b) (< (abs (- a b)) 1e-6))

(define (failure thunk)
  (guard (c [(dawarich/client:failure? c)
             (check (not (contains? (words c) key)))
             (dawarich/client:failure-kind c)])
    (thunk)
    'none))

(test "an address is https unless it is this computer's, and holds no user, query or fragment"
  (check-equal? "https://dawarich.example" (dawarich/client:server-url "dawarich.example/"))
  (check-equal? "https://dawarich.example/sub" (dawarich/client:server-url "https://dawarich.example/sub//"))
  (check-equal? "http://127.0.0.1:3000" (dawarich/client:server-url "http://127.0.0.1:3000"))
  (check-equal? #f (dawarich/client:server-url "http://dawarich.example"))
  (check-equal? #f (dawarich/client:server-url "ftp://dawarich.example"))
  (check-equal? #f (dawarich/client:server-url "https://me:secret@dawarich.example"))
  (check-equal? #f (dawarich/client:server-url "https://dawarich.example/?api_key=x")))

(test "a key that could add a line to a request is none"
  (check (dawarich/client:usable-key? key))
  (check-equal? #f (dawarich/client:usable-key? ""))
  (check-equal? #f (dawarich/client:usable-key? "a b"))
  (check-equal? #f (dawarich/client:usable-key? "a\r\nX: y")))

(test "a key Dawarich takes gives its time zone, and another is refused"
  (check-equal? "Europe/Lisbon" (dawarich/client:check address key))
  (check-equal? 'refused (failure (lambda () (dawarich/client:check address "another-key")))))

(test "the latest day with a trip passes over the tracks Dawarich leaves out of a day"
  (check-equal? "2026-06-18" (plain-date->iso8601 (dawarich/client:latest-date address key))))

(test "a day holds its stops and trips in order, the stop that began the evening before among them"
  (let* ([this (day "2026-06-18")]
         [entries (dawarich/client:day-entries this)])
    (check-equal? '("22:10" "07:40" "08:02" "11:12" "11:30" "12:45" "14:00" "18:00" "18:25") (starts entries))
    (check-equal? '(stop trip stop trip stop trip stop trip stop) (map dawarich/client:entry-kind entries))
    (check-equal? "mi" (dawarich/client:day-unit this))
    (check (near? 14.0 (dawarich/client:day-distance this)))
    (check-equal? "2026-06-17" (dawarich/client:entry-since (car entries)))
    (check-equal? '(#f "driving" #f "walking" #f "driving" #f "cycling" #f) (map dawarich/client:entry-mode entries))))

(test "a stop has its place's or area's name and position, and otherwise none and the mean of its points"
  (let ([entries (dawarich/client:day-entries (day "2026-06-18"))])
    (define (stop i) (list-ref entries i))
    (check-equal? "Rivoli Café" (dawarich/client:entry-name (stop 2)))
    (check-equal? "Print works" (dawarich/client:entry-name (stop 6)))
    (check-equal? #f (dawarich/client:entry-name (stop 4)))
    (check-equal? '(#t #f #f) (map (lambda (i) (dawarich/client:entry-doubted? (stop i))) '(4 6 8)))
    (check (near? -9.1470 (car (dawarich/client:entry-position (stop 4)))))
    (check (near? 38.7190 (cdr (dawarich/client:entry-position (stop 4)))))
    ;; Minutes in Dawarich's reply.
    (check-equal? (* 190 60) (dawarich/client:entry-seconds (stop 2)))))

(test "a trip has its line, and its time in seconds"
  (let ([drive (list-ref (dawarich/client:day-entries (day "2026-06-18")) 1)])
    (check-equal? (* 22 60) (dawarich/client:entry-seconds drive))
    (check-equal? 1200 (dawarich/client:entry-moving-seconds drive))
    (check (near? 6.1 (dawarich/client:entry-distance drive)))
    (check-equal? 7 (length (car (dawarich/client:entry-line drive))))))

(test "a trip over midnight is the second day's too, with that day's share"
  (let ([carried (car (dawarich/client:day-entries (day "2026-06-17")))])
    (check-equal? 'trip (dawarich/client:entry-kind carried))
    (check-equal? "2026-06-16" (dawarich/client:entry-since carried))
    (check-equal? 1200 (dawarich/client:entry-seconds carried))))

(test "a day with nothing has no entries, and a stop with no points no position"
  (check-equal? '() (dawarich/client:day-entries (day "2026-06-05")))
  (check-equal? #f (dawarich/client:entry-position (car (dawarich/client:day-entries (day "2026-06-10"))))))

(test "points and tracks that come in pages are all read"
  (dawarich-test/server:reset! server)
  (dawarich-test/server:mode! server "page_size" "3")
  (let ([entries (dawarich/client:day-entries (day "2026-06-18"))])
    (check-equal? 9 (length entries))
    (check (for-all (lambda (e) (or (eq? (dawarich/client:entry-kind e) 'stop) (pair? (dawarich/client:entry-line e)))) entries))
    (check (near? 38.7160 (cdr (dawarich/client:entry-position (list-ref entries 8))))))
  (check-equal? "2026-06-18" (plain-date->iso8601 (dawarich/client:latest-date address key)))
  (dawarich-test/server:reset! server))

(test "every request is a GET with the key in its header and nowhere else"
  (dawarich-test/server:reset! server)
  (day "2026-06-18")
  (dawarich/client:latest-date address key)
  (dawarich/client:today address key)
  (let ([requests (dawarich-test/server:requests server)])
    (check (pair? requests))
    (for-each (lambda (line)
                (check (contains? line "GET /api/v1/"))
                (check (contains? line " keyed"))
                (check (not (contains? line key)))
                (check (not (contains? line "distance_unit"))))
      requests)))

(test "a redirect is not followed, so the key reaches no other host"
  (dawarich-test/server:reset! server)
  (dawarich-test/server:mode! server "redirect" "http://localhost:1")
  (check-equal? 'redirect (failure (lambda () (day "2026-06-18"))))
  (check-equal? 1 (length (dawarich-test/server:requests server)))
  (dawarich-test/server:reset! server))

(test "an error, a damaged answer and no server are each told apart, in words without the key"
  (dawarich-test/server:mode! server "status" "500")
  (check-equal? 'status (failure (lambda () (day "2026-06-18"))))
  (dawarich-test/server:reset! server)
  (dawarich-test/server:mode! server "damaged" "<html>")
  (check-equal? 'damaged (failure (lambda () (day "2026-06-18"))))
  (dawarich-test/server:reset! server)
  (dawarich-test/server:mode! server "damaged" "{\"days\": 3}")
  (check-equal? 'damaged (failure (lambda () (day "2026-06-18"))))
  (dawarich-test/server:reset! server)
  (dawarich-test/server:stop! server)
  (check-equal? 'unreachable (failure (lambda () (day "2026-06-18")))))
