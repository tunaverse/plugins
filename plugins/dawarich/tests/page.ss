#!tuna
(import (tuna) (test) (test-runner) (test-user) (dawarich) (dawarich account) (dawarich-test server) (processes)
        (buffers) (options) (document) (views) (layout) (json) (command-picker) (completion) (minibuffer) (echo-area)
        (only (datetime) current-instant instant->zoned-date-time time-zone zoned-date-time->plain-date format-date-time))

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

;; Dawarich's times are shown as it gives them, in whatever zone this computer is.
(putenv "TZ" "Asia/Tokyo")

(define server (dawarich-test/server:start!))
(define address (dawarich-test/server:address server))
(define key dawarich-test/server:key)

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (press! keys) (test-user:press! keys))
(define (type! text) (test-user:type! text))
(define (wait-until thunk) (test-runner:wait-until (lambda () (test-user:settle) (thunk))))

(define (elements class) (test-user:elements (test-user:screen) class))
(define (texts class) (map test-user:element-text (elements class)))
(define (text-of class) (let ([found (texts class)]) (if (null? found) "" (car found))))

(define (command! name) (press! "M-x") (type! name) (press! "RET"))

(define (answer! prefix text)
  (wait-until (lambda () (contains? (text-of "minibuffer-question") prefix)))
  (type! text)
  (press! "RET"))

(define (said) (text-of "echo-area-message"))

(define (date) (text-of "dawarich-date"))
(define (note) (text-of "dawarich-note"))
(define (rows) (texts "dawarich-row"))

(define (shown! day)
  (wait-until (lambda () (and (string=? day (date)) (not (contains? (note) "Asking"))))))

(define (map-element)
  (let ([found (filter (lambda (e) (test-user:element-attribute e "tracks"))
                 (test-user:elements-with (test-user:screen) "tracks"))])
    (and (pair? found) (car found))))

(define (map-counts)
  "Returns how many tracks and points the map drawn has, or #f when none is drawn."
  (let ([m (map-element)])
    (and m
         (map (lambda (name) (vector-length (bytevector->json (string->utf8 (test-user:element-attribute m name)))))
           '("tracks" "points")))))

(define (click-button! label)
  (test-user:click-element!
    (find (lambda (e) (string=? label (test-user:element-text e))) (elements "ui-button")))
  (test-user:settle))

(define (buffer-texts)
  (map (lambda (b)
         (let ([doc (buffers:document b)])
           (buffers:text-between doc 0 (document:length doc))))
    (buffers:all)))

(define (no-key-anywhere?)
  (not (or (contains? (format "~s" (test-user:screen)) key)
           (exists (lambda (text) (contains? text key)) (buffer-texts)))))

(define thursday "Thursday 18 June 2026")

(test "the first run asks for the address and the key, which it does not show, and keeps neither when Dawarich refuses"
  (command! "dawarich:dawarich")
  (answer! "Dawarich address" address)
  (wait-until (lambda () (contains? (text-of "minibuffer-question") "API key")))
  (type! "a-wrong-key")
  (check-equal? #f (contains? (format "~s" (test-user:screen)) "a-wrong-key"))
  (press! "RET")
  (wait-until (lambda () (contains? (said) "refused")))
  (check-equal? "Dawarich refused the API key, so nothing was kept" (said))
  (check-equal? #f (file-exists? (dawarich/account:path)))
  (check-equal? #f (exists (lambda (text) (contains? text "a-wrong-key")) (buffer-texts))))

(test "a key Dawarich takes is kept in a file of mode 600, and the latest day with a trip opens"
  (command! "dawarich:dawarich")
  (answer! "Dawarich address" address)
  (wait-until (lambda () (contains? (text-of "minibuffer-question") "API key")))
  (type! key)
  (check (no-key-anywhere?))
  (press! "RET")
  (shown! thursday)
  (check-equal? #o600 (bitwise-and (get-mode (dawarich/account:path)) #o777))
  (let-values ([(kept-address kept-key) (dawarich/account:saved-account)])
    (check-equal? address kept-address)
    (check-equal? key kept-key))
  (check-equal? "14.0 mi  ·  5 stops" (text-of "dawarich-total"))
  (check-equal? "" (note))
  (check-equal? '(4 5) (map-counts))
  (check (no-key-anywhere?)))

(test "the rows are the day's stops and trips, in Dawarich's times, a stop with no name an unnamed place"
  (check-equal?
    '("22:10StopUnnamed placesince 17 June9 h 30"
      "07:40Drive6.1 mi22 min"
      "08:02StopRivoli Café3 h 10"
      "11:12Walk0.9 mi18 min"
      "11:30StopUnnamed placelow confidence1 h 15"
      "12:45Drive5.0 mi15 min moving"
      "14:00StopPrint works4 h 00"
      "18:00Cycle2.0 mi25 min"
      "18:25StopUnnamed place13 h 35")
    (rows)))

(test "RET shows the row at point alone on the map, n and p move, and 0 brings the whole day back"
  (press! "RET")
  (check-equal? '(0 1) (map-counts))
  (press! "n RET")
  (check-equal? '(1 0) (map-counts))
  (press! "n n n RET")
  (check-equal? '(0 1) (map-counts))
  (press! "p RET")
  (check-equal? '(1 0) (map-counts))
  (press! "0")
  (check-equal? '(4 5) (map-counts)))

(test "a click on a row shows it alone, and Whole day the day"
  (test-user:click-element! (list-ref (elements "dawarich-row") 2))
  (test-user:settle)
  (check-equal? '(0 1) (map-counts))
  (click-button! "Whole day")
  (check-equal? '(4 5) (map-counts)))

(test "f and b change the day, a week at a time with C-u 7, and a day with nothing says so"
  (press! "f")
  (shown! "Friday 19 June 2026")
  (check-equal? '("18:25StopUnnamed placesince 18 June13 h 35") (rows))
  (check-equal? "1 stop" (text-of "dawarich-total"))
  (press! "f")
  (shown! "Saturday 20 June 2026")
  (check-equal? "Nothing recorded on this day" (note))
  (check-equal? '() (rows))
  (check-equal? #f (map-counts))
  (press! "b b")
  (shown! thursday)
  (check-equal? 9 (length (rows)))
  (press! "C-u 7 b")
  (shown! "Thursday 11 June 2026")
  (press! "C-u 7 f")
  (shown! thursday))

(test "j takes a date, and . is today in Dawarich's time zone"
  (press! "j")
  (answer! "Date" "2026-06-17")
  (shown! "Wednesday 17 June 2026")
  (check-equal? "00:20" (substring (cadr (rows)) 0 5))
  (press! "j")
  (answer! "Date" "June 5")
  (check-equal? "June 5 is not a date such as 2026-06-18" (said))
  (check-equal? "Wednesday 17 June 2026" (date))
  (press! ".")
  (shown! (format-date-time "%A %-d %B %Y"
            (zoned-date-time->plain-date (instant->zoned-date-time (current-instant) (time-zone "Europe/Lisbon")))))
  (check-equal? "Nothing recorded on this day" (note)))

(test "the buttons do what the keys do"
  (click-button! "Date…")
  (answer! "Date" "2026-06-18")
  (shown! thursday)
  (click-button! "◀ Previous")
  (shown! "Wednesday 17 June 2026")
  (click-button! "Next ▶")
  (shown! thursday)
  (click-button! "Today")
  (wait-until (lambda () (string=? "Nothing recorded on this day" (note))))
  (click-button! "Date…")
  (answer! "Date" "2026-06-18")
  (shown! thursday))

(test "g and Reload ask Dawarich again"
  (dawarich-test/server:reset! server)
  (press! "g")
  (shown! thursday)
  (let ([asked (length (dawarich-test/server:requests server))])
    (check (> asked 0))
    (click-button! "Reload")
    (shown! thursday)
    (check-equal? (* 2 asked) (length (dawarich-test/server:requests server)))))

(test "a reply that comes after another day has been asked for is dropped"
  (dawarich-test/server:mode! server "hold" "end_at=2026-06-17")
  (press! "b")
  (dawarich-test/server:wait-held! server)
  (check-equal? "Wednesday 17 June 2026" (date))
  (check-equal? "Asking Dawarich…" (note))
  (press! "f")
  (shown! thursday)
  (dawarich-test/server:release! server)
  ;; The held request's day goes on to its tracks; give its reply time to
  ;; arrive after that.
  (wait-until (lambda ()
                (exists (lambda (line) (contains? line "tracks?page=1&start_at=2026-06-17"))
                  (dawarich-test/server:requests server))))
  (join-task (fork-task (lambda (restore) (sleep (make-time 'time-duration 0 1)))))
  (test-user:settle)
  (check-equal? thursday (date))
  (check-equal? 9 (length (rows))))

(test "opening it again asks nothing, and shows the latest day"
  (press! "j")
  (answer! "Date" "2026-06-10")
  (shown! "Wednesday 10 June 2026")
  (buffers:kill! (views:buffer (layout:selected-view)))
  (command! "dawarich:dawarich")
  (shown! thursday))

(test "a key Dawarich stops taking is told, and set-account keeps another only when it is taken"
  (dawarich-test/server:mode! server "status" "401")
  (press! "g")
  (wait-until (lambda () (contains? (note) "refused")))
  (check-equal? "Dawarich refused the API key. M-x dawarich:set-account takes another" (note))
  (command! "dawarich:set-account")
  (answer! "Dawarich address (default" "")
  (answer! "API key" "another-key")
  (wait-until (lambda () (contains? (said) "nothing was kept")))
  (let-values ([(kept-address kept-key) (dawarich/account:saved-account)])
    (check-equal? key kept-key))
  (dawarich-test/server:reset! server)
  (command! "dawarich:set-account")
  (answer! "Dawarich address (default" "")
  (answer! "API key" key)
  (shown! thursday))

(test "the options give the account in place of the kept one, and the page says what is wrong with them"
  (define file (string-append (getenv "HOME") "/dawarich-key"))
  (define (write-key! text mode)
    (call-with-output-file file (lambda (port) (put-string port text)) 'truncate)
    (chmod file mode))
  (define (note-after-g! part)
    (press! "g")
    (wait-until (lambda () (contains? (note) part)))
    (note))
  (delete-file (dawarich/account:path))
  (options:set! dawarich:address address)
  (check-equal? "Only one of dawarich:address and dawarich:key is set, and both are needed. g asks again" (note-after-g! "Only one"))
  (options:set! dawarich:key '(file "~/dawarich-key"))
  (check-equal? "The key file ~/dawarich-key cannot be read. g asks again" (note-after-g! "cannot be read"))
  (write-key! (string-append key "\n") #o644)
  (check-equal? "Others can open the key file ~/dawarich-key: make its mode 600. g asks again" (note-after-g! "Others"))
  (write-key! "\n" #o600)
  (check-equal? "The key file ~/dawarich-key holds no API key. g asks again" (note-after-g! "holds no"))
  (write-key! "a-wrong-key\n" #o600)
  (check-equal? "Dawarich refused the API key. Put another in ~/dawarich-key, then g" (note-after-g! "refused"))
  (write-key! (string-append key "\n") #o600)
  (buffers:kill! (views:buffer (layout:selected-view)))
  (command! "dawarich:dawarich")
  (shown! thursday)
  (command! "dawarich:set-account")
  (wait-until (lambda () (contains? (said) "Your configuration gives the account")))
  (check-equal? #f (file-exists? (dawarich/account:path)))
  (check (no-key-anywhere?)))

(test "with Dawarich stopped the page says it cannot be reached, and Tuna answers"
  (dawarich-test/server:stop! server)
  (press! "g")
  (wait-until (lambda () (contains? (note) "cannot be reached")))
  (check-equal? "Dawarich cannot be reached at 127.0.0.1. g asks again" (note))
  (check-equal? '() (rows))
  (press! "f")
  (wait-until (lambda () (and (string=? "Friday 19 June 2026" (date)) (contains? (note) "cannot be reached"))))
  (check (no-key-anywhere?)))
