#!tuna
(plugin (calendar-test sides))
(import (calendar store) (calendar event) (calendar accounts) (calendar sync) (calendar-test server) (calendar-test account)
        (calendar-test events) (sqlite) (test-runner) (test-user) (buffers) (document)
        (only (datetime) make-plain-date))

(define %server #f)

(define (server) "Returns the server start! started." %server)

(define (attach! server)
  "Takes SERVER, one another process started, as the one the account is on."
  (set! %server server))

(define (start!)
  "Starts the server the account is on, and reads the calendar."
  (set! %server (calendar-test/server:start!))
  (calendar/store:open!))

(define (sync!) (calendar-test/account:sync!))

(define (mode! key value) (calendar-test/server:mode! %server key value))
(define (log) (calendar-test/server:requests %server))
(define (clear!) (calendar-test/server:clear-log! %server))

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (count-of method) (length (filter (lambda (line) (contains? line (string-append method " "))) (log))))
(define (writes) (+ (count-of "PUT") (count-of "DELETE")))

(define (said? message)
  (let* ([b (buffers:find "*Messages*")] [doc (buffers:document b)])
    (contains? (document:text doc 0 (document:length doc)) message)))

(define (fresh!)
  "Gives an empty server and a computer that knows nothing but the account."
  (for-each calendar/accounts:remove! (calendar/store:synced-accounts))
  (calendar-test/server:up! %server)
  (calendar-test/account:two-calendars! %server)
  (calendar-test/account:add! %server)
  (sync!)
  (clear!))

(define (with-sent! events)
  "As fresh!, with each of EVENTS, a title and a day of March, in Work on both sides."
  (fresh!)
  (for-each (lambda (e) (make! (car e) 3 (cdr e) 9)) events)
  (sync!)
  (unless (eq? #t (agreement %server)) (error 'calendar-test/sides:with-sent! "not agreed" (agreement %server)))
  (clear!))

(define (calendar-named name)
  (find (lambda (c) (string=? name (calendar/store:calendar-name c))) (calendar/store:calendars)))

(define (work) (calendar/store:calendar-id (calendar-named "Work")))

(define (%found title)
  (find (lambda (o) (string=? title (calendar/store:occurrence-title o)))
    (calendar/store:events (make-plain-date 2027 1 1) (make-plain-date 2028 1 1))))

(define (id title)
  "Returns the number of the event of TITLE that shows."
  (let ([o (%found title)])
    (unless o (error 'calendar-test/sides:id "no such event" title))
    (car (calendar/store:occurrence-ref o))))

(define (data title) (calendar/store:data (id title)))

(define (state title)
  "Returns how the event of TITLE is marked: #f, waiting, refused or conflict."
  (calendar/store:occurrence-state (%found title)))

(define (make! title month day hour)
  "Adds to Work, as the user does, an event of TITLE."
  (calendar/store:add! (work)
    (calendar-test/events:data title (calendar-test/events:at month day hour 0) (calendar-test/events:at month day (+ hour 1) 0))))

(define (%lines text)
  (let loop ([i 0] [start 0] [out '()])
    (cond
      [(= i (string-length text)) (reverse (if (= i start) out (cons (substring text start i) out)))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) out))]
      [else (loop (+ i 1) start out)])))

(define (%property-of line)
  (let loop ([i 0])
    (if (or (= i (string-length line)) (memv (string-ref line i) '(#\: #\;)))
        (substring line 0 i)
        (loop (+ i 1)))))

(define (with-line text name line)
  "Returns the iCalendar TEXT, a string, with LINE in place of the line of the property NAME, or before END:VEVENT."
  (let ([lines (%lines text)])
    (define (end? l) (and (>= (string-length l) 10) (string=? "END:VEVENT" (substring l 0 10))))
    (define placed? (exists (lambda (l) (string=? name (%property-of l))) lines))
    (apply string-append
      (map (lambda (l)
             (cond
               [(string=? name (%property-of l)) (if line (string-append line "\n") "")]
               [(and (not placed?) line (end? l)) (string-append line "\n" l "\n")]
               [else (string-append l "\n")]))
        lines))))

(define (%plain text) (list->string (remv #\return (string->list text))))

(define (edit! title name line)
  "Writes LINE as the property NAME of the event of TITLE, as the user does."
  (let ([seen (data title)])
    (calendar/store:change! (id title) seen (string->utf8 (with-line (utf8->string seen) name line)))))

(define (rename! title new) (edit! title "SUMMARY" (string-append "SUMMARY:" new)))

(define (delete! title) (calendar/store:remove! (id title) (data title)))

(define (names server) (calendar-test/server:names server "work"))

(define (server-titles)
  "Returns the titles the server holds in Work, in order."
  (%server-titles %server))

(define (server-text server name)
  (let ([text (calendar-test/server:text server "work" name)])
    (and text (%plain text))))

(define (server-change! title name line)
  "Writes LINE as the property NAME of the event of TITLE on the server, as another program does."
  (let ([at (find (lambda (n) (string=? title (%title-of (server-text %server n)))) (names %server))])
    (unless at (error 'calendar-test/sides:server-change! "not on the server" title))
    (calendar-test/server:event! %server "work" at (with-line (server-text %server at) name line))))

(define (server-delete! title)
  "Deletes the event of TITLE on the server, as another program does."
  (let ([at (find (lambda (n) (string=? title (%title-of (server-text %server n)))) (names %server))])
    (calendar-test/server:gone! %server "work" at)))

(define (%title-of text)
  (let ([line (find (lambda (l) (string=? "SUMMARY" (%property-of l))) (%lines text))])
    (if line (substring line 8 (string-length line)) "")))

(define (%server-titles server)
  (list-sort string<? (map (lambda (name) (%title-of (server-text server name))) (names server))))

(define (rows)
  "Returns what this computer holds of each event of Work: its name, data, base, sent and problem."
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (let ([rows (sqlite-rows db "select r.name, r.data, r.base, r.sent, r.problem from resource r
                                   join calendar c on c.id = r.calendar where c.name = 'Work' order by r.name")])
      (sqlite-close db)
      rows)))

(define (titles)
  "Returns the titles this computer shows of Work, in order."
  (list-sort string<?
    (map calendar/store:occurrence-title
      (filter (lambda (o) (string=? "Work" (calendar/store:calendar-name (calendar/store:occurrence-calendar o))))
        (calendar/store:events (make-plain-date 2027 1 1) (make-plain-date 2028 1 1))))))

(define (agreement server)
  "Returns #t when nothing waits and the server holds each event of Work this computer does, byte for byte but for line ends, and no other; else what differs."
  (let ([rows (rows)] [there (names server)])
    (cond
      [(exists (lambda (row) (or (vector-ref row 3) (vector-ref row 4))) rows)
       (list 'waiting (map (lambda (row) (list (vector-ref row 0) (and (vector-ref row 3) 'sent) (vector-ref row 4))) rows))]
      [(not (equal? (map (lambda (row) (vector-ref row 0)) rows) (list-sort string<? there)))
       (list 'names (map (lambda (row) (vector-ref row 0)) rows) there)]
      [else
       (let ([differ (filter (lambda (row)
                               (not (and (vector-ref row 1) (vector-ref row 2)
                                         (equal? (utf8->string (vector-ref row 1)) (server-text server (vector-ref row 0)))
                                         (equal? (vector-ref row 1) (vector-ref row 2)))))
                       rows)])
         (if (null? differ)
             #t
             (list 'differ (map (lambda (row)
                                  (list (vector-ref row 0) (and (vector-ref row 1) (utf8->string (vector-ref row 1)))
                                    (server-text server (vector-ref row 0))))
                             differ))))])))

