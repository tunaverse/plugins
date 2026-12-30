#!tuna
(import (tuna) (test) (test-runner) (sqlite) (calendar store) (calendar event) (calendar-test events)
        (options) (hooks) (only (datetime) make-plain-date zoned-date-time->plain-date-time plain-date-time->iso8601))

(options:set! calendar/store:zone "Europe/London")

(define data-folder (string-append (getenv "HOME") "/.local/share/tuna/calendar"))
(define (database) (calendar/store:database-path))

(define changes 0)
(hooks:add! calendar/store:changed (lambda () (set! changes (+ changes 1))))

(define (mode path) (bitwise-and (get-mode path) #o777))

(define day calendar-test/events:day)
(define at calendar-test/events:at)
(define add! calendar-test/events:add!)

(define march-10 (day 3 10))
(define march-11 (day 3 11))

(define (titles) (calendar-test/events:titles march-10 march-11))

(define (with-other proc)
  (let ([db (sqlite-open (database) (sqlite-open-options read-write))])
    (sqlite-set-busy-timeout! db 5000)
    (call-with-values (lambda () (proc db)) (lambda results (sqlite-close db) (apply values results)))))

(define (the-id ref) (car ref))

(test "the first use makes a database for the user alone, with the calendar on this computer"
  (calendar/store:open!)
  (check-equal? '(#o700 #o600) (list (mode data-folder) (mode (database))))
  (check-equal? '("On this computer") (map calendar/store:calendar-name (calendar/store:calendars))))

(define lunch (add! "Lunch" (at 3 10 12 0) (at 3 10 13 0)))

(test "an event added is kept and read back"
  (check-equal? '("Lunch") (titles))
  (check-equal? 12 (quotient (calendar/store:start-minute (car (calendar/store:events march-10 march-11))) 60))
  (test-runner:wait-until (lambda () (> changes 0))))

(test "an event is found by its ref, and not once it is gone"
  (check-equal? "Lunch" (calendar/store:occurrence-title (calendar/store:find-occurrence lunch march-10)))
  (check-equal? #f (calendar/store:find-occurrence (cons 999 "") march-10)))

(test "a change or removal of what has changed since it was read is refused, and nothing changes"
  (let* ([seen (calendar/store:data (the-id lunch))]
         [other (calendar-test/events:data "Brunch" (at 3 10 11 0) (at 3 10 12 0))])
    (calendar/store:change! (the-id lunch) seen other)
    (check-raises (lambda (c) (string=? "Lunch changed since; nothing was done" (calendar-test/events:reason c)))
      (calendar/store:change! (the-id lunch) seen (calendar-test/events:data "Third" (at 3 10 9 0) (at 3 10 10 0))))
    (check-raises (lambda (c) (string=? "Lunch changed since; nothing was done" (calendar-test/events:reason c)))
      (calendar/store:remove! (the-id lunch) seen))
    (check-equal? '("Brunch") (titles))
    (calendar/store:undo!)))

(test "undo takes back a change, a removal and a new event, the last first"
  (check-equal? '("Lunch") (titles))
  (calendar/store:remove! (the-id lunch) (calendar/store:data (the-id lunch)))
  (check-equal? '() (titles))
  (let-values ([(kind id data) (calendar/store:undo!)])
    (check-equal? (list 'delete (the-id lunch)) (list kind id)))
  (check-equal? '("Lunch") (titles))
  (let-values ([(kind id data) (calendar/store:undo!)])
    (check-equal? 'add kind))
  (check-equal? '() (titles))
  (check-equal? '(#f #f #f) (call-with-values calendar/store:undo! list)))

(define kept (add! "Kept" (at 3 10 9 0) (at 3 10 10 0)))

(define (failed? message-text thunk)
  (guard (c [(not (warning-only? c))
             (unless (string=? message-text (calendar-test/events:reason c)) (printf "said: ~a\n" (calendar-test/events:reason c)))
             (string=? message-text (calendar-test/events:reason c))])
    (thunk)
    #f))

(test "a full database leaves memory, the undo list and the database as they were"
  (let ([before changes] [full #f])
    (define (fill next db . rest)
      (set! full db)
      (sqlite-execute db (format "pragma max_page_count = ~a" (sqlite-value db "pragma page_count")))
      (apply next db rest))
    (advice-add! calendar/store:%insert-row! fill)
    (check (failed? "The calendar cannot be written: the disk is full"
             (lambda () (add! (make-string 200000 #\x) (at 3 10 12 0) (at 3 10 13 0)))))
    (advice-remove! calendar/store:%insert-row! fill)
    ;; The limit is the connection's, and would hold for the tests after.
    (sqlite-execute full "pragma max_page_count = 1073741823")
    (check-equal? '("Kept") (titles))
    (check-equal? before changes)
    (let-values ([(kind id data) (calendar/store:undo!)])
      (check-equal? (list 'add (the-id kept)) (list kind id)))
    (check-equal? '() (titles))))

(define kept-2 (add! "Kept" (at 3 10 9 0) (at 3 10 10 0)))

(test "a database another writer holds past 5 s is said to be in use, and keeps nothing of the change"
  (with-other
    (lambda (db)
      (sqlite-execute db "begin immediate")
      (check (failed? "The calendar is in use by another Tuna; try again"
               (lambda () (add! "Blocked" (at 3 10 12 0) (at 3 10 13 0)))))
      (sqlite-execute db "rollback")))
  (check-equal? '("Kept") (titles)))

(test "a change made by another Tuna appears after a refresh, and calls changed"
  (let ([before changes])
    (with-other
      (lambda (db)
        (sqlite-execute db "update resource set data = ?, revision = revision + 1 where id = ?"
          (calendar-test/events:data "Renamed" (at 3 10 9 0) (at 3 10 10 0)) (the-id kept-2))))
    (check-equal? '("Kept") (titles))
    (calendar/store:refresh!)
    (check-equal? '("Renamed") (titles))
    (test-runner:wait-until (lambda () (> changes before))))
  (with-other (lambda (db) (sqlite-execute db "delete from resource where id = ?" (the-id kept-2))))
  (calendar/store:refresh!)
  (check-equal? '() (titles)))

(test "a change merges with what another Tuna changed in other events"
  (let ([mine (add! "Mine" (at 3 10 9 0) (at 3 10 10 0))])
    (with-other
      (lambda (db)
        (sqlite-execute db
          "insert into resource (calendar, revision, name, uid, data, first, last, words)
             values (1, 1, 'theirs.ics', 'theirs', ?, 0, 100000, '')"
          (calendar-test/events:data "Theirs" (at 3 10 11 0) (at 3 10 12 0)))))
    (calendar/store:remove! (the-id mine) (calendar/store:data (the-id mine)))
    (check-equal? '("Theirs") (titles))))

(test "a read-only calendar takes no change"
  (let ([theirs (car (calendar/store:events march-10 march-11))])
    (with-other (lambda (db) (sqlite-execute db "update calendar set writable = 0")))
    (calendar/store:refresh!)
    (check (failed? "On this computer is read-only"
             (lambda () (calendar/store:remove! (car (calendar/store:occurrence-ref theirs))
                          (calendar/store:data (car (calendar/store:occurrence-ref theirs)))))))
    (check (failed? "On this computer is read-only"
             (lambda () (calendar/store:add! 1 (calendar-test/events:data "No" (at 3 10 12 0) (at 3 10 13 0))))))
    (check-equal? '("Theirs") (titles))
    (with-other (lambda (db) (sqlite-execute db "update calendar set writable = 1")))
    (calendar/store:refresh!)))

(define (series rule)
  (calendar-test/events:data "Series" (at 1 4 9 0) (at 1 4 10 0)))

(define (with-rule data rule)
  (let* ([text (utf8->string data)]
         [at (let loop ([i 0]) (if (string=? "END:VEVENT" (substring text i (+ i 10))) i (loop (+ i 1))))])
    (string->utf8 (string-append (substring text 0 at) "RRULE:" rule "\n" (substring text at (string-length text))))))

(test "a series without end shows in every week after it starts, and none before"
  (calendar/store:add! 1 (with-rule (series "") "FREQ=WEEKLY"))
  (check-equal? '("Series") (calendar-test/events:titles (day 1 4) (day 1 5)))
  (check-equal? '("Series") (calendar-test/events:titles (day 12 6) (day 12 7)))
  (check-equal? '() (calendar-test/events:titles (make-plain-date 2026 12 1) (make-plain-date 2026 12 31)))
  (check-equal? #t (calendar/store:occurrence-repeats? (car (calendar/store:events (day 1 11) (day 1 12)))))
  (calendar/store:undo!))

(test "a series that ends is loaded for its weeks alone"
  (let ([ref (calendar/store:add! 1 (with-rule (series "") "FREQ=DAILY;UNTIL=20270110T090000Z"))])
    (check-equal? '("Series") (calendar-test/events:titles (day 1 10) (day 1 11)))
    (check-equal? '() (calendar-test/events:titles (day 1 11) (day 1 12)))
    (with-other
      (lambda (db)
        (check (< (sqlite-value db "select last from resource where id = ?" (car ref)) 20900))))
    (calendar/store:undo!)))

(test "a rule that cannot be expanded shows its first date alone"
  (calendar/store:add! 1 (with-rule (series "") "FREQ=YEARLY;RSCALE=CHINESE"))
  (let ([found (calendar/store:events (day 1 4) (day 1 5))])
    (check-equal? '(("Series" #f)) (map (lambda (o) (list (calendar/store:occurrence-title o) (calendar/store:occurrence-expanded? o))) found)))
  (calendar/store:undo!))

(test "a rule by the second gives a thousand instances and no more"
  (calendar/store:add! 1 (with-rule (series "") "FREQ=SECONDLY"))
  (check-equal? 1000 (length (calendar/store:events (day 1 4) (day 1 5))))
  (calendar/store:undo!))

(test "an event that crosses into the range from the day before is in it"
  (let ([ref (add! "Late" (at 3 9 22 0) (at 3 10 1 0))])
    (check-equal? '("Late" "Theirs") (titles))
    (calendar/store:undo!)))

(define (undone)
  (let-values ([(kind id data) (calendar/store:undo!)])
    (list kind id)))

(define (all-titles) (calendar-test/events:titles (day 3 10) (day 3 11)))

(test "an undo asked for while a change is being written takes back that change"
  (add! "Older" (at 3 10 7 0) (at 3 10 8 0))
  (let* ([ref (add! "Soon gone" (at 3 10 14 0) (at 3 10 15 0))]
         [writing (box #f)] [release (box #f)] [undone-kind (box #f)])
    (define (hold next . arguments)
      (set-box! writing #t)
      (let wait () (unless (unbox release) (sleep (make-time 'time-duration 5000000 0)) (wait)))
      (apply next arguments))
    (advice-add! calendar/store:%delete-row! hold)
    (let ([removal (spawn-task (lambda (restore) (calendar/store:remove! (the-id ref) (calendar/store:data (the-id ref)))))])
      (test-runner:wait-until (lambda () (unbox writing)))
      (advice-remove! calendar/store:%delete-row! hold)
      (let ([undo (spawn-task (lambda (restore) (set-box! undone-kind (undone))))])
        (set-box! release #t)
        (join-task removal)
        (join-task undo)))
    (check-equal? (list 'delete (the-id ref)) (unbox undone-kind))
    (check (and (member "Soon gone" (all-titles)) (member "Older" (all-titles)) #t))))

(test "an undo a busy database stopped is kept, and tried again takes back the same change"
  (let ([ref (add! "Busy" (at 3 10 16 0) (at 3 10 17 0))])
    (with-other
      (lambda (db)
        (sqlite-execute db "begin immediate")
        (check (failed? "The calendar is in use by another Tuna; try again" (lambda () (calendar/store:undo!))))
        (sqlite-execute db "rollback")))
    (check (and (member "Busy" (all-titles)) #t))
    (check-equal? (list 'add (the-id ref)) (undone))
    (check (not (member "Busy" (all-titles))))))

(test "an undo that is refused is dropped, and the next takes back the change before"
  (let* ([first (add! "First" (at 3 10 18 0) (at 3 10 19 0))]
         [second (add! "Second" (at 3 10 19 0) (at 3 10 20 0))])
    (with-other
      (lambda (db)
        (sqlite-execute db "update resource set data = ?, revision = revision + 1 where id = ?"
          (calendar-test/events:data "Changed elsewhere" (at 3 10 19 0) (at 3 10 20 0)) (the-id second))))
    (check (failed? "Second changed since; nothing was done" (lambda () (calendar/store:undo!))))
    (check-equal? (list 'add (the-id first)) (undone))))

;; Another Tuna reads a row again only when its revision is one it has not seen.
(test "every write of an event, an undo among them, gives it a revision it has not had"
  (let* ([ref (add! "V1" (at 3 10 20 0) (at 3 10 21 0))]
         [revision (lambda () (with-other (lambda (db) (sqlite-value db "select revision from resource where id = ?" (the-id ref)))))]
         [change! (lambda (title)
                    (calendar/store:change! (the-id ref) (calendar/store:data (the-id ref))
                      (calendar-test/events:data title (at 3 10 20 0) (at 3 10 21 0))))]
         [seen (list (revision))]
         [see! (lambda () (set! seen (cons (revision) seen)))])
    (change! "V2") (see!)
    (change! "V3") (see!)
    (calendar/store:undo!) (see!)
    (calendar/store:undo!) (see!)
    (check-equal? '(1 2 3 4 5) (reverse seen))))

(test "an event whose rule cannot be expanded is found by its ref"
  (let ([ref (calendar/store:add! 1 (with-rule (calendar-test/events:data "Lunar" (at 3 10 9 0) (at 3 10 10 0)) "FREQ=YEARLY;RSCALE=CHINESE"))])
    (check-equal? "Lunar" (calendar/store:occurrence-title (calendar/store:find-occurrence ref (day 3 10))))
    (calendar/store:undo!)))
