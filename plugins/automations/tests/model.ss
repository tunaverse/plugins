#!tuna
(import (tuna) (test) (test-runner) (automations) (automations runs) (sqlite) (tables) (commands))

;; Each run that the test action started: its automation's name, and how
;; many rows its automation had on disk as it started.
(define started '())

;; The data of each run that was stopped.
(define stopped '())

(define (rows-on-disk name)
  (let* ([db (sqlite-open automations/runs:database-file)]
         [id (automations:automation-id (find (lambda (a) (string=? (automations:automation-name a) name)) (automations:all)))]
         [n (sqlite-value db "select count(*) from run where automation = ? and status = 'running'" id)])
    (sqlite-close db)
    n))

;; Its argument says whether a run ends at once or goes on.
(define test-action
  (automations:action
    (lambda (arguments) arguments)
    (lambda (arguments) "test")
    (lambda (arguments) #f)
    (lambda (run name arguments)
      (set! started (cons (list name (rows-on-disk name)) started))
      (when (equal? arguments '("ends"))
        (automations:set-run-status! run 'finished ""))
      (when (equal? arguments '("waits"))
        (automations:set-run-data! run 'waiting)
        (suspend (lambda (resume) (void)))
        (set! started (cons 'went-on started))))
    (lambda (run data) #f)
    (lambda (run data) (set! stopped (cons data stopped)))))

(tables:set! automations:actions 'test test-action)

(define (clean!)
  ;; The starts an earlier test left to run.
  (test-runner:wait-for-batch)
  (for-each (lambda (a) (automations:remove! (automations:automation-id a))) (automations:all))
  (set! started '()))

(define (add! when . settings)
  (apply automations:add! "job" when '(test "ends") settings))

(define (add-going! when . settings)
  (apply automations:add! "job" when '(test "goes-on") settings))

(define (next id) (automations:automation-next (automations:find-automation id)))

(define (statuses id)
  (test-runner:wait-for-batch)
  (map automations/runs:run-status (automations/runs:of id)))

;; A start runs in a task of its own.
(define (started-count n) (test-runner:wait-for-value n (lambda () (length started))))

(define (violation thunk)
  (guard (c [(assertion-violation? c) (condition-message c)])
    (thunk)
    'accepted))

(test "a run is on disk before its action starts"
  (clean!)
  (let ([id (add! "in 30 minutes")])
    (automations:tick! (next id))
    (started-count 1)
    (check-equal? '(("job" 1)) started)
    (check-equal? '(finished) (statuses id))))

(test "a time is run once, however often the clock is looked at"
  (clean!)
  (let* ([id (add! "in 30 minutes")] [due (next id)])
    (automations:tick! (- due 1))
    (check-equal? '() (statuses id))
    (automations:tick! due)
    (automations:tick! due)
    (automations:tick! (+ due 3600))
    (started-count 1)
    (check-equal? '(finished) (statuses id))
    (check-equal? #f (next id))
    (check-equal? #f (automations/runs:add! id due due 'running ""))))

(test "one that runs once may be missed"
  (clean!)
  (let ([once (add! "in 30 minutes")] [skipped (add! "in 30 minutes" '(missed skip))])
    (automations:tick! (+ (next skipped) 86400))
    (started-count 1)
    (check-equal? '(finished) (statuses once))
    (check-equal? '() (statuses skipped))
    (check-equal? '(#f #f) (list (next once) (next skipped)))))

(test "missed times of a repeating one run once, or not at all with skip"
  (clean!)
  (let* ([once (add! "every 30 minutes")] [skipped (add! "every 30 minutes" '(missed skip))]
         [due (next once)] [later (+ due (* 10 1800) 600)])
    (automations:tick! later)
    (started-count 1)
    (check-equal? (list '(finished) '()) (list (statuses once) (statuses skipped)))
    (check-equal? (list (+ due (* 11 1800)) (+ (next skipped) 0)) (list (next once) (next skipped)))
    (check (> (next skipped) later))
    ;; A time found a moment late is not a missed one.
    (automations:tick! (+ (next skipped) 5))
    (check-equal? '(finished) (statuses skipped))))

(test "a time that comes while the run before still goes is skipped, or runs beside it with run-both"
  (clean!)
  (let ([alone (add-going! "every 30 minutes")] [both (add-going! "every 30 minutes" '(overlap run-both))])
    (let ([due (next both)])
      (automations:tick! due)
      (automations:tick! (+ due 1800))
      (check-equal? '(running) (statuses alone))
      (check-equal? '(running running) (statuses both))
      (automations:set-run-status! (automations/runs:run-id (car (automations/runs:of alone))) 'finished "")
      (automations:tick! (+ due 3600))
      (check-equal? '(running finished) (statuses alone)))))

(test "a run that waits for its user is still going"
  (clean!)
  (let* ([id (add-going! "every 30 minutes")] [due (next id)])
    (automations:tick! due)
    (let ([run (automations/runs:run-id (car (automations/runs:of id)))])
      (automations:set-run-status! run 'needs-you "a question")
      (automations:tick! (+ due 1800))
      (check-equal? '(needs-you) (statuses id))
      (automations:set-run-status! run 'finished "")
      ;; How it ended stays.
      (automations:set-run-status! run 'failed "late")
      (check-equal? '(finished) (statuses id)))))

(test "a run that is stopped reads as stopped, whether it goes or is still starting, and its action ends it"
  (clean!)
  (for-each
    (lambda (argument data)
      (set! stopped '())
      (let* ([id (automations:add! "job" "every 30 minutes" (list 'test argument))] [run (automations:run-now! id)])
        (test-runner:wait-until (lambda () (equal? data (automations/runs:run-data (automations/runs:run-of run)))))
        (test-runner:wait-for-batch)
        (automations:stop-run! run)
        (test-runner:wait-for-batch)
        (check-equal? (list '(stopped) (list data)) (list (statuses id) stopped))
        (check (not (memq 'went-on started)))
        (check-equal? "This run does not go" (guard (c [(message-condition? c) (condition-message c)]) (automations:stop-run! run)))))
    '("goes-on" "waits")
    '(#f waiting)))

(test "a paused automation does not run, and run now leaves its next time"
  (clean!)
  (let* ([id (add! "every 30 minutes")] [due (next id)])
    (automations:pause! id)
    (automations:tick! (+ due 10))
    (check-equal? '() (statuses id))
    (automations:run-now! id)
    (started-count 1)
    (check-equal? due (next id))
    (automations:resume! id)
    (check-equal? due (next id))
    (automations:tick! due)
    (check-equal? '(finished finished) (statuses id))))

(test "the last 50 runs of each are kept"
  (clean!)
  (let ([id (add! "every 30 minutes")] [other (add! "every 30 minutes")])
    (automations:run-now! other)
    (let ([first (automations:run-now! id)])
      (do ([i 0 (+ i 1)]) ((= i 52))
        (automations:run-now! id)
        (test-runner:wait-for-batch))
      (check-equal? 50 (length (automations/runs:of id)))
      (check-equal? 1 (length (automations/runs:of other)))
      (check (not (automations/runs:run-of first))))))

(test "removing one removes its runs"
  (clean!)
  (let ([id (add! "in 30 minutes")])
    (automations:run-now! id)
    (test-runner:wait-for-batch)
    (automations:remove! id)
    (check-equal? '() (automations/runs:of id))
    (check-equal? '() (automations:all))))

(test "one whose action nothing has entered is kept until something does"
  (clean!)
  (let* ([id (add! "in 30 minutes")] [due (next id)])
    (tables:remove! automations:actions 'test)
    (automations:tick! (+ due 10))
    (check-equal? due (next id))
    (check-equal? "nothing loaded runs test actions" (automations:describe-action (automations:find-automation id)))
    (tables:set! automations:actions 'test test-action)
    (automations:tick! (+ due 10))
    (check-equal? '(finished) (statuses id))))

(test "add! says what is wrong with each argument"
  (clean!)
  (check-equal? "When is not one of these forms: weekdays 9:00, daily 9:00, mon,thu 14:30, every 30 minutes, in 30 minutes, tomorrow 9:00 or 2027-01-12 9:00"
    (violation (lambda () (automations:add! "x" "0 9 * * *" '(test)))))
  (for-each
    (lambda (arguments)
      (check (string? (violation (lambda () (apply automations:add! arguments))))))
    '(("" "daily 9:00" (test))
      ("two\nlines" "daily 9:00" (test))
      ("x" "2020-01-12 9:00" (test))
      (x "daily 9:00" (test))
      ("x" "daily 9:00" "a prompt")
      ("x" "daily 9:00" (mail "everyone"))
      ("x" "daily 9:00" (test) (missed never))
      ("x" "daily 9:00" (test) (colour red))
      ("x" "daily 9:00" (command no-such:command))
      ("x" "daily 9:00" (command automations:%run-command))))
  (check-equal? '() (automations:all)))

(test "edit! changes one setting, or several together or not at all"
  (clean!)
  (let ([id (add! "daily 9:00")])
    (automations:edit! id 'name "renamed")
    (automations:edit! id 'when "in 30 minutes")
    (automations:edit! id 'missed 'skip)
    (automations:edit! id 'overlap 'run-both)
    (let ([a (automations:find-automation id)])
      (check-equal? '("renamed" "in 30 minutes" skip run-both)
        (list (automations:automation-name a) (automations:automation-when a)
              (automations:automation-missed a) (automations:automation-overlap a)))
      (check (< (- (automations:automation-next a) (time-second (current-time))) 1801)))
    (check (string? (violation (lambda () (automations:edit! id 'when "never")))))
    (automations:edit! id 'name "again" 'missed 'run-once)
    (check (string? (violation (lambda () (automations:edit! id 'name "third" 'missed 'never)))))
    (check-equal? '("again" run-once) (let ([a (automations:find-automation id)]) (list (automations:automation-name a) (automations:automation-missed a))))
    (check (string? (violation (lambda () (automations:edit! 999 'name "x")))))))

(define noted '())

(commands:define-command (note-it word)
  "Notes WORD."
  (set! noted (cons word noted)))

(commands:define-command (fail-it)
  "Raises."
  (errorf 'fail-it "no luck"))

(test "a command runs with its arguments, and one that raises is a failed run"
  (clean!)
  (let ([noting (automations:add! "noting" "in 30 minutes" (list 'command (commands:command-name note-it) "tea"))]
        [failing (automations:add! "failing" "in 30 minutes" (list 'command (commands:command-name fail-it)))])
    (test-runner:reports-during
      (lambda ()
        (automations:tick! (next failing))
        (test-runner:wait-for-value '(finished) (lambda () (statuses noting)))
        (test-runner:wait-for-value '(failed) (lambda () (statuses failing)))))
    (check-equal? '("tea") noted)
    (check (let ([detail (automations/runs:run-detail (car (automations/runs:of failing)))])
             (and (string? detail) (> (string-length detail) 0))))))
