#!tuna
(import (tuna) (test) (test-runner) (test-user) (tables) (buffers) (views) (layout) (hooks) (editing)
        (activities store) (activities importing) (activities-test files))

(define write! activities-test/files:write!)
(define path activities-test/files:path)
(define recording activities-test/files:recording)
(define folder! activities-test/files:folder!)
(define wait! activities-test/files:wait!)
(define running? activities-test/files:running?)
(define statuses activities-test/files:statuses)

(define held? #f)
(define entered 0)

(define (read-list bytes)
  (set! entered (+ entered 1))
  (let wait () (when held? (sleep (make-time 'time-duration 1000000 0)) (wait)))
  (let ([datum (read (open-input-string (utf8->string bytes)))])
    (when (eq? datum 'never) (let loop () (loop)))
    (when (eq? datum 'broken) (error 'importing "broken"))
    datum))

(tables:set! activities/store:formats "lst" (activities/store:file-format read-list 1))

(define n 0)

(define (files . names)
  (map (lambda (name)
         (set! n (+ n 1))
         (cons name (list (recording (+ 1700000000 (* n 100000)) 100))))
    names))

(define (folder name . names) (folder! name (apply files names)))

(define (hold!) (set! held? #t) (set! entered 0))

(define (release!) (set! held? #f))

(define (wait-entered!) (test-runner:wait-until (lambda () (> entered 0))))

(define (progress) (call-with-values activities/importing:progress list))

(define (interrupted)
  (let ([i (activities/importing:interruption)])
    (and i (list (activities/importing:interruption-why i) (activities/importing:interruption-left i)
                 (activities/importing:interruption-folder-unread? i)))))

(define progressed 0)
(hooks:add! activities/importing:progressed (lambda () (set! progressed (+ progressed 1))))

(test "a folder is walked in order of name, inner folders too, hidden ones, links to folders and other files passed over"
  (let ([f (folder "walk" "b.lst" "a.lst")])
    (folder! "walk/inner" (files "c.lst"))
    (folder! "walk/.hidden" (files "d.lst"))
    (folder! "walk/z" (list (cons "broken.lst" 'broken) (cons "notes.txt" 'x) (cons "no-times.lst" '(((sport . running))))))
    (chmod (string-append (folder! "walk/zz" (files "e.lst")) "") #o000)
    (system (format "ln -s ~a/walk/inner ~a/walk/link" (getenv "HOME") (getenv "HOME")))
    (activities/importing:import-folder! f)
    (wait!)
    (check-equal? '(("zz" unread) ("a.lst" added) ("b.lst" added) ("c.lst" added) ("broken.lst" unread) ("no-times.lst" unread))
      (statuses (activities/importing:results)))
    (chmod (string-append f "/zz") #o700)
    (check-equal? #f (activities/importing:interruption))
    (test-runner:wait-until (lambda () (> progressed 0)))))

(test "progress counts the files, and a second folder joins the queue"
  (hold!)
  (activities/importing:import-folder! (folder "one" "a.lst" "b.lst"))
  (wait-entered!)
  (check-equal? '(0 2 #f) (progress))
  (activities/importing:import-folder! (folder "two" "c.lst"))
  (release!)
  (wait!)
  (check-equal? '(("a.lst" added) ("b.lst" added) ("c.lst" added)) (statuses (activities/importing:results))))

(test "a key typed while a file is read is handled"
  (hold!)
  (activities/importing:import-folder! (folder "typing" "a.lst"))
  (wait-entered!)
  (let ([b (buffers:make "notes" "")])
    (views:set-buffer! (layout:selected-view) b)
    (test-user:press! "x")
    (check-equal? "x" (buffers:text-between (buffers:document b) 1 2))
    (check (running?)))
  (release!)
  (wait!))

(test "stop! ends the run after the file in hand, and says how many are left"
  (hold!)
  (activities/importing:import-folder! (folder "stopped" "a.lst" "b.lst" "c.lst"))
  (wait-entered!)
  (activities/importing:stop!)
  (check (running?))
  (release!)
  (wait!)
  (check-equal? '(("a.lst" added)) (statuses (activities/importing:results)))
  (check-equal? '(#f 2 #f) (interrupted)))

(test "a second stop! stops a reader that never ends, and the next import runs"
  (let ([f (folder! "hung" (list (cons "a.lst" 'never) (cons "b.lst" 'never)))])
    (set! entered 0)
    (activities/importing:import-folder! f)
    (wait-entered!)
    (activities/importing:stop!)
    (check (running?))
    (activities/importing:stop!)
    (wait!)
    (check-equal? '() (activities/importing:results))
    (check-equal? '(#f 2 #f) (interrupted))
    (activities/importing:import-folder! (folder "after" "a.lst"))
    (wait!)
    (check-equal? '(("a.lst" added)) (statuses (activities/importing:results)))))

(test "a file and a folder gone by their turn are unread"
  (hold!)
  (let ([f (folder "vanishing" "a.lst" "b.lst")] [later (folder "later" "c.lst")])
    (activities/importing:import-folder! f)
    (wait-entered!)
    (activities/importing:import-folder! later)
    (delete-file (string-append f "/b.lst"))
    (delete-file (string-append later "/c.lst"))
    (delete-directory later)
    (release!)
    (wait!)
    (check-equal? '(("a.lst" added) ("later" unread) ("b.lst" unread)) (statuses (activities/importing:results)))
    (check-equal? '("no such folder" "no such file")
      (map (lambda (r) (activities/store:outcome-reason (cdr r))) (cdr (activities/importing:results))))))

(define data (string-append (getenv "HOME") "/.local/share/tuna/activities"))

(define (stopped-with target mode)
  (let ([f (folder! "full" (files "a.lst" "b.lst" "c.lst"))])
    (chmod (string-append data target) mode)
    (activities/importing:import-folder! f)
    (wait!)
    (chmod (string-append data target) #o700)
    ;; SQLite made its log with the database's mode.
    (for-each (lambda (name)
                (let ([file (string-append data "/activities.sqlite" name)])
                  (when (file-exists? file) (chmod file #o600))))
      '("-wal" "-shm"))
    (interrupted)))

(test "a database that cannot be written stops the run, which says why and how many are left"
  (let ([stopped (stopped-with "/activities.sqlite" #o400)])
    (check (string? (car stopped)))
    (check-equal? 3 (cadr stopped))
    (check-equal? '() (activities/importing:results))))

(test "originals that cannot be written stop the run"
  (let ([stopped (stopped-with "/originals" #o500)])
    (check (string? (car stopped)))
    (check-equal? 3 (cadr stopped))))

(test "C-g during import-file! ends the wait, and the file is still finished"
  (hold!)
  (let* ([file (write! (path "quit.lst") (list (recording 1800000000 100)))]
         [task (spawn-task (lambda (restore) (activities/store:import-file! file)))])
    (wait-entered!)
    (cancel-task task 'quit)
    (let-values ([(how detail) (join-task task)])
      (check-equal? 'cancelled how))
    (release!)
    (test-runner:wait-for-value '("quit.lst")
      (lambda () (map activities/store:activity-file (activities/store:activities 1800000000 1800000001))))))

(test "what a folder holds is read before the stale originals"
  (tables:set! activities/store:formats "lst"
    (activities/store:file-format (lambda (bytes) (error 'importing "cannot")) 2))
  (folder! "new" (list (cons "a.lst" 'never-before)))
  (activities/importing:import-folder! (path "new"))
  (wait!)
  (let ([names (map car (activities/importing:results))])
    (check-equal? (path "new/a.lst") (car names))
    (check (> (length names) 1))))

(define (folder-statuses) (statuses (activities/importing:results)))

(test "a file of absurd numbers is unread and the run goes on to the next"
  (tables:set! activities/store:formats "lst" (activities/store:file-format read-list 1))
  (activities/importing:import-folder!
    (folder! "absurd" (cons (cons "a.lst" '(((sport . running) (start . 1e17) (figures (elapsed-time . 1)))))
                        (files "b.lst"))))
  (wait!)
  (check-equal? #f (activities/importing:interruption))
  (check-equal? '(("a.lst" unread) ("b.lst" added)) (folder-statuses)))

(define (warn-then-read bytes)
  (warning 'reader "odd")
  (read-list bytes))

(test "a reader's warning is reported and its file imported, one at a time, from a folder and read again"
  (tables:set! activities/store:formats "lst" (activities/store:file-format warn-then-read 3))
  (let* ([file (write! (path "warned.lst") (list (recording 1900000000 100)))]
         [outcome #f]
         [reports (test-runner:reports-during (lambda () (set! outcome (activities/store:import-file! file))) 1)])
    (check-equal? 'added (activities/store:outcome-status outcome))
    (check (for-all warning? reports)))
  (test-runner:reports-during
    (lambda ()
      (activities/importing:import-folder! (folder "warned" "a.lst"))
      (wait!))
    1)
  (check-equal? #f (activities/importing:interruption))
  (check-equal? '(("a.lst" added)) (folder-statuses))
  (tables:set! activities/store:formats "lst" (activities/store:file-format warn-then-read 4))
  (test-runner:reports-during (lambda () (activities/importing:read-stale!) (wait!)) 1)
  (check-equal? #f (activities/importing:interruption))
  (check-equal? '() (filter (lambda (r) (equal? "warned.lst" (path-last (car r)))) (activities/importing:results)))
  (check (> (activities/importing:read-again-count) 1))
  (tables:set! activities/store:formats "lst" (activities/store:file-format read-list 4)))

(test "a stop says a folder not yet read was not, and counts its dropped files no more"
  (hold!)
  (activities/importing:import-folder! (folder "kept" "a.lst" "b.lst" "c.lst"))
  (wait-entered!)
  (activities/importing:import-folder! (folder "pending" "d.lst"))
  (activities/importing:stop!)
  (check-equal? '(0 1 #f) (progress))
  (check-equal? '(#f 2 #t) (interrupted))
  (release!)
  (wait!))

(test "a folder given right after a second stop! is imported"
  (let ([f (folder! "hung-again" (list (cons "a.lst" 'never)))])
    (set! entered 0)
    (activities/importing:import-folder! f)
    (wait-entered!)
    (activities/importing:stop!)
    (activities/importing:stop!)
    (activities/importing:import-folder! (folder "next" "a.lst"))
    (wait!)
    (check-equal? '(("a.lst" added)) (folder-statuses))))

(test "an original that cannot be written says so in words"
  (let ([stopped (stopped-with "/originals" #o500)])
    (check-equal? "an original cannot be written: permission denied" (car stopped))))

(test "a failure after a stop still counts the files the stop dropped"
  (let ([f (folder "stopped-then-full" "a.lst" "b.lst" "c.lst")])
    (hold!)
    (activities/importing:import-folder! f)
    (wait-entered!)
    (activities/importing:stop!)
    (chmod (string-append data "/originals") #o500)
    (release!)
    (wait!)
    (chmod (string-append data "/originals") #o700)
    (check-equal? '("an original cannot be written: permission denied" 3 #f) (interrupted))))
