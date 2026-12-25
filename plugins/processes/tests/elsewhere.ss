#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (commands) (jobs) (tables) (processes) (processes-test recorder) (processes-test family) (test-remote))

(define home (getenv "HOME"))
(define folder (test-remote:there (string-append home "/")))
(define drop (processes:held-mode drop))

(define (outcome thunk) (let ([message #f]) (test-runner:reports-during (lambda () (guard (c [#t (set! message (condition-message c))]) (thunk)))) message))

(define (run program arguments input options)
  (let-values ([(status out errors) (processes:run program arguments input options)])
    (list status (utf8->string out) (utf8->string errors))))

(test "a program runs to its end in the folder there, with its input, and its error output apart"
  (check-equal? (list 3 (string-append home "\ntyped") "oops\n")
    (run "sh" '("-c" "pwd; cat; echo oops >&2; exit 3") "typed" (processes:options [directory folder] [separate-stderr #t])))
  (check-equal? '(-9 "" "") (run "sh" '("-c" "kill -9 $$") #f (processes:options [directory folder])))
  (check (outcome (lambda () (processes:run "no-such-program" '() #f (processes:options [directory folder]))))))

(test "variables change those of the computer there; paths there reach the program as names, and one inside a text raises"
  (let ([options (processes:options [directory folder] [environment (list '("ADDED" . "a b") '("HOME" . #f) (cons "FILE" (test-remote:there "/x/y")))])])
    (check-equal? '(0 "a b none /x/y /z\n" "")
      (run "sh" (list "-c" "echo \"$ADDED ${HOME-none} $FILE $1\"" "sh" (test-remote:there "/z")) #f options)))
  (let ([inside "a path inside a text; put its name there with paths:path->name"])
    (check-equal? inside (outcome (lambda () (processes:run "echo" (list (string-append "--file=" folder)) #f (processes:options [directory folder])))))
    (check-equal? inside (outcome (lambda () (processes:start "echo" (list (string-append "--file=" folder)) void void (processes:options [directory folder] [held drop])))))
    (check-equal? "a path on another computer than the program's folder"
      (outcome (lambda () (processes:run "echo" '("/test:other:/x") #f (processes:options [directory folder])))))))

(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(define (start r line)
  (processes:start "sh" (list "-c" line) (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r) (processes:options [directory folder] [held drop])))

(define (held-names)
  (let ([folder (format "~a/tuna-~a/held" (getenv "TUNA_TMPDIR") ((foreign-procedure "getuid" () unsigned-32)))])
    (filter (lambda (name) (string=? "" (path-extension name))) (directory-list folder))))

(test "a held program there gives its output once, in order, and its status, and its holder goes"
  (let* ([r (processes-test/recorder:make)] [p (start r "pwd; echo two; sleep .2; echo three; exit 4")] [text (string-append home "\ntwo\nthree\n")] [n (string-length text)])
    (check-equal? '(#t #f "/test:self:/") (list (processes:held? p) (processes:query-on-exit? p) (processes:computer p)))
    (check-equal? (list (list 'output text n) (list 'eof n) '(exit 4)) (processes-test/recorder:wait-for-exit r))
    (test-runner:wait-until (lambda () (null? (processes:all))))
    (test-runner:wait-until (lambda () (equal? '() (held-names))))))

(test "one that reads its input meets its end; 5 MB come whole; one that is not there says so and one in a folder that is not"
  (let ([r (processes-test/recorder:make)] [count 0] [ended #f])
    (processes:close-input! (start r "cat; echo over"))
    (check-equal? '(exit 0) (car (reverse (processes-test/recorder:wait-for-exit r))))
    (processes:start "head" '("-c" "5000000" "/dev/zero") (lambda (bytes end) (when (bytevector? bytes) (set! count (+ count (bytevector-length bytes)))))
      (lambda (status) (set! ended status)) (processes:options [directory folder] [held drop]))
    (test-runner:wait-until (lambda () ended))
    (check-equal? '(5000000 0) (list count ended)))
  (for-each
    (lambda (program folder)
      (let ([status #f])
        (test-runner:reports-during
          (lambda ()
            (processes:start program '() void (lambda (s) (set! status s)) (processes:options [directory folder] [held drop]))
            (test-runner:wait-until (lambda () status))))
        (check-equal? "could not start" (processes:status-text status))))
    '("no-such-program" "true") (list folder "/test:self:/no/such/folder")))

(test "a stop ends the program there with its children"
  (let* ([r (processes-test/recorder:make)] [pids-file (string-append home "/pids")]
         [p (processes:start "sh" (processes-test/family:staying pids-file) (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r)
              (processes:options [directory folder] [held drop]))]
         [pids (processes-test/family:wait-for-pids pids-file)])
    (processes:stop! p)
    (processes-test/recorder:wait-for-exit r)
    (test-runner:wait-until (lambda () (not (exists processes-test/family:running? pids))))))

(test "a canceled run ends its program"
  (let* ([pids-file (string-append home "/canceled")]
         [task (spawn-task (lambda (restore) (guard (c [(cancelled? c) 'canceled]) (processes:run "sh" (processes-test/family:staying pids-file) #f (processes:options [directory folder])))))]
         [pids (processes-test/family:wait-for-pids pids-file)])
    (cancel-task task 'quit)
    (test-runner:wait-until (lambda () (not (exists processes-test/family:running? pids))))))

(test "what is not yet there raises: a program that is not held, and input to one without a terminal"
  (define (says what) (format "~a, not yet on another computer: ~a" what folder))
  (check-equal? (says "A program that is not held") (outcome (lambda () (processes:start "true" '() void void (processes:options [directory folder])))))
  (let* ([r (processes-test/recorder:make)] [p (start r "exec sleep 600")])
    (check-equal? (format "Input or a signal to a program without a terminal, not yet on another computer: ~a" (processes:id p))
      (outcome (lambda () (processes:send! p "x"))))
    (processes:stop! p)
    (processes-test/recorder:wait-for-exit r))
  (check-equal? '() (processes:all)))

(test "the shell for a command line is the user's here and sh there"
  (putenv "SHELL" "/usr/bin/some-shell")
  (check-equal? '(("/usr/bin/some-shell" "-c") ("/bin/sh" "-c")) (map processes:command-shell (list "/tmp/" folder))))

(define asked '())
(define (choosing! . texts)
  (options:set! ask:choice-reader
    (lambda (question choices)
      (set! asked (append asked (list (cons question (map car choices)))))
      (let ([text (car texts)])
        (set! texts (cdr texts))
        (cdr (find (lambda (choice) (and (>= (string-length (car choice)) (string-length text)) (string=? text (substring (car choice) 0 (string-length text)))))
               choices))))))

(define told #f)
(options:set! ask:message-writer (lambda (text) (set! told text)))

(test "processes:stop-held asks on which computer, names what is held there with its folder, its start and whose it is, and ends the one chosen, or all"
  (tables:set! jobs:computer-names "test" (lambda () '("self")))
  (let* ([rs (map (lambda (i) (processes-test/recorder:make)) '(1 2 3))]
         [ps (map (lambda (r n) (start r (format "exec sleep ~a" n))) rs '(601 602 603))])
    (test-runner:wait-until (lambda () (for-all processes:pid ps)))
    (choosing! "self" "sh -c exec sleep 602")
    (commands:run processes:stop-held)
    (test-runner:wait-until (lambda () (processes:status (cadr ps))))
    (check-equal? '(#f #f) (list (processes:status (car ps)) (processes:status (caddr ps))))
    (check-equal? '("Held programs on: " "this computer" "self") (car asked))
    (check-equal? "all 3" (car (reverse (cadr asked))))
    (let ([label (find (lambda (label) (contains? label "sleep 601")) (cdr (cadr asked)))])
      (check (contains? label (string-append ", in " home "/, started 2")))
      (check (contains? label " from ")))
    (choosing! "self" "all 2")
    (commands:run processes:stop-held)
    (test-runner:wait-until (lambda () (for-all processes:status ps)))
    (check-equal? "Ended 2 held programs" told)
    (choosing! "self")
    (commands:run processes:stop-held)
    (check-equal? "No held programs" told)))
