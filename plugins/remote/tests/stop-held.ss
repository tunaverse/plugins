#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (commands) (processes) (remote) (remote-test) (processes-test family) (processes-test fake-holder))

(remote-test:set-up!)
(remote-test:answer! (lambda () #t))

(define (gone? pids) (not (exists processes-test/family:running? pids)))

;; The folder there is made as the first program is held.
(processes:start "true" '() (lambda (bytes end) (void)) (lambda (status) (void))
  (processes:options [directory (string-append "/ssh:box:" remote-test:box "/")] [held (processes:held-mode drop)]))
(test-runner:wait-until (lambda () (not (exists processes:held? (processes:all)))))

(define asked '())
(define (choosing! . texts)
  (options:set! ask:choice-reader
    (lambda (question choices)
      (set! asked (map car choices))
      (let ([text (car texts)])
        (set! texts (cdr texts))
        (cdr (find (lambda (choice) (contains? (car choice) text)) choices))))))

(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(test "processes:stop-held lists what any Tuna and any holder has there, and ends the one chosen though another Tuna shows it"
  (let* ([held (format "~a/tuna-~a/held/" remote-test:sockets ((foreign-procedure "getuid" () unsigned-32)))]
         [older (processes-test/fake-holder:start (string-append held "0123456789abcdef"))]
         [home (string-append (getenv "HOME") "/other")])
    (test-runner:make-home! home "dead-run/init.ss")
    (putenv "REMOTE_TEST_SOCKETS" remote-test:sockets)
    (let ([other (spawn-task (lambda (restore) (test-runner:run-file "programs/other.ss" home)))])
      (let ([pids (processes-test/family:wait-for-pids (string-append home "/box/pids"))])
        (choosing! "box" "sleep 600")
        (commands:run processes:stop-held)
        (check-equal? 3 (length asked))
        (check (exists (lambda (label) (contains? label "fake-holder, in /fake, started 2001-09-")) asked))
        (check (exists (lambda (label) (contains? label " from laptop")) asked))
        (check (gone? pids))
        (check-equal? #f (processes-test/fake-holder:stopped? older))
        (choosing! "box" "fake-holder")
        (commands:run processes:stop-held)
        (check-equal? #t (processes-test/fake-holder:stopped? older))
        (let-values ([(how detail) (join-task other)])
          (check-equal? '(returned (0 "")) (list how detail)))
        (remote-test:clean-up! home)))))

(test "processes:stop-held has ended a program whose Tuna dies as it ends"
  (let ([home (string-append (getenv "HOME") "/dying")])
    (test-runner:make-home! home "dead-run/init.ss")
    (let ([other (spawn-task (lambda (restore) (test-runner:run-file "programs/dying.ss" home)))])
      (let ([pids (processes-test/family:wait-for-pids (string-append home "/box/pids"))])
        (choosing! "box" "sleep 600")
        (check-equal? '() (test-runner:reports-during (lambda () (commands:run processes:stop-held))))
        (check (gone? pids))
        (let-values ([(how detail) (join-task other)])
          (check-equal? '(returned 137) (list how (car detail))))
        (remote-test:clean-up! home)))))

(remote-test:clean-up! (getenv "HOME"))
