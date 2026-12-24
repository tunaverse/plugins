#!tuna
(import (tuna) (test) (test-runner) (processes) (processes-test recorder))

(define %path (getenv "HOME"))

(define (file name) (string-append %path "/" name))

(define (lines name)
  (if (file-exists? (file name))
      (call-with-input-file (file name)
        (lambda (p) (let loop ([acc '()]) (let ([line (get-line p)]) (if (eof-object? line) (list-sort string<? acc) (loop (cons line acc)))))))
      '()))

(define (member-of name)
  (format "sh -c 'for s in INT TERM USR1; do trap \"echo $0 $s >>~a\" $s; done; echo $0 ready >>~a; while :; do sleep 0.05; done' ~a" (file "got") (file "got") name))

(define (clear!) (when (file-exists? (file "got")) (delete-file (file "got"))))

(define (start-shell held)
  (let ([r (processes-test/recorder:make)])
    (values r
      (processes:start "bash" '("--norc" "--noprofile" "-i") (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r)
        (processes:options [terminal '(24 . 80)] [environment '(("PS1" . "$ ") ("HISTFILE" . #f))] [held held])))))

(define (runs-a-job? p)
  (let ([group (processes:foreground-group p)] [pid (processes:pid p)]) (and group pid (not (= group pid)))))

(define (every-member-is-signalled held)
  (clear!)
  (let-values ([(r p) (start-shell held)])
    (test-runner:wait-until (lambda () (processes:pid p)))
    (check-equal? (and held #t) (processes:held? p))
    (processes:send! p (format "trap 'echo shell >>~a' INT TERM USR1; ~a | ~a | ~a\r" (file "got") (member-of "a") (member-of "b") (member-of "c")))
    (test-runner:wait-for-value '("a ready" "b ready" "c ready") (lambda () (lines "got")))
    (clear!)
    (check-equal? #t (processes:signal-foreground! p (processes:signal usr1)))
    (test-runner:wait-for-value '("a USR1" "b USR1" "c USR1") (lambda () (lines "got")))
    (clear!)
    (check-equal? #t (processes:signal-foreground! p (processes:signal int)))
    (test-runner:wait-for-value '("a INT" "b INT" "c INT") (lambda () (lines "got")))
    (check-equal? #t (processes:signal-foreground! p (processes:signal kill)))
    (test-runner:wait-until (lambda () (not (runs-a-job? p))))
    (check-equal? #f (processes:status p))
    ;; The shell would have run its trap by now.
    (check-equal? '("a INT" "b INT" "c INT") (lines "got"))
    (processes:stop! p)
    (check-equal? #f (processes:signal-foreground! p (processes:signal int)))
    (processes-test/recorder:wait-for-exit r)
    (check-equal? #f (processes:signal-foreground! p (processes:signal int)))))

(test "processes:signal-foreground! signals every member of a shell's pipeline and not the shell, and nothing once the program is stopped or has ended"
  (every-member-is-signalled #f))

(test "it does the same for a held shell, whose holder has the terminal"
  (every-member-is-signalled (processes:held-mode wait)))

(test "a program with no job in front of it gets the signal itself"
  (let* ([r (processes-test/recorder:make)]
         [p (processes:start "sleep" '("600") (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r)
              (processes:options [terminal '(24 . 80)]))])
    (test-runner:wait-until (lambda () (processes:foreground-group p)))
    (check-equal? #t (processes:signal-foreground! p (processes:signal term)))
    (processes-test/recorder:wait-for-exit r)
    (check-equal? -15 (processes:status p))))

(test "it refuses a process without a terminal and a name that is no signal's"
  (let ([piped (processes:start "sleep" '("600") (lambda (bytes end) (void)))])
    (check-raises (test-runner:raised-with 'processes:signal-foreground! "not a process with a terminal")
                  (processes:signal-foreground! piped (processes:signal int)))
    (check-raises (test-runner:raised-with 'processes:signal-foreground! "not a processes:signal name")
                  (processes:signal-foreground! piped 'winch))
    (processes:stop! piped)))
