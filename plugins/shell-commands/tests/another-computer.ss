#!tuna
(import (tuna) (test) (test-runner) (test-remote) (options) (ask) (buffers) (document) (files) (runs) (processes) (shell-commands))

(define home (getenv "HOME"))
(define used (string-append home "/used"))

;; This computer's shell, which notes that it was used, and fails.
(define shell (string-append home "/shell"))
(call-with-output-file shell (lambda (p) (put-string p (format "#!/bin/sh\necho used >> ~a\nexit 99\n" used))))
(chmod shell #o755)
(putenv "SHELL" shell)
(options:set! runs:shell (list shell "-c"))

(mkdir (string-append home "/src"))
(call-with-output-file (string-append home "/src/a.txt") (lambda (p) (put-string p "x\n")))
(define b (files:visit (test-remote:there (string-append home "/src/a.txt"))))

(define said #f)
(options:set! ask:message-writer (lambda (text) (set! said text)))
(define (text b) (document:text (buffers:document b)))
(define (contains? text part)
  (let ([n (string-length part)])
    (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))
(define (ended b) (test-runner:wait-until (lambda () (runs:status b))) (runs:status b))

(define question "echo \"$0 $(pwd)\"; ls")

(test "M-!, M-| and a line that ends in & run beside the file, in the shell there"
  (buffers:with-buffer b (shell-commands:shell-command "echo \"$0 $(pwd)\"" #f))
  (check-equal? (format "/bin/sh ~a/src" home) said)
  (buffers:with-buffer b (shell-commands:shell-command question #f))
  (check-equal? (format "/bin/sh ~a/src\na.txt\n" home) (text (buffers:find "*Shell Command Output*")))
  (let ([run (buffers:with-buffer b (shell-commands:shell-command (string-append question " &") #f))])
    (check-equal? 0 (ended (buffers:find "*Async Shell Command*")))
    (check (contains? (text (buffers:find "*Async Shell Command*")) (format "\n/bin/sh ~a/src\na.txt\n" home)))))

(test "a build runs there, and again, and ends when it is stopped"
  (let ([build (buffers:with-buffer b (shell-commands:compile (string-append question "; exit 2")))])
    (check-equal? 2 (ended build))
    (check (contains? (text build) (format "\n/bin/sh ~a/src\na.txt\n" home)))
    (buffers:with-buffer build (shell-commands:recompile #f))
    (check-equal? 2 (ended build))
    (buffers:with-buffer b (shell-commands:compile "echo going; sleep 600"))
    (test-runner:wait-until (lambda () (contains? (text build) "\ngoing\n")))
    (runs:stop build)
    (check-equal? 'stopped (runs:status build))
    (test-runner:wait-until (lambda () (null? (processes:all))))))

(test "this computer's shell ran none of it, and runs what is here"
  (check-equal? #f (file-exists? used))
  (buffers:with-buffer (files:visit (string-append home "/src/a.txt")) (shell-commands:shell-command "true" #f))
  (check-equal? #t (file-exists? used))
  (check-equal? "(Shell command failed with code 99 and no output)" said))
