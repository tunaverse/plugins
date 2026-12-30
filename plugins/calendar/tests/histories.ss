#!tuna
(import (tuna) (test) (test-runner) (processes) (calendar-test server))

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define tests (path-parent (path-parent (path-parent (module-file '(calendar-test server))))))

(define folder (string-append (getenv "HOME") "/histories"))

(define home (string-append folder "/home"))

(test-runner:make-home! home)

;; CALENDAR_HISTORIES, a number of seconds, runs as many histories as fit in
;; them, on every processor; run it with --test-file, which has no limit.
(define long (getenv "CALENDAR_HISTORIES"))

(test "random histories of changes here and on a server, with Tuna killed and the server failing, lose nothing and send nothing unasked"
  (let-values ([(status output errors)
                (processes:run "python3"
                  (append
                    (list (string-append tests "/histories/histories.py") (car (command-line)) home
                      (string-append tests "/histories/life.ss") (string-append folder "/kept") "1")
                    (if long (list "1000000" "12" long) (list "1000000" "4" "25")))
                  #f
                  (processes:options [directory folder] [environment (test-runner:home-environment home)]
                    [separate-stderr #t]))])
    (when long (put-string (console-output-port) (utf8->string output)))
    (check-equal? (list 0 "")
      (list status (if (eqv? status 0) "" (string-append (utf8->string output) (utf8->string errors)))))))
