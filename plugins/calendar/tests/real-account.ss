#!tuna
(import (tuna) (test) (test-runner) (calendar-test real))

(define account (getenv "CALENDAR_ACCOUNT"))

(unless account
  (test-runner:skip-file "CALENDAR_ACCOUNT names no account file"))

(test "a real server does each request the plugin makes, in the empty calendar Tuna test"
  (call-with-output-file (string-append account ".report")
    (lambda (port)
      (calendar-test/real:probe! account
        (lambda (line)
          (put-string port line)
          (newline port)
          (flush-output-port port))))
    'replace))
