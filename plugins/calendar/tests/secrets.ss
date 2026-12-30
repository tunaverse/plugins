#!tuna
(import (tuna) (test) (calendar secrets))

(calendar/secrets:note! '("correct-horse-battery" "lunch"))

(define (words c) (call-with-string-output-port (lambda (port) (display-condition c port))))

(test "a long password is taken out of a server's words, however its letters are cased"
  (check-equal? "no such calendar ***" (calendar/secrets:shown "no such calendar correct-horse-battery"))
  (check-equal? "***.example" (calendar/secrets:shown "Correct-Horse-Battery.example"))
  (check-equal? "nothing of it" (calendar/secrets:shown "nothing of it")))

(test "words holding a password too short to take out are not said at all"
  (check-equal? #f (calendar/secrets:shown "Lunch.ics")))

(test "a condition that repeats a password is reported without it"
  (let ([c (condition (make-error) (make-who-condition 'x) (make-message-condition "not a time: ~a")
             (make-format-condition) (make-irritants-condition '("correct-horse-battery")))])
    (check-equal? "Exception in calendar: Exception in x: not a time: ***" (words (calendar/secrets:reportable c))))
  (let ([c (condition (make-error) (make-message-condition "lunch"))])
    (check-equal? "Exception in calendar: an error whose words are a server's, left out"
      (words (calendar/secrets:reportable c)))))

(test "a condition with no password in it is reported as it is"
  (let ([c (condition (make-error) (make-message-condition "disk full"))])
    (check (eq? c (calendar/secrets:reportable c)))))
