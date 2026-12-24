#!tuna
(plugin (agents-test kept))
(import (agents) (agents-test) (saved) (test-runner))

(define (question id) (agents:question id (string-append "May I " id "?") agents-test:yes-or-no))

;; An end told again must be the one told before the restart.
(define %ended (agents-test:time 1893456000000))

(define (%turn outcome) (agents:turn outcome %ended "The end"))

(define (tell-all!)
  (let ([asks (lambda (name) (agents-test:idle name [questions (list (question "go"))]))])
    (for-each (lambda (told) (agents-test:tell! (car told) (cdr told)))
      (list
        (cons "working" (agents-test:working "Working" [doing "bash: make"]))
        (cons "waiting" (asks "Waiting"))
        (cons "aside" (asks "Aside"))
        (cons "failed" (agents-test:idle "Failed" [turn (%turn (agents:outcome failed))]))
        (cons "finished" (agents-test:idle "Finished" [turn (%turn (agents:outcome finished))]))
        (cons "seen" (agents-test:idle "Seen" [turn (%turn (agents:outcome finished))]))
        (cons "rang" (agents-test:facts "Rang" [activity (agents:activity unknown)] [notification (agents:notification %ended)]))
        (cons "below" (agents-test:idle "Below" [turn (%turn (agents:outcome finished))]
                        [subagents (list (cons 1 (agents-test:working "S")) (cons 2 (asks "T")))]))
        (cons "stopped" (agents-test:facts "Stopped" [activity (agents:activity stopped)]))))))

(define (tell-untold!)
  (agents-test:tell! "stopped-untold" (agents-test:working "Stopped untold"))
  (agents-test:tell! "idle-untold" (agents-test:idle "Idle untold")))

(define (tell-starting!)
  (for-each
    (lambda (key) (agents-test:tell! key (agents-test:facts #f [activity (agents:activity starting)])))
    '("working" "waiting" "aside" "failed" "finished" "seen" "rang" "below" "stopped")))

(define (states)
  (list-sort (lambda (a b) (string<? (car a) (car b)))
    (map (lambda (a) (list (agents:title a) (agents:status a) (agents:needs-you? a) (agents:aside? a) (agents:description a)))
         (agents:all))))

(define expected
  '(("Aside" waiting #f #t "Asks: May I go?")
    ("Below" waiting #f #t "T asks: May I go?")
    ("Failed" failed #t #f "Failed: The end")
    ("Finished" finished #f #f "Finished: The end")
    ("Gone" failed #t #f "Failed: exited with code 137")
    ("Mine" working #f #f "Working: bash: make")
    ("Rang" notified #t #f "Rang the bell")
    ("Seen" idle #f #f "Idle: The end")
    ("Stopped" stopped #f #f "Stopped")
    ("Waiting" waiting #t #f "Asks: May I go?")))

(define file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(agents) '%kept)))

(define (%holds? text part)
  (let ([n (string-length part)])
    (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

;; A kill of Tuna loses what is still on its way to the disk.
(define (wait-until-saved! title)
  (test-runner:wait-until
    (lambda () (and (file-exists? file) (%holds? (call-with-input-file file get-string-all) title)))))
