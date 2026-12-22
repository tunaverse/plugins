#!tuna
(import (tuna) (agents) (pi) (chat) (pi-chat) (saved) (test-pi) (test-user) (test-runner) (pi-chat-test) (pi-chat-test turns))

(define sessions '("working" "asks" "aside" "finished" "seen" "failed" "below" "meanwhile"))

(define (chat-on session) (find (lambda (c) (equal? session (pi:chat-session-id c))) (pi:chats)))

(define (states)
  (list-sort (lambda (a b) (string<? (car a) (car b)))
    (map (lambda (a) (list (cadr (cadr (agents:id a))) (agents:status a) (agents:needs-you? a) (agents:aside? a) (agents:description a)
                           (map agents:description (agents:children a))))
         (agents:all))))

(define (expected meanwhile)
  `(("aside" waiting #f #t "Asks: Allow aside?" ())
    ("asks" waiting #t #f "Asks: Allow asks?" ())
    ("below" working #f #f "1 subagent working" ("Working: bash"))
    ("failed" failed #t #f "Failed: Overloaded" ())
    ("finished" finished #f #f "Finished: Done" ())
    ("meanwhile" ,@meanwhile ())
    ("seen" idle #f #f "Idle: Done" ())
    ("working" working #f #f "Working" ())))

(define (wait-for meanwhile)
  (test-runner:wait-for-value (expected meanwhile) states))

(define (%fake session) (pi-chat-test:fake (chat-on session)))

(define (done) (test-pi:assistant-message "stop" (test-pi:text-block "Done")))

(define (%asks! session)
  (test-pi:say! (%fake session) (test-pi:ui-request session "confirm" (cons "title" (format "Allow ~a?" session)))))

(define (%agent session) (pi-chat-test/turns:agent (chat-on session)))

(define (make-all!)
  (for-each (lambda (session) (pi-chat-test:started (getenv "HOME") session)) sessions)
  (test-user:settle)
  (pi-chat-test/turns:starts! (%fake "working"))
  (pi-chat-test/turns:starts! (%fake "meanwhile"))
  (%asks! "asks")
  (%asks! "aside")
  (for-each (lambda (session) (pi-chat-test/turns:turn! (%fake session) session (done))) '("finished" "seen"))
  (pi-chat-test/turns:turn! (%fake "failed") "failed" (append (test-pi:assistant-message "error") '(("errorMessage" . "Overloaded"))))
  (pi-chat-test/turns:snapshot! (%fake "below")
    (pi-chat-test/turns:run "r1" "scout" "running" ",\"activity\":{\"currentTool\":\"bash\"}"))
  (pi-chat-test/turns:turn! (%fake "below") "below" (done))
  (pi-chat-test/turns:wait-for-state '(waiting "Asks: Allow aside?") (chat-on "aside"))
  (pi-chat-test/turns:wait-for-state '(finished "Finished: Done") (chat-on "seen"))
  (agents:set-aside (%agent "aside"))
  (agents:mark-seen! (%agent "seen"))
  (wait-for '(working #f #f "Working")))

(define %file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(agents) '%kept)))

(define (%holds? text part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

;; A kill of Tuna loses what is still on its way to the disk.
(define (wait-until-saved! session)
  (agents:rename (%agent session) "Written last")
  (test-runner:wait-until
    (lambda () (and (file-exists? %file) (%holds? (call-with-input-file %file get-string-all) "Written last")))))
