#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (web) (jobs) (tables) (files) (buffers) (processes) (terminal) (terminal-test) (processes-test holding)
        (remote-test) (remote-test typing))

(remote-test:set-up!)
(remote-test:answer! (lambda () #t))

(test "a key typed into cat there is echoed, also one typed while a large file is saved beside the start"
  (let ([b (files:visit (string-append remote-test/typing:folder "large.txt"))])
    ;; It is too much to undo, which undo says.
    (test-runner:reports-during (lambda () (buffers:insert! b 1 (make-string 10000000 #\x)) (test-user:settle)))
    (let ([t #f] [saving (spawn-task (lambda (restore) (files:save-buffer b)))])
      (set! t (remote-test/typing:start '("cat")))
      (terminal-test:show! t)
      (remote-test/typing:type! "h" "e" "l" "l" "o" "RET")
      (terminal-test:wait-for t "hello\nhello")
      (test-runner:join saving)
      (check-equal? 10000000 (string-length (remote-test:read-text (remote-test/typing:there "large.txt"))))
      (buffers:kill! t))))

(test "a key held behind a command that waits for 12 seconds is not typed, nor is what follows it until C-g, which is not sent"
  (remote-test/typing:keeper! "held")
  (remote-test/typing:type! "a")
  (test-runner:wait-until (lambda () (string=? "a" (remote-test/typing:reached "held"))))
  (let ([resume #f])
    (tables:set! web:input-handlers "wait" (lambda (client item) (web:suspend-holding-input (lambda (r) (set! resume r)))))
    (web:post-input! (test-user:client) '(("type" . "wait")))
    (test-runner:wait-until (lambda () resume))
    (remote-test/typing:type! "b")
    (timers:sleep 12)
    (resume void))
  (remote-test/typing:wait-until-shown "1 key did not reach box; C-g to type again")
  (check-equal? (map (lambda (key) "1 key did not reach box; C-g to type again") '("c" "d"))
    (map condition-message (test-runner:reports-during (lambda () (remote-test/typing:type! "c" "d") (test-user:settle)))))
  (check (remote-test/typing:shown? "1 key did not reach box; C-g to type again"))
  (remote-test/typing:go-on!)
  (remote-test/typing:type! "e")
  (test-runner:wait-until (lambda () (string=? "ae" (remote-test/typing:reached "held"))) (lambda () (remote-test/typing:reached "held")))
  (check-equal? #f (remote-test/typing:shown? "did not reach")))

(test "keys and a paste typed in a cut of 15 seconds are not typed after it, nor what follows them, and the user is told how many"
  (remote-test/typing:keeper! "cut")
  (remote-test/typing:cut! 12)
  (remote-test/typing:type! "a" "b")
  (remote-test/typing:paste! "pasted")
  (remote-test/typing:wait-until-shown "2 keys and 1 paste did not reach box; C-g to type again")
  (remote-test/typing:mend!)
  (test-runner:reports-during (lambda () (remote-test/typing:type! "c") (timers:sleep 1)))
  (check-equal? "" (remote-test/typing:reached "cut"))
  (remote-test/typing:go-on!)
  (remote-test/typing:type! "d")
  (test-runner:wait-until (lambda () (string=? "d" (remote-test/typing:reached "cut"))) (lambda () (remote-test/typing:reached "cut"))))

(define (losing next process bytes age on-lost)
  (if (equal? bytes (string->utf8 "a")) (on-lost (jobs:loss not-done)) (next process bytes age on-lost)))

(test "a C-g sooner than a second after keys were lost was meant for the program, and only shows the line again"
  (remote-test/typing:keeper! "blind")
  (advice-add! processes:send! losing)
  (test-runner:reports-during
    (lambda ()
      ;; Typed ahead, before a page could draw anything.
      (remote-test/typing:type! "a" "C-g" "b")
      (remote-test/typing:wait-until-shown "1 key did not reach box; C-g to type again")
      (remote-test/typing:type! "C-g" "c")
      (test-user:settle)))
  (advice-remove! processes:send! losing)
  (timers:sleep .3)
  (check (remote-test/typing:shown? "1 key did not reach box; C-g to type again"))
  (check-equal? "" (remote-test/typing:reached "blind"))
  (remote-test/typing:go-on!)
  (remote-test/typing:type! "d")
  (test-runner:wait-until (lambda () (string=? "d" (remote-test/typing:reached "blind"))) (lambda () (remote-test/typing:reached "blind"))))

(remote-test:clean-up! (getenv "HOME"))
