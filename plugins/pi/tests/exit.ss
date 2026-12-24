#!tuna
(import (tuna) (test) (test-runner) (hooks) (options) (processes) (pi client) (test-pi) (pi-test) (pi-test reopening) (processes-test holding))

(define chat (pi-test:started (getenv "HOME")))

(define first-process (pi/client:chat-process chat))

(test "when Pi exits, what waited for Pi is refused, and the chat says so with the end of Pi's error output"
  (let ([f (pi-test:fake chat)])
    (test-pi:hold! f "get_last_assistant_text")
    (let ([t (pi-test:in-task (lambda () (pi/client:last-reply chat)))])
      (test-pi:take-held! f "get_last_assistant_text")
      (test-pi:exit! f 3 "loading extensions\nFatal: out of memory\n")
      (check-equal? '(refused "Pi has ended") (pi-test:outcome t))))
  (test-runner:wait-until (lambda () (eq? (pi/client:chat-activity chat) 'exited)))
  (check-equal? '((notice error "Pi exited with status 3.\nloading extensions\nFatal: out of memory\n")) (pi-test:transcript chat))
  (check-equal? '(refused "Pi has ended") (pi-test:refusal (lambda () (pi/client:send! chat "Hi")))))

(test "restarting starts Pi again on the chat's session and swaps it in once it answers, the exit's notice gone"
  (let ([session (pi/client:chat-session-id chat)])
    (pi/client:restart! chat)
    (let ([g (pi-test:fake chat)])
      (pi-test:answered g 5)
      (check (not (eq? first-process (pi/client:chat-process chat))))
      (check-equal? 'idle (pi/client:chat-activity chat))
      (check-equal? session (list-ref (test-pi:arguments g) 3))
      (check-equal? '() (pi/client:chat-transcript chat)))))

(test "Pi refuses a restart while it works, since two Pis on one session would each write their own tree"
  (let ([g (pi-test:fake chat)])
    (check-equal? #f (pi/client:chat-working? chat))
    (test-pi:say! g (test-pi:event "agent_start"))
    (test-runner:wait-until (lambda () (eq? (pi/client:chat-activity chat) 'thinking)))
    (check-equal? #t (pi/client:chat-working? chat))
    (check-equal? '(refused "Pi is working; two Pis on one session would each write their own tree")
      (pi-test:refusal (lambda () (pi/client:restart! chat))))
    (test-pi:say! g (test-pi:event "agent_settled" '("aborted" . #f)))
    (pi-test:idle chat)))

(test "a restart of an idle Pi stops the old one once the new one answers"
  (let ([second-process (pi/client:chat-process chat)])
    (pi/client:restart! chat)
    (test-runner:wait-until (lambda () (processes:status second-process)))
    (check (not (eq? second-process (pi/client:chat-process chat))))
    (check-equal? '(-1 idle) (list (processes:status second-process) (pi/client:chat-activity chat)))))

(test "what the new Pi says before it answers, as its extensions set statuses and ask, reaches the chat once it is swapped in"
  (let ([speak-first
         (lambda (f)
           (test-pi:answer! f "get_state"
             (lambda (r)
               (test-pi:say! f (test-pi:ui-request "s1" "setStatus" '("statusKey" . "pool") '("statusText" . "1 pool(s)"))
                               (test-pi:ui-request "q1" "confirm" '("title" . "Trust?")))
               (test-pi:state f))))])
    (hooks:add! test-pi:fake-started speak-first)
    (pi/client:restart! chat)
    (hooks:remove! test-pi:fake-started speak-first)
    (test-runner:wait-until (lambda () (pair? (pi/client:chat-dialogs chat))))
    (check-equal? '((("pool" . "1 pool(s)")) ("Trust?"))
      (list (pi/client:chat-statuses chat) (map pi/client:dialog-title (pi/client:chat-dialogs chat))))))

(test "a restart whose new Pi ends before it answers is refused, and the old Pi stays"
  (let ([before (pi/client:chat-process chat)] [end-first (lambda (f) (test-pi:answer! f "get_state" (lambda (r) (test-pi:exit! f 1 "") #f)))])
    (hooks:add! test-pi:fake-started end-first)
    (check-equal? '(refused "Pi has ended") (pi-test:refusal (lambda () (pi/client:restart! chat))))
    (hooks:remove! test-pi:fake-started end-first)
    (check (eq? before (pi/client:chat-process chat)))
    (check-equal? 'idle (pi/client:chat-activity chat))))

(test "a restart whose task is stopped or quit before the new Pi answers ends the new Pi, and the old one stays the chat's, saved too"
  (for-each
    (lambda (end-task!)
      (let ([before (pi/client:chat-process chat)])
        (let-values ([(task new) (pi-test/reopening:unanswered-restart chat)])
          (check-equal? '(refused "Pi is being restarted") (pi-test:refusal (lambda () (pi/client:restart! chat))))
          (end-task! task)
          (check (processes-test/holding:ended-within? (list (car (last-pair (pi-test/reopening:started-pids (getenv "HOME"))))) 5)))
        (check (eq? before (pi/client:chat-process chat)))
        (check-equal? 'idle (pi/client:chat-activity chat))
        (check-equal? #f (processes:status before))
        (check-equal? (processes:id before) (pi-test/reopening:saved-held-id (pi/client:chat-session-id chat)))))
    (list stop-task cancel-task)))

(test "a Pi that answers nothing as it starts can be restarted, and ends before another starts"
  (let ([ask-only (lambda (f)
                    (test-pi:hold! f "get_state")
                    (test-pi:say! f (test-pi:ui-request "q1" "confirm" '("title" . "Trust?"))))])
    (hooks:add! test-pi:fake-started ask-only)
    (let* ([silent (pi/client:start (getenv "HOME"))] [old (pi/client:chat-process silent)] [ended-first? #f]
           [look (lambda (f) (set! ended-first? (and (processes:status old) #t)))])
      (test-runner:wait-until (lambda () (pair? (pi/client:chat-dialogs silent))))
      (hooks:remove! test-pi:fake-started ask-only)
      (check-equal? 'starting (pi/client:chat-activity silent))
      (hooks:add! test-pi:fake-started look)
      (pi/client:restart! silent)
      (pi-test:idle silent)
      (hooks:remove! test-pi:fake-started look)
      (check ended-first?)
      (check-equal? '() (pi/client:chat-dialogs silent))
      (check-equal? 6 (length (test-pi:arguments (pi-test:fake silent))))
      (pi/client:stop! silent))))

(test "a chat started on a stopped chat's session waits until its Pi has ended"
  (let ([session (pi/client:chat-session-id chat)] [old (pi/client:chat-process chat)])
    ;; On Linux a stopped program does not end at the hangup, only at the
    ;; kill a second later, so a start that did not wait would find it alive.
    (processes-test/holding:stop-until-continued! (processes:pid old))
    (pi/client:stop! chat)
    (set! chat (pi/client:start (getenv "HOME") session))
    (check (processes:status old))
    (check (not (eq? old (pi/client:chat-process chat))))
    (pi-test:idle chat)))

(test "stopping ends Pi and the chat, and stopping an ended chat does nothing"
  (let ([process (pi/client:chat-process chat)])
    (pi/client:stop! chat)
    (test-runner:wait-until (lambda () (processes:status process)))
    (check-equal? '(() -1) (list (pi/client:chats) (processes:status process)))
    (pi/client:stop! chat)
    (check-equal? '() (pi/client:chats))))

(test "a Pi whose version cannot be read is reported, and a chat whose Pi cannot start says so, naming pi/client:command"
  (check-equal? '("Pi's version could not be read: cannot run no-such-pi: No such file or directory")
    (pi-test:reports-after (lambda () (options:set! pi/client:command '("no-such-pi"))) 1))
  (let ([lost #f])
    (check-equal? '("cannot run no-such-pi: No such file or directory")
      (pi-test:reports-after
        (lambda ()
          (set! lost (pi/client:start "/tmp" "lost-session"))
          (test-runner:wait-until (lambda () (eq? (pi/client:chat-activity lost) 'exited))))
        1))
    (check-equal? '((notice error "Pi could not start: cannot run no-such-pi: No such file or directory. pi/client:command is (\"no-such-pi\")."))
      (pi-test:transcript lost))
    (pi/client:stop! lost)))
