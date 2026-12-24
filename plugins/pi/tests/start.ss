#!tuna
(import (tuna) (test) (test-runner) (hooks) (options) (processes) (json) (pi client) (test-pi) (pi-test))

(define home (getenv "HOME"))

(test "a chat runs Pi in its folder, in Pi's mode for editors, on a session id pi chooses, its error output kept apart"
  (pi-test:activities!)
  (let* ([chat (pi/client:start home)] [activity (pi/client:chat-activity chat)] [f (pi-test:fake chat)] [args (test-pi:arguments f)])
    (check-equal? #t (pi/client:chat? chat))
    (check-equal? 'starting activity)
    (check-equal? '("--mode" "rpc" "--session-id") (list-head args 3))
    (check-equal? 36 (string-length (list-ref args 3)))
    (check-equal? home (test-pi:folder f))
    (check-equal? home (pi/client:chat-directory chat))
    (check (bytevector? (processes:error-output (pi/client:chat-process chat))))
    (pi-test:idle chat)
    (check-equal? '(idle) (pi-test:activities!))
    (check-equal? (list-ref args 3) (pi/client:chat-session-id chat))))

(test "a chat's folder is as files:expanded-path gives it, so it is the same folder after a restart"
  (let ([chat (pi/client:start (string-append home "/./gone/../"))])
    (check-equal? (string-append home "/") (pi/client:chat-directory chat))
    (check-equal? home (test-pi:folder (pi-test:fake chat)))
    (pi/client:stop! chat)))

(test "once Pi answers, the chat has Pi's state: model, thinking level, session, compaction, use and commands, and an empty transcript"
  (let* ([chat (pi-test:started home)] [f (pi-test:fake chat)])
    (test-runner:wait-until (lambda () (= 4 (length (test-pi:requests f)))))
    (check-equal? '("get_state" "get_entries" "get_session_stats" "get_commands") (test-pi:request-types f))
    (let ([m (pi/client:chat-model chat)])
      (check-equal? '(#t "fake" "fake-model" "Fake Model" 200000 #t)
        (list (pi/client:model? m) (pi/client:model-provider m) (pi/client:model-id m) (pi/client:model-name m) (pi/client:model-context-window m)
              (pi/client:model-reasoning? m))))
    (check-equal? '("medium" #f #t) (list (pi/client:chat-thinking-level chat) (pi/client:chat-session-name chat) (pi/client:chat-auto-compaction? chat)))
    (check-equal? (string-append "/sessions/" (pi/client:chat-session-id chat) ".jsonl") (pi/client:chat-session-file chat))
    (test-runner:wait-until (lambda () (pi/client:chat-usage chat)))
    (let ([u (pi/client:chat-usage chat)])
      (check-equal? '(#t 1234 0.41 23/100 200000)
        (list (pi/client:usage? u) (pi/client:usage-tokens u) (pi/client:usage-cost u) (pi/client:usage-context-share u) (pi/client:usage-context-window u))))
    (check-equal? '() (pi/client:chat-transcript chat))))

(test "pi/client:chats lists the live chats oldest first, and starting on a session a live chat holds gives that chat"
  (for-each pi/client:stop! (pi/client:chats))
  (let* ([chat (pi/client:start home)] [other (pi/client:start home "fixed-session")])
    (check-equal? (list chat other) (pi/client:chats))
    (check (eq? other (pi/client:start "/elsewhere" "fixed-session")))
    (check (eq? chat (pi/client:start home (pi/client:chat-session-id chat))))
    (check-equal? '("--session-id" "fixed-session" "--extension") (list-head (list-tail (test-pi:arguments (pi-test:fake other)) 2) 3))
    (for-each pi/client:stop! (pi/client:chats))))

(test "pi/client:chat-changed is called when a chat starts and when it ends"
  (let* ([seen '()] [note (lambda (c) (set! seen (cons c seen)))])
    (hooks:add! pi/client:chat-changed note)
    (let ([chat (pi/client:start home)])
      (check (memq chat seen))
      (set! seen '())
      (pi/client:stop! chat)
      (check-equal? (list chat) seen))
    (hooks:remove! pi/client:chat-changed note)))

(test "a chat works in an absolute folder"
  (check-equal? '(pi/client:start "not an absolute path") (pi-test:violation (lambda () (pi/client:start "src/tuna"))))
  (check-equal? '(pi/client:start "not an absolute path") (pi-test:violation (lambda () (pi/client:start 'here)))))

(test "Pi's commands are read when Pi starts and after each settle"
  (let* ([chat (pi-test:started home)] [f (pi-test:fake chat)])
    (test-pi:answer! f "get_commands"
      (lambda (r)
        '(("commands" . #((("name" . "review") ("description" . "Review the diff") ("source" . "extension"))
                          (("name" . "fix-tests") ("description" . "Fix failing tests") ("source" . "prompt"))
                          (("name" . "skill:pdf") ("source" . "skill")))))))
    (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f)))
    (test-runner:wait-until (lambda () (= 3 (length (pi/client:chat-commands chat)))))
    (check-equal? '((#t "review" "Review the diff" extension) (#t "fix-tests" "Fix failing tests" prompt) (#t "skill:pdf" "" skill))
      (map (lambda (c) (list (pi/client:slash-command? c) (pi/client:slash-command-name c) (pi/client:slash-command-description c)
                             (pi/client:slash-command-source c)))
           (pi/client:chat-commands chat)))
    (pi/client:stop! chat)))

(test "the closed sets are forms that refuse a misspelling"
  (check-equal? '(idle confirm error running) (list (pi/client:activity idle) (pi/client:method confirm) (pi/client:stop error) (pi/client:tool-state running)))
  (check-raises (lambda (c) (and (syntax-violation? c) (string=? "universe of activity does not include specified symbol" (condition-message c))))
                (load-module! '(pi-test misspelled-activity))))

(define (start-refusal directory)
  (guard (c [(error? c) (condition-message c)])
    (pi/client:start directory)
    #f))

(test "pi refuses a Pi older than 1.5.0, asking its version whenever pi/client:command changes"
  (test-pi:set-version! "1.4.2")
  (check-equal? '("Pi 1.4.2 is older than 1.5.0, the version pi supports")
    (pi-test:reports-after (lambda () (options:set! pi/client:command '("pi" "--approve"))) 1))
  (check-equal? "Pi 1.4.2 is older than 1.5.0, the version pi supports" (start-refusal "/tmp"))
  (test-pi:set-version! "1.5.3")
  (options:set! pi/client:command '("pi"))
  (test-runner:wait-until (lambda () (not (start-refusal "/tmp"))))
  (for-each pi/client:stop! (pi/client:chats)))

(define (write-lines! path lines)
  (call-with-output-file path (lambda (p) (for-each (lambda (l) (put-string p l) (newline p)) lines)) 'replace))

(test "a folder's sessions are read from Pi's files, newest first: id, name, first message on one line, count and time"
  (let ([folder (string-append home "/agent/sessions/--home-groucho-src-tuna--")])
    (system (string-append "mkdir -p " folder))
    (write-lines! (string-append folder "/2026-11-01_aaa.jsonl")
      (list (json->string '(("type" . "session") ("version" . 3) ("id" . "aaa") ("cwd" . "/home/groucho/src/tuna")))
            (json->string (test-pi:entry "s" #f '(("role" . "system") ("content" . "") ("timestamp" . 0))))
            (json->string (test-pi:entry "u" "s" (test-pi:user-message "Fix the\nbuild")))
            (json->string (test-pi:entry "a" "u" (test-pi:assistant-message "stop" (test-pi:text-block "Done"))))
            (json->string '(("type" . "session_info") ("id" . "i") ("parentId" . "a") ("name" . "Build fix")))))
    (system (string-append "touch -t 202611011000 " folder "/2026-11-01_aaa.jsonl"))
    (write-lines! (string-append folder "/2026-11-02_bbb.jsonl")
      (list (json->string '(("type" . "session") ("version" . 3) ("id" . "bbb") ("cwd" . "/home/groucho/src/tuna")))
            (json->string (test-pi:entry "u" #f `(("role" . "user") ("content" . #((("type" . "text") ("text" . "Review")))))))))
    (system (string-append "touch -t 202611021000 " folder "/2026-11-02_bbb.jsonl"))
    (write-lines! (string-append folder "/notes.txt") '("not a session"))
    (let ([ss (pi/client:sessions "/home/groucho/src/tuna/")])
      (check-equal? '((#t "bbb" #f "Review" 1 #t) (#t "aaa" "Build fix" "Fix the build" 2 #t))
        (map (lambda (s) (list (pi/client:session? s) (pi/client:session-id s) (pi/client:session-name s) (pi/client:session-first-message s)
                               (pi/client:session-message-count s) (time? (pi/client:session-modified s))))
             ss))
      (check-equal? (string-append folder "/2026-11-02_bbb.jsonl") (pi/client:session-file (car ss)))
      (check (time>? (pi/client:session-modified (car ss)) (pi/client:session-modified (cadr ss)))))))

(test "a folder with no sessions has none, and pi/client:sessions takes only an absolute folder"
  (check-equal? '() (pi/client:sessions "/nowhere"))
  (check-equal? '(pi/client:sessions "not an absolute path") (pi-test:violation (lambda () (pi/client:sessions 'x))))
  (check-equal? '(pi/client:sessions "not an absolute path") (pi-test:violation (lambda () (pi/client:sessions "~/src")))))
