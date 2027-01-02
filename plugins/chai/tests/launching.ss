#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (agents) (agents launchers) (chai client) (chai records) (chai) (chat) (chat conversation) (buffers) (layout))

(chai-test:serve! "(import (openai))" "(options:set! openai:key '(command \"echo none\"))")

(define reports '())
(define data #f)

(define (start! prompt model thinking access)
  (set! reports '())
  (spawn-task
    (lambda (restore)
      (guard (c [#t (void)])
        ((agents/launchers:launcher-start! (agents/launchers:launcher-of 'chai)) (chai-test:work) "Job" prompt model thinking access
          (lambda (d) (set! data d))
          (lambda report (set! reports (cons report reports))))))))

(define (ends-with status) (test-runner:wait-for-value status (lambda () (and (pair? reports) (car (car reports))))))

(layout:switch-to-buffer (buffers:make "elsewhere" ""))

(test "what Chai offers is told without a session"
  (let ([o (test-runner:join (spawn-task (lambda (restore) ((agents/launchers:launcher-offered (agents/launchers:launcher-of 'chai)) (chai-test:work) #f))))])
    (check-equal? "stand-in/stand-in" (agents/launchers:offers-model o))
    (check (pair? (agents/launchers:offers-models o)))
    (check-equal? '() (chai/client:chats))))

(test "work kept to reading cannot use another tool, also when its session is opened again, and its chat goes with it"
  (start! (chai-test:script "tried" (list (chai-test:tool "write" "path" "made.txt" "content" "x"))) "stand-in/stand-in" #f 'read-only)
  (ends-with 'finished)
  (check (not (file-exists? (string-append (chai-test:work) "/made.txt"))))
  (test-runner:wait-until (lambda () (null? (chai/client:chats))))
  (test-runner:wait-for-value '("Finished: tried") (lambda () (map agents:description (agents:all))))
  ((agents/launchers:launcher-open! (agents/launchers:launcher-of 'chai)) data)
  (chai-test:waiting-for (lambda () (pair? (chai/client:chats))))
  (chai-test:waiting-for (lambda () (chai-test:contains? (test-user:element-text (test-user:screen)) "tried")))
  (chai-test:ask-and-wait! (car (chai/client:chats)) (chai-test:script "again" (list (chai-test:tool "write" "path" "made.txt" "content" "x"))))
  (check (not (file-exists? (string-append (chai-test:work) "/made.txt"))))
  (chai/client:close! (car (chai/client:chats))))

(test "with every tool it may"
  (layout:switch-to-buffer (buffers:find "elsewhere"))
  (start! (chai-test:script "made" (list (chai-test:tool "write" "path" "made.txt" "content" "x"))) #f #f 'full)
  (ends-with 'finished)
  (check (file-exists? (string-append (chai-test:work) "/made.txt"))))

(test "a model that Chai does not have, and an effort the model does not have, fail before the prompt"
  (for-each
    (lambda (model effort error)
      (start! "hello" model effort 'full)
      (ends-with 'failed)
      (check-equal? error (cadr (car reports))))
    '("openai/gone" "no/such" #f) '(#f #f "huge")
    '("Chai has no model openai/gone" "no plugin gives the vendor no" "stand-in/stand-in has no effort huge; it has none")))

(define (made? name) (file-exists? (string-append (chai-test:work) "/" name)))

(define (background command) (chai-test:script "gone on" (list (chai-test:tool "bash" "command" command "background" #t))))

(test "work goes on until a command it left in the background has ended, and what follows from that"
  (start! (background "sleep 2; touch later.txt") #f #f 'full)
  (ends-with 'finished)
  (check (made? "later.txt"))
  (check-equal? '(running finished) (reverse (map car reports)))
  (test-runner:wait-until (lambda () (null? (chai/client:chats)))))

(test "stopping work whose own turn is over ends its command and its subagent"
  (for-each
    (lambda (prompt file)
      (start! prompt #f #f 'full)
      (chai-test:waiting-for (lambda () (made? (string-append file ".begun"))))
      (chai-test:waiting-for (lambda () (not (chai/client:session-busy? (car (chai/client:chats))))))
      ((agents/launchers:launcher-stop! (agents/launchers:launcher-of 'chai)) data)
      (ends-with 'stopped)
      (test-runner:wait-until (lambda () (null? (chai/client:chats))))
      (chai-test:seconds-pass 5)
      (check (not (made? file))))
    (list (background "touch command.begun; sleep 4; touch command")
      (chai-test:script "waiting"
        (list (chai-test:tool "subagent" "title" "Scout" "task"
                (chai-test:script "child done" (list (chai-test:tool "bash" "command" "touch child.begun; sleep 4; touch child")))))))
    '("command" "child")))

(test "what holds it to reading outlasts a restart of Tuna before Chai has the session"
  (for-each
    (lambda (file)
      (let-values ([(status errors) (test-runner:run-file file (string-append (getenv "HOME") "/limited"))])
        (check-equal? '(0 "") (list status errors))))
    '("limited/unsent.ss" "limited/used.ss")))
