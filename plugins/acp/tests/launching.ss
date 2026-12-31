#!tuna
(import (tuna) (test) (test-runner) (tables) (agents) (agents launchers) (buffers) (layout) (chat conversation) (acp client) (acp) (acp-test) (acp-test fake))

(define home (getenv "HOME"))

(tables:set! acp/client:agents 'fake
  (acp/client:agent "Fake" (acp-test/fake:command) [environment '(("ACP_FAKE_EFFORT" . "yes"))]
    [reading-meta '(("fake" . (("reads" . #t))))] [reading-options '(("mode" . "plan"))] [full-meta '(("fake" . (("alone" . #t))))] [full-options '(("mode" . "auto"))]))

(tables:set! acp/client:agents 'loose (acp/client:agent "Loose" (acp-test/fake:command)))

(define (launcher name) (agents/launchers:launcher-of name))

(define reports '())
(define data #f)

(define (last-status) (and (pair? reports) (car (car reports))))

(define (start! prompt model thinking access)
  (set! reports '())
  (set! data #f)
  (spawn-task
    (lambda (restore)
      (guard (c [#t (void)])
        ((agents/launchers:launcher-start! (launcher 'fake)) home "Job" prompt model thinking access
          (lambda (d) (set! data d))
          (lambda report (set! reports (cons report reports))))))))

(define (ends-with status) (test-runner:wait-for-value status last-status))

(define (pid) (car (reverse (acp-test/fake:started))))

(define (ref object . keys)
  (fold-left (lambda (v key) (let ([p (and (pair? v) (assoc key v))]) (and p (cdr p)))) object keys))

(define (requests method) (filter (lambda (m) (equal? method (ref m "method"))) (acp-test/fake:received (pid))))

(define (jobs) (filter (lambda (a) (string=? "Job" (agents:title a))) (agents:all)))

(layout:switch-to-buffer (buffers:make "elsewhere" ""))

(test "work given to an agent has its model, its thinking and what keeps it to reading before its prompt, and its session ends with it"
  (start! "(say \"m1\" \"All read\")" "haiku" "high" 'read-only)
  (ends-with 'finished)
  (test-runner:wait-until (lambda () (null? (acp/client:sessions))))
  (let ([new (car (requests "session/new"))])
    (check-equal? #t (ref new "params" "_meta" "fake" "reads"))
    (check-equal? '#((("configId" . "mode") ("value" . "plan"))) (ref new "params" "configOptions")))
  (check-equal? '("haiku" "high") (map (lambda (m) (ref m "params" "value")) (requests "session/set_config_option")))
  (let ([methods (acp-test/fake:received-methods (pid))])
    (check (memp (lambda (m) (string=? m "session/prompt")) (member "session/set_config_option" methods))))
  (check (acp-test/fake:ended-within? (map cdr (acp-test/fake:children (pid))) 5))
  (test-runner:wait-for-value '("Finished: All read") (lambda () (map agents:description (jobs)))))

(test "its session opened again is still kept to reading"
  ((agents/launchers:launcher-open! (launcher 'fake)) data)
  (test-runner:wait-until (lambda () (pair? (acp/client:sessions))))
  (acp-test:idle (car (acp/client:sessions)))
  (check-equal? #t (ref (car (requests "session/load")) "params" "_meta" "fake" "reads"))
  (check-equal? 1 (length (jobs)))
  (layout:switch-to-buffer (buffers:find "elsewhere"))
  (acp/client:close! (car (acp/client:sessions))))

(test "a model it does not have, a level the model does not have and one it takes no notice of fail before the prompt"
  (for-each
    (lambda (model thinking error)
      (start! "hello" model thinking 'read-only)
      (ends-with 'failed)
      (check-equal? error (cadr (car reports)))
      (check-equal? #f (exists (lambda (m) (equal? "hello" (ref (vector-ref (ref m "params" "prompt") 0) "text"))) (requests "session/prompt")))
      (test-runner:wait-until (lambda () (null? (acp/client:sessions)))))
    '("gone" #f) '(#f "high") '("Fake has no model gone" "Fake has no level of thinking high")))

(test "one with every tool answers what it is asked to allow, where one that only reads would wait"
  (start! "(tool \"t1\" \"Edit notes.txt\" \"edit\") (ask \"t1\") (say \"m2\" \"Done\")" #f #f 'full)
  (ends-with 'finished)
  (check-equal? '("t1 allow-once") (acp-test/fake:answers (pid)))
  (check-equal? #t (ref (car (requests "session/new")) "params" "_meta" "fake" "alone"))
  (start! "(tool \"t2\" \"Edit notes.txt\" \"edit\") (ask \"t2\") (say \"m2\" \"Done\")" #f #f 'read-only)
  (ends-with 'needs-you)
  ((agents/launchers:launcher-stop! (launcher 'fake)) data)
  (ends-with 'stopped)
  (test-runner:wait-until (lambda () (null? (acp/client:sessions)))))

;; Shown before it ends, its chat is the user's and stays.
(define (taken-over!)
  (start! "(say \"m1\" \"Begun\") (gate \"taken\") (say \"m2\" \"Done\")" #f #f 'full)
  (ends-with 'running)
  (let ([s (car (acp/client:sessions))])
    (chat/conversation:show! s)
    (acp-test/fake:open-gate! "taken")
    (ends-with 'finished)
    s))

(define (asks? s text say!)
  (say! s (format "(tool ~s \"Edit notes.txt\" \"edit\") (ask ~s)" text text))
  (test-runner:wait-until (lambda () (pair? (acp/client:waiting-questions s))))
  (check (not (exists (lambda (a) (string=? a (string-append text " allow-once"))) (acp-test/fake:answers (pid)))))
  (layout:switch-to-buffer (buffers:find "elsewhere"))
  (acp/client:close! s))

(test "one that the user takes over asks him, from his first message or his first change of its mode or settings"
  (asks? (taken-over!) "said" acp/client:send!)
  (asks? (taken-over!) "followed" acp/client:follow-up!)
  (for-each
    (lambda (name change!)
      (let ([s (taken-over!)])
        (test-runner:join (spawn-task (lambda (restore) (change! s))))
        (asks? s name acp/client:send-unattended!)))
    '("mode" "setting")
    (list (lambda (s) (acp/client:set-mode! s (car (acp/client:session-modes s))))
      (lambda (s) (let ([o (car (acp/client:session-config-options s))]) (acp/client:set-config-option! s o (acp/client:config-option-value o)))))))

(test "an agent that nothing keeps to reading says so, and refuses"
  (check-equal? #f ((agents/launchers:launcher-unheld (launcher 'fake))))
  (check-equal? "Nothing keeps Loose from changing files, so it is not offered to only read." ((agents/launchers:launcher-unheld (launcher 'loose))))
  (check (acp/client:refused? (guard (c [#t c]) (acp/client:start-unattended 'loose home #t)))))

(test "its models, and the levels of the model given, are told by a session that is closed and is among no chats"
  (define (offered model)
    (let ([o (test-runner:join (spawn-task (lambda (restore) ((agents/launchers:launcher-offered (launcher 'fake)) home model))))])
      (list (agents/launchers:offers-models o) (agents/launchers:offers-model o) (agents/launchers:offers-thinking o) (map car (agents/launchers:offers-thinkings o)))))
  (check-equal? '((("default" . "Default") ("haiku" . "Haiku 5.5")) #f #f ("low")) (offered #f))
  (check-equal? '((("default" . "Default") ("haiku" . "Haiku 5.5")) #f #f ("low" "high")) (offered "haiku"))
  (check-equal? '() (acp/client:sessions))
  (check (acp-test/fake:ended-within? (map cdr (acp-test/fake:children (pid))) 5)))
