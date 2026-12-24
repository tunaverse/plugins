#!tuna
(plugin (pi-test reopening))
(import (tuna) (test-runner) (processes) (saved) (pi client) (test-pi) (pi-test) (hooks) (processes-test holding))

(define unreachable
  "Pi may still run on this session where this Tuna cannot take it back, as in another Tuna of this data folder; no second Pi is started here.")

(define (unanswered id)
  (format "Pi may still run on this session: held program ~a does not answer, so what it runs is not known; no second Pi is started here." id))

(define (unclaimed)
  (string-append "! (start) processes: held programs that no plugin took back are kept: pi --mode rpc --session-id kept-session --extension "
    (path-parent (path-parent (path-parent (module-file '(pi client))))) "/extension/tuna-tree.js; processes:stop-unclaimed ends them\n"))

(define (chat-on session-id) (find (lambda (c) (equal? session-id (pi/client:chat-session-id c))) (pi/client:chats)))

(define (saved-file home)
  (string-append home "/.local/share/tuna/saved/" (saved:relative-file '(pi client) '%chats)))

(define (saved-chats)
  (let ([file (saved-file (getenv "HOME"))])
    (if (file-exists? file) (call-with-input-file file read) '())))

(define (saved-held-id session-id)
  (exists (lambda (e) (and (equal? session-id (vector-ref e 0)) (vector-ref e 2))) (saved-chats)))

(define (pid-of chat) (let ([p (pi/client:chat-process chat)]) (and p (processes:pid p))))

(define (signal-holder! home name)
  (processes:run "kill" (list name (number->string (processes-test/holding:kept (string-append home "/holder-pid"))))))

;; A holder that is stopped keeps a Tuna that asks for it waiting, so a
;; chat stays between its load and its Pi for as long as a test needs. It
;; cannot see its data folder go either, so one that a failed test left
;; stopped would stay for good, its Pi too.
(define (with-stopped-holder home thunk)
  (signal-holder! home "-STOP")
  (guard (c [#t (signal-holder! home "-CONT") (raise c)])
    (thunk))
  (signal-holder! home "-CONT")
  (void))

(define (started-pids home)
  (call-with-input-file (string-append home "/pi-fakes/started")
    (lambda (p) (let loop ([pids '()]) (let ([pid (read p)]) (if (eof-object? pid) (reverse pids) (loop (cons pid pids))))))))

(define (unanswered-restart chat)
  (let ([new #f])
    (define (hold f) (test-pi:hold! f "get_state") (set! new f))
    (hooks:add! test-pi:fake-started hold)
    (let ([task (pi-test:in-task (lambda () (pi/client:restart! chat)))])
      (test-runner:wait-until (lambda () (and new (member "get_state" (test-pi:request-types new)))))
      (hooks:remove! test-pi:fake-started hold)
      (values task new))))

;; Returns once the chat's saved entry names its Pi, whose holder has yet to
;; start.
(define (start-slowly! session-id)
  (processes-test/holding:slow-holders! 3)
  (let ([chat (pi/client:start (getenv "HOME") session-id)])
    (processes-test/holding:keep! "held-id" (processes:id (pi/client:chat-process chat)))
    (test-runner:wait-until
      (lambda ()
        (and (saved-held-id session-id) (processes-test/holding:starting? (processes:id (pi/client:chat-process chat))))))))
