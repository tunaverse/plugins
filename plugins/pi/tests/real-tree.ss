#!tuna
(import (tuna) (test) (test-runner) (json) (processes) (chat source) (pi client) (pi))

;; Pi itself runs the extension here, on a session written for it. No
;; model is asked for anything.
(unless (processes:program-path "pi")
  (test-runner:skip-file "Pi is not on the PATH"))

(define home (getenv "HOME"))

(putenv "PI_CODING_AGENT_DIR" (string-append home "/agent"))
(putenv "PI_OFFLINE" "1")

(define folder (string-append home "/agent/sessions/--" (list->string (map (lambda (c) (if (char=? c #\/) #\- c)) (cdr (string->list home)))) "--"))

(define (entry type id parent . fields)
  (append (list (cons "type" type) (cons "id" id) (cons "parentId" (or parent 'null)) '("timestamp" . "2026-01-01T00:00:00.000Z")) fields))

(define (text s) (vector (list '("type" . "text") (cons "text" s))))

(define usage '(("input" . 1) ("output" . 1) ("cacheRead" . 0) ("cacheWrite" . 0) ("totalTokens" . 2)
                ("cost" . (("input" . 0) ("output" . 0) ("cacheRead" . 0) ("cacheWrite" . 0) ("total" . 0)))))

(define (user id parent words) (entry "message" id parent (cons "message" (list '("role" . "user") (cons "content" (text words)) '("timestamp" . 1)))))

(define (reply id parent words)
  (entry "message" id parent
    (cons "message"
      (list '("role" . "assistant") (cons "content" (text words)) '("api" . "x") '("provider" . "x") '("model" . "x") (cons "usage" usage)
            '("stopReason" . "stop") '("timestamp" . 2)))))

(system (string-append "mkdir -p " folder))

(call-with-output-file (string-append folder "/2026-01-01T00-00-00-000Z_c1.jsonl")
  (lambda (p)
    (for-each (lambda (l) (put-string p (json->string l)) (newline p))
      (list (list '("type" . "session") '("version" . 3) '("id" . "c1") '("timestamp" . "2026-01-01T00:00:00.000Z") (cons "cwd" home))
            (user "u1" #f "one") (reply "a1" "u1" "reply one")
            (entry "custom_message" "n1" "a1" '("customType" . "task") '("content" . "the task ended") '("display" . #t) '("details" . (("files" . 3))))
            (user "u2" "a1" "two") (reply "a2" "u2" "reply two")))))

(define s (cdr (assq 'pi:source (chat/source:source-entries))))

(define chat (pi/client:start home "c1"))

(on-exit (lambda () (when (memq chat (pi/client:chats)) (pi/client:stop! chat))))

(define (nodes) ((chat/source:tree-nodes s) chat))

(define (current) (let-values ([(nodes at) (nodes)]) (find (lambda (n) (equal? at (chat/source:node-id n))) nodes)))

(define (describe n) (list (chat/source:node-kind-of n) (chat/source:node-text n) (chat/source:node-parent n)))

(define (move! id from) ((chat/source:tree-send-from! s) chat id #f #f from))

(define (refused thunk) (guard (c [(pi/client:refused? c) (condition-message c)]) (thunk) 'nothing))

(define (items) (map (lambda (i) (if (pi/client:user-message? i) (pi/client:user-message-text i) (car (record-of i)))) (pi/client:chat-transcript chat)))

(define (record-of i)
  (cond
    [(pi/client:reply? i) (map pi/client:text-string (pi/client:reply-parts i))]
    [(pi/client:extension-message? i) (list (pi/client:extension-message-text i))]
    [else '(other)]))

(test-runner:wait-until (lambda () (and (eq? 'idle (pi/client:chat-activity chat)) (pair? (pi/client:chat-transcript chat)))) (lambda () (list (pi/client:chat-activity chat) (map record-of (pi/client:chat-transcript chat)))))

(test "going to an extension's message, Pi says it again where it stood, and the conversation goes on from the copy"
  (check-equal? '("one" "reply one" "two" "reply two") (items))
  (move! "n1" "a2")
  (check-equal? '(note "the task ended" "a1") (describe (current)))
  (check (not (equal? "n1" (chat/source:node-id (current)))))
  (check-equal? '("one" "reply one" "the task ended") (items)))

(test "a move from where the conversation does not stand is refused, and moves nothing"
  (let ([before (chat/source:node-id (current))])
    (check-equal? "the session has gone on since" (refused (lambda () (move! "a2" "u1"))))
    (check-equal? before (chat/source:node-id (current)))))

(test "a move alone is written down, which another Pi on the session reads, and a label is"
  (move! "a2" (chat/source:node-id (current)))
  (check-equal? '(other "[tuna-tree]" "a2") (describe (current)))
  ((chat/source:tree-label! s) chat "u1" "start")
  (pi/client:restart! chat)
  (test-runner:wait-until (lambda () (eq? 'idle (pi/client:chat-activity chat))))
  (check-equal? '("one" "reply one" "two" "reply two") (items))
  (let-values ([(nodes at) (nodes)])
    (check-equal? '("start") (filter values (map chat/source:node-label nodes)))))
