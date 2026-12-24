#!tuna
(plugin (pi-test turns))
(import (tuna) (agents) (pi client) (chat) (chat conversation) (test-pi) (test-user) (test-runner) (pi-test chat))

(define (agent chat) (car (agents:in-buffer (chat/conversation:buffer chat))))

(define (state chat) (let ([a (agent chat)]) (list (agents:status a) (agents:description a))))

(define (wait-for-state expected chat)
  (test-runner:wait-for-value expected (lambda () (state chat)))
  (test-user:settle))

(define (stamp)
  (let ([d (current-date 0)])
    (format "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d.~3,'0dZ" (date-year d) (date-month d) (date-day d) (date-hour d)
      (date-minute d) (date-second d) (div (date-nanosecond d) 1000000))))

;; test-pi dates every entry in the past, where a turn is no news.
(define (entry-now id parent message)
  (map (lambda (field) (if (equal? (car field) "timestamp") (cons "timestamp" (stamp)) field)) (test-pi:entry id parent message)))

(define (starts! f) (test-pi:say! f (test-pi:event "agent_start")))

(define (settles! f) (test-pi:say! f (test-pi:event "agent_settled" '("aborted" . #f))))

(define (turn! f id message)
  (starts! f)
  (test-pi:append-entry! f (entry-now id #f message))
  (test-pi:say! f (test-pi:event "message_start" (cons "message" (test-pi:assistant-message "pending")))
                  (test-pi:event "message_end" (cons "message" message)))
  (settles! f))

(define (snapshot! f . runs)
  (test-pi:say! f
    (test-pi:ui-request (stamp) "setWidget" '("widgetKey" . "subagent-async")
      (cons "widgetLines"
        (vector (format "PI_SUBAGENT_ASYNC_JSON:{\"kind\":\"pi-subagents.async-status-snapshot\",\"version\":1,\"runs\":[~{~a~^,~}]}" runs))))))

(define (now) (let ([t (current-time 'time-utc)]) (+ (* 1000 (time-second t)) (div (time-nanosecond t) 1000000))))

(define (run id label state . more)
  (format "{\"id\":~s,\"kind\":\"subagent\",\"label\":~s,\"state\":~s,\"startedAt\":~a,\"updatedAt\":~a~a}" id label state
    (- (now) 1000) (now) (apply string-append more)))
