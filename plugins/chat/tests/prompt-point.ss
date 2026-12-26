#!tuna
(import (tuna) (test) (property) (test-user) (test-runner) (agents) (buffers) (document) (views) (layout) (layout-split) (chat) (chat conversation)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test))

(define home (getenv "HOME"))

(define (subagent title status)
  (agents:facts [title title] [program "Sub"] [folder home]
                [activity (if (eq? status 'working) (agents:activity working) (agents:activity idle))]
                [turn (and (not (eq? status 'working))
                           (agents:turn (if (eq? status 'failed) (agents:outcome failed) (agents:outcome finished)) (current-time 'time-utc) #f))]))

(define words "first words\nsecond words")

;; A session once left keeps its draft, which would join the prompt.
(define sessions 0)

(test "whatever either agent does, point that is in the prompt stays where it is in it, in every view"
  (parameterize ([property-cases 30])
    (check-property ([selected-at (integer-in 0 (string-length words))] [other-at (integer-in 0 (string-length words))])
     (let ([t (chat-test/fake-talks:start 'echo home)] [n 0])
       (define (item! kind what) (chat-test/fake-talks:add! t kind what))
       (define (call state)
         (set! n (+ n 1))
         (list (cons 'state state) (cons 'subject (format "make target-~a" n))))
       (define (finish! state)
         (chat-test/fake-talks:talk-items-set! t
           (map (lambda (item)
                  (if (and (eq? (vector-ref item 1) 'tool) (eq? (cdr (assq 'state (vector-ref item 2))) 'running))
                      (vector (vector-ref item 0) 'tool (cons (cons 'state state) (remp (lambda (a) (eq? (car a) 'state)) (vector-ref item 2))))
                      item))
                (chat-test/fake-talks:talk-items t)))
         (chat/conversation:changed! t))
       (chat/conversation:show! t)
       (chat/conversation:set-prompt! t words)
       (test-user:settle)
       (let ([b (chat/conversation:buffer t)] [selected (chat-test:view)])
         (layout-split:split-view! selected (layout-split:direction row))
         (let ([other (find (lambda (v) (not (eq? v selected))) (layout:views))])
           (define (in-prompt v) (- (views:point v) (chat/conversation:prompt-start t)))
           (after-case (lambda () (layout:delete-part! (layout:view-node other)) (chat/conversation:end! t)))
           (views:set-point! selected (+ (chat/conversation:prompt-start t) selected-at))
           (views:set-point! other (+ (chat/conversation:prompt-start t) other-at))
           (test-user:settle)
           (do-steps 30
             [(reply [k (integer-in 0 2)]) (item! 'reply (list-ref '("Done.\n" "```sh\nmake\n```\n" "") k))]
             [(message) (item! 'user "Go on")]
             [(thought) (item! 'thinking "hm")]
             [(notice) (item! 'notice "Trouble")]
             [(run-call) (item! 'tool (call 'running))]
             [(done-call) (item! 'tool (call 'done))]
             [(steps) (item! 'parts (list "Looking.\n" (cons 'thinking "hm") (cons 'tool (call 'done)) (cons 'tool (call 'done))))]
             [(finish [state (element-of '(done failed))]) (finish! state)]
             [(rewind [k (integer-in 0 3)])
              (chat-test/fake-talks:forget-items! t (max 0 (- (length (chat-test/fake-talks:talk-items t)) k)))]
             [(subagents [states (list-of (element-of '(working failed finished)) 0 7)])
              (chat-test/fake-talks:subagents! t (map (lambda (s i) (cons (number->string i) (subagent (format "Task ~a" i) s))) states (iota (length states))))]
             [(ask) (set! n (+ n 1)) (chat-test/fake-talks:ask! t n "Which?" '(((label . "Yes") (key . "y") (value . yes)) ((label . "No") (key . "n") (value . no))))]
             [(answer) (where (pair? (chat-test/fake-talks:talk-questions t)))
              (chat/conversation:answer-question! t (car (car (chat-test/fake-talks:talk-questions t))) 'yes)]
             [(queue [k (integer-in 0 2)]) (chat-test/fake-talks:queue! t (list-head '("wait" "more") k) '())]
             [(parts [above? boolean] [k (integer-in 0 2)])
              ((if above? chat-test/fake-talks:talk-above-set! chat-test/fake-talks:talk-below-set!)
               t (list-head (list chat-test/fake-agents:panel chat-test/fake-agents:panel) k))
              (chat/conversation:changed! t)]
             [(leave-ended) (chat/conversation:leave-ended! t)]
             [(working) (chat-test/fake-talks:working! t #t)]
             [(turn-end) (chat-test/fake-talks:turn-ends! t (agents:turn (agents:outcome finished) (current-time 'time-utc) #f))]
             [(session) (set! sessions (+ sessions 1)) (chat-test/fake-talks:move! t (format "moved-~a" sessions))]
             [always
              (test-user:settle)
              (check-equal? (list selected-at other-at) (list (in-prompt selected) (in-prompt other)))])))))))
