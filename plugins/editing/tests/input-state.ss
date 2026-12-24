#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (commands) (keys) (modes) (layout) (layout-split) (views)
        (buffers) (editing) (editing-test scene))

(define (state) (views:input-state (layout:selected-view) (test-user:client)))

;; C-g after a prefix key is undefined, which is reported.
(define (state-after keys)
  (test-user:press! keys)
  (let ([s (state)])
    (test-runner:reports-during (lambda () (test-user:press! "C-g")))
    s))

(test "the selected view takes typing natively, and every other view takes none"
  (editing-test/scene:show! "abc" 1)
  (check-equal? 'text (state))
  (test-user:press! "C-x 2")
  (let ([other (find (lambda (v) (not (eq? v (layout:selected-view)))) (layout:views))])
    (check-equal? 'off (views:input-state other (test-user:client))))
  (test-user:press! "C-x 1"))

(test "a view takes keys alone while a prefix key or a prefix argument waits, and while a command reads a key"
  (editing-test/scene:show! "abc" 1)
  (check-equal? 'keys (state-after "C-x"))
  (check-equal? 'keys (state-after "C-u"))
  (check-equal? 'keys (state-after "C-q"))
  (check-equal? 'text (state)))

(test "a view takes keys alone where a character key runs a command other than typing, as in a special mode"
  (editing-test/scene:show! "abc" 1)
  (modes:set-major-mode modes:special (views:buffer (layout:selected-view)))
  (check-equal? 'keys (state)))

(test "a view of a secret buffer takes keys alone"
  (let ([b (editing-test/scene:show! "abc" 1)])
    (buffers:with-buffer b (options:set-local! keys:secret? #t))
    (check-equal? 'keys (state))))

(test "a plugin's advice decides a view's input state"
  (editing-test/scene:show! "abc" 1)
  (let ([advice (lambda (next view client) 'keys)])
    (advice-add! views:input-state advice)
    (check-equal? 'keys (state))
    (advice-remove! views:input-state advice)
    (check-equal? 'text (state))))
