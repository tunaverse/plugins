#!tuna
(import (tuna) (test) (test-user) (layout) (views) (buffers) (options) (keys) (commands) (echo-area) (dired))

(define (shown-buffer) (views:buffer (layout:selected-view)))

(define (own-wrap b)
  (buffers:with-buffer b (and (options:local? views:wrap-lines) (views:wrap-lines))))

(define (fresh!) (test-user:show! "one |two\nthree\n"))

(test "C-x x t runs views:toggle-wrap-lines"
  (check-equal? (list "C-x x t") (keys:where-is (test-user:client) views:toggle-wrap-lines)))

(test "C-x x t gives the buffer a local value the opposite of what the view shows, and says so; the global value is unchanged"
  (fresh!)
  (test-user:press! "C-x x t")
  (check-equal? (list #f "views:wrap-lines disabled in current buffer" #t)
                (list (own-wrap (shown-buffer)) (echo-area:current-message) (options:setting views:wrap-lines)))
  (test-user:press! "C-x x t")
  (check-equal? (list #t "views:wrap-lines enabled in current buffer")
                (list (own-wrap (shown-buffer)) (echo-area:current-message))))

(test "with the global value #f, C-x x t turns wrapping on in the buffer only"
  (options:set! views:wrap-lines #f)
  (fresh!)
  (let ([b (shown-buffer)] [other (buffers:make (buffers:free-name "other") "x\n")])
    (test-user:press! "C-x x t")
    (check-equal? '(#t #f) (list (own-wrap b) (buffers:with-buffer other (views:wrap-lines)))))
  (options:unset! views:wrap-lines))

(test "a prefix argument of 1 or more turns wrapping on whatever its state, one below 1 turns it off"
  (let ([with-prefix (lambda (state prefix)
                       (fresh!)
                       (buffers:with-buffer (shown-buffer) (options:set-local! views:wrap-lines state))
                       (test-user:press! prefix)
                       (test-user:press! "C-x x t")
                       (own-wrap (shown-buffer)))])
    (check-equal? '((#t #t) (#t #t) (#t #t) (#f #f) (#f #f))
                  (map (lambda (prefix) (list (with-prefix #t prefix) (with-prefix #f prefix)))
                       '("C-u" "M-5" "M-1" "M--" "M-0")))))

(test "a view's own value hides the buffer's: the buffer's value is set, and the message says the view keeps its own"
  (fresh!)
  (let ([v (layout:selected-view)])
    (views:set-option! v views:wrap-lines #t)
    (test-user:press! "C-x x t")
    (check-equal? (list #f #t "views:wrap-lines disabled in current buffer; this view keeps its own value")
                  (list (own-wrap (shown-buffer)) (views:call-with-view v views:wrap-lines) (echo-area:current-message)))
    (views:remove-option! v views:wrap-lines)))

(test "in a listing, whose mode keeps lines from wrapping, C-x x t turns wrapping on"
  (let ([folder (string-append (getenv "HOME") "/listed")])
    (mkdir folder)
    (layout:switch-to-buffer (dired:visit folder))
    (check-equal? #f (buffers:with-buffer (shown-buffer) (views:wrap-lines)))
    (test-user:press! "C-x x t")
    (check-equal? #t (buffers:with-buffer (shown-buffer) (views:wrap-lines)))))

(test "called from code it sets the value given and says nothing"
  (fresh!)
  (echo-area:message! "Before")
  (views:toggle-wrap-lines (shown-buffer) #f)
  (check-equal? (list #f "Before") (list (own-wrap (shown-buffer)) (echo-area:current-message)))
  (check-raises assertion-violation? (views:toggle-wrap-lines (shown-buffer) 'yes))
  (let ([gone (buffers:make (buffers:free-name "gone") "")])
    (buffers:kill! gone)
    (check-raises assertion-violation? (views:toggle-wrap-lines gone #t))))
