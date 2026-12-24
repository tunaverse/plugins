#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (keys) (views) (layout) (buffers) (document) (editing) (echo-area)
        (views-test settled) (views-test reader) (views-test prose))

(define page (test-browser:open (page-options [width 700] [height 600]) views-test/reader:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "prose") (views-test/prose:text 40)))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (messages) (test-browser:call (lambda () (map element-text (page-query page ".echo-area-message")))))

(test "Down while the echo area shows a message moves the cursor of the selected view a row down, as the page lays the rows out: the echo area's own view takes no key"
  (let* ([doc (buffers:document b)] [start (+ (document:line-start doc 2) 30)])
    (views:set-point! v start)
    (echo-area:message! "Hello")
    (test-browser:wait-for-applied page)
    (settle!)
    (check-equal? '("Hello") (messages))
    (let ([want (cdr (assoc "pos" (evaluate (views-test/reader:call "move" (views:id v) (views-test/reader:plain b) start 1 'null 1))))])
      (check (< start want (document:line-start doc 3)))
      (check-equal? '()
        (test-runner:reports-during (lambda () (test-browser:press! page "<down>") (settle!))))
      (check-equal? want (views:point v)))))

(test "every key that the keymaps in force while the echo area shows a message give to the commands that move by rows moves the cursor of the selected view to where the reader lands it, and reports nothing"
  (let* ([doc (buffers:document b)] [start (+ (document:line-start doc 4) 30)])
    (for-each
      (lambda (command rows)
        (views:set-point! v start)
        (echo-area:message! "Hello")
        (test-browser:wait-for-applied page)
        (settle!)
        (let ([keys (views:with-view v (keys:where-is (test-browser:client page) command))])
          (check (pair? keys))
          (for-each
            (lambda (key)
              (views:set-point! v start)
              (echo-area:message! "Hello")
              (test-browser:wait-for-applied page)
              (settle!)
              (check-equal? '("Hello") (messages))
              (let ([want (cdr (assoc "pos" (evaluate (views-test/reader:call "move" (views:id v) (views-test/reader:plain b) start 1 'null rows))))])
                (check (not (= want start)))
                (check-equal? '()
                  (test-runner:reports-during (lambda () (test-browser:press! page key) (settle!))))
                (check-equal? want (views:point v))))
            keys)))
      (list editing:next-line editing:previous-line)
      '(1 -1))))
