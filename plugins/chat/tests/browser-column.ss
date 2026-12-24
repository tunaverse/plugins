#!tuna
(import (tuna) (test) (test-browser) (cdp page) (design-tokens) (views) (chat) (chat conversation) (chat-test fake-talks) (chat-test fake-agents) (chat-test))

(define page (test-browser:open (page-options [width 1600] [height 900] [color-scheme (color-scheme light)])))

(define e (chat-test/fake-talks:start 'echo (getenv "HOME")))

(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))

(define (right-edge r) (+ (rectangle-x r) (rectangle-width r)))

(test "a chat's text is a column narrower than a wide view, centred in it"
  (chat/conversation:show! e)
  (chat-test/fake-talks:reply! e "Hello")
  (test-browser:wait-for-applied page)
  (let* ([in-view (format "[data-view=\"~a\"] .view-lines" (views:id (chat-test:view)))]
         [lines (box in-view)] [column (box (string-append in-view " .chat"))]
         [left (- (rectangle-x column) (rectangle-x lines))] [right (- (right-edge lines) (right-edge column))])
    (check (> left 0))
    (check-compare (lambda (a b) (< (abs (- a b)) 1)) left right)))

(test "your message and a reply end at their last paragraph, list or code block, with no space under it"
  (chat-test/fake-talks:add! e 'user "One.\n\nTwo.")
  (chat-test/fake-talks:reply! e "- one\n- two")
  (chat-test/fake-talks:reply! e "```\ncode\n```")
  (test-browser:wait-for-applied page)
  (let ([spaces (lambda (selector)
                  (test-browser:call (lambda () (map (lambda (el) (element-style el "margin-bottom")) (page-query page selector)))))])
    (check-equal? '("0px") (spaces ".chat-user-message > .node:last-child > *"))
    (check-equal? '("0px" "0px" "0px") (spaces ".chat-reply > .node:last-child > *"))))

(test "a question's title of several lines stands line below line"
  (chat-test/fake-talks:ask! e "d1" "echo ok\nrm -rf /" 'buttons)
  (test-browser:wait-for-applied page)
  (let ([boxes (test-browser:call (lambda () (map element-box (page-query page ".chat-question .chat-header .line"))))])
    (check-equal? 2 (length boxes))
    (check-equal? (rectangle-x (car boxes)) (rectangle-x (cadr boxes)))
    (check (>= (rectangle-y (cadr boxes)) (+ (rectangle-y (car boxes)) (rectangle-height (car boxes)))))))
