(import (tuna) (test) (test-browser) (cdp page) (design-tokens) (views) (chat) (chat-test fake-talks) (chat-test fake-agents) (chat-test))

(define page (test-browser:open (page-options [width 1600] [height 900] [color-scheme (color-scheme light)])))

(define e (chat-test/fake-talks:start 'echo (getenv "HOME")))

(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))

(define (right-edge r) (+ (rectangle-x r) (rectangle-width r)))

(test "a chat's text is a column narrower than a wide view, centred in it"
  (chat:show! e)
  (chat-test/fake-talks:reply! e "Hello")
  (test-browser:wait-for-applied page)
  (let* ([in-view (format "[data-view=\"~a\"] .view-lines" (views:id (chat-test:view)))]
         [lines (box in-view)] [column (box (string-append in-view " .chat"))]
         [left (- (rectangle-x column) (rectangle-x lines))] [right (- (right-edge lines) (right-edge column))])
    (check (> left 0))
    (check-compare (lambda (a b) (< (abs (- a b)) 1)) left right)))

(test "a question's title of several lines stands line below line"
  (chat-test/fake-talks:ask! e "d1" "echo ok\nrm -rf /" 'buttons)
  (test-browser:wait-for-applied page)
  (let ([boxes (test-browser:call (lambda () (map element-box (page-query page ".chat-question .chat-header .line"))))])
    (check-equal? 2 (length boxes))
    (check-equal? (rectangle-x (car boxes)) (rectangle-x (cadr boxes)))
    (check (>= (rectangle-y (cadr boxes)) (+ (rectangle-y (car boxes)) (rectangle-height (car boxes)))))))
