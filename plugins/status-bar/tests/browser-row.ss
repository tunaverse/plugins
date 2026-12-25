#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (design-tokens) (layout) (layout-split) (status-line) (minibuffer)
        (editing) (tables) (keys) (commands) (ui) (ask) (echo-area) (status-bar) (views-test settled))

(define wide (test-browser:open (page-options [width 1280] [height 800])))

(define narrow (test-browser:open (page-options [width 390] [height 800])))

(define (boxes page selector)
  (test-browser:wait-for-applied page)
  (test-browser:call
    (lambda ()
      (map (lambda (e) (let ([r (element-box e)]) (map round (list (rectangle-x r) (rectangle-y r) (rectangle-width r) (rectangle-height r)))))
           (page-query page selector)))))

(define (box page selector) (car (boxes page selector)))

(define (top b) (cadr b))
(define (width b) (caddr b))
(define (height b) (cadddr b))
(define (bottom b) (+ (cadr b) (cadddr b)))

(define (divider-at? page x y)
  (test-browser:wait-for-applied page)
  (views-test/settled:evaluate page (format "document.elementFromPoint(~a, ~a).matches('.split-divider')" x y)))

(define clicked 0)

(commands:define-command (note-click) "Counts a click." (set! clicked (+ clicked 1)))

(tables:define-table clicks "Clicks on a test segment.")

(keys:bind! clicks "<mouse-1>" note-click)

(ui:define-segment one (show (lambda (client) "a segment of some length")))
(ui:define-segment two (show (lambda (client) "another segment as long")) (keymap clicks))

(define long-message (apply string-append (map (lambda (i) (format "word~a " i)) (iota 60))))

(test "the bar's first pixels are its own, not those of the divider above it"
  (check-equal? #f (divider-at? wide 640 (top (box wide ".status-bar")))))

(test "the bar is 28 pixels high across the bottom of the page, and as high with a message of one line"
  (check-equal? '(0 772 1280 28) (box wide ".status-bar"))
  (echo-area:message! "Hello")
  (check-equal? '(0 772 1280 28) (box wide ".status-bar"))
  (check-equal? "13px" (test-browser:call (lambda () (element-style (car (page-query wide ".echo-area-message")) "font-size")))))

(commands:define-command (ask-line) "Asks for a line." (ask:line "Line: "))

(keys:bind! keys:global "C-c l" ask-line)

(define (middle b) (+ (cadr b) (/ (cadddr b) 2)))

;; The strip runs from the lowest island to the page's foot.
(define (strip page)
  (let ([islands (map bottom (append (boxes page ".split.frame > .split-child > .layout-region:not(.locked)") (boxes page ".minibuffer-prompt")))])
    (let ([from (apply max islands)]) (list 0 from 0 (- 800 from)))))

(define (centred? page row)
  (<= (abs (- (middle (strip page)) (middle row))) 1))

(define (check-centred)
  (for-each
    (lambda (page)
      (echo-area:message! "Hello")
      (check (centred? page (box page ".echo-area-message .line")))
      (check-equal? 28 (let ([s (strip page)]) (round (height s)))))
    (list wide narrow)))

(test "a message is in the middle of the strip under the lowest island, with no prompt and under one"
  (check-centred)
  (test-browser:press! wide "C-c l")
  (test-runner:wait-until (lambda () (pair? (boxes wide ".minibuffer-prompt"))))
  (check-centred)
  (test-browser:press! wide "C-g"))

(tables:set! status-bar:segments one (status-bar:right 10))
(tables:set! status-bar:segments two (status-bar:right 20))

(test "a message that fits beside the segments leaves the bar one row, the echo area taking what they leave"
  (echo-area:message! "Hello")
  (let ([echo (box wide ".echo-area")] [segments (box wide ".status-bar-segments")])
    (check-equal? 28 (height (box wide ".status-bar")))
    (check (= 1280 (+ (width echo) (width segments))))))

(test "numbers run from left to right on the right side"
  (check (apply < (map (lambda (text) (car (box wide (format "[data-segment$=\"~a\"]" text)))) '(one two)))))

(test "a click on a segment runs its keymap's command"
  (test-browser:click! wide (test-browser:call (lambda () (car (page-query wide "button.status-bar-segment")))))
  (check-equal? 1 clicked))

(define (check-one-row message)
  (echo-area:message! "~a" message)
  (for-each
    (lambda (page)
      (let ([bar (box page ".status-bar")])
        (check-equal? '(772 28) (list (top bar) (height bar)))
        (check-equal? 28 (height (box page ".echo-area")))
        (check-equal? 772 (top (box page "[data-segment$=\"two\"]")))))
    (list wide narrow)))

(test "a message too long for the row is cut with an ellipsis, and the segments stay beside it"
  (check-one-row long-message)
  (for-each
    (lambda (page)
      (check-equal? "ellipsis"
        (views-test/settled:evaluate page
          "(() => { const line = document.querySelector('.echo-area-message .line'); return line.scrollWidth > line.clientWidth && line.getBoundingClientRect().right <= document.querySelector('.echo-area').getBoundingClientRect().right ? getComputedStyle(line).textOverflow : 'whole' })()")))
    (list wide narrow)))

(test "a message of several lines shows its first, marked as cut"
  (check-one-row "one\ntwo\nthree")
  (check-equal? "one \" …\""
    (views-test/settled:evaluate wide
      "(() => { const line = document.querySelector('.echo-area-message .line'); return line.textContent.trim() + ' ' + getComputedStyle(line, '::after').content })()")))

(test "on a narrow page the echo area keeps half the row, and the segment nearest the middle is the one not seen"
  (echo-area:message! "Hello")
  (let ([bar (box narrow ".status-bar")])
    (check-equal? 28 (height bar))
    (check (>= (width (box narrow ".echo-area")) 195))
    (check (<= (bottom (box narrow "[data-segment$=\"two\"]")) (bottom bar)))
    (check (>= (top (box narrow "[data-segment$=\"one\"]")) (bottom bar)))))

(test "a prompt opens above the bar, which stays, over the page's width"
  (test-browser:press! wide "C-c l")
  (test-runner:wait-until (lambda () (pair? (boxes wide ".minibuffer-prompt"))))
  (echo-area:message! "Meanwhile")
  (let ([prompt (box wide ".minibuffer-prompt")] [bar (box wide ".status-bar")])
    (check-equal? 28 (height bar))
    (check (<= (bottom prompt) (top bar)))
    (check (> (width prompt) 1260)))
  (check-equal? '("Meanwhile") (test-browser:call (lambda () (map element-text (page-query wide ".echo-area-message")))))
  (test-browser:press! wide "C-g"))
