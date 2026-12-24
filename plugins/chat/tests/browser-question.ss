#!tuna
(import (tuna) (test) (test-user) (test-browser) (cdp) (cdp page) (design-tokens) (buffers) (layout) (views) (chat) (chat conversation) (chat-test fake-talks) (chat-test fake-agents)
        (chat-test) (views-test settled))

(define page (test-browser:open (page-options [width 900] [height 500] [color-scheme (color-scheme light)])))

(views-test/settled:evaluate page views-test/settled:install-js)

(define e (chat-test/fake-talks:start 'echo (getenv "HOME")))

(define elsewhere (buffers:make "elsewhere" "text\n"))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (box selector) (test-browser:call (lambda () (element-box (car (query selector))))))

(define (bottom r) (+ (rectangle-y r) (rectangle-height r)))

(for-each (lambda (i) (chat-test/fake-talks:reply! e (format "Reply ~a.\n\nIts second paragraph.\n" i))) (iota 40))

(define (question! id lines)
  (chat-test/fake-talks:ask! e id
    (apply string-append (map (lambda (i) (format "Line ~a of the plan\n" i)) (iota lines))) 'buttons)
  (chat/conversation:show! e)
  (views:set-point! (chat-test:view) 1)
  (test-browser:wait-for-applied page)
  (layout:switch-to-buffer elsewhere)
  (test-browser:wait-for-applied page)
  (test-user:press! "C-x a")
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (chat-test:view)))
  (values (box (format "[data-view=\"~a\"]" (views:id (chat-test:view)))) (box ".chat-question")))

(test "going to a question brings all of it into view with its answers, or when the window is lower than it, its start and as much as fits"
  (let-values ([(view question) (question! "short" 8)])
    (check (<= (- (rectangle-y view) 1) (rectangle-y question)))
    (check (<= (bottom question) (+ (bottom view) 1))))
  (test-user:press! "C-c C-k")
  (let-values ([(view question) (question! "long" 60)])
    (check (< (abs (- (rectangle-y question) (rectangle-y view))) 24))
    (check (> (bottom question) (bottom view)))))

(test "a preview of a chat that no view has shown shows its end, with what it asks"
  (let ([t (chat-test/fake-talks:start 'echo (getenv "HOME"))] [view (chat-test:view)])
    (for-each (lambda (i) (chat-test/fake-talks:reply! t (format "Reply ~a.\n\nIts second paragraph.\n" i))) (iota 40))
    (chat-test/fake-talks:ask! t "q" "Drop it?" 'buttons)
    (test-user:settle)
    (views:preview-buffer! view (chat/conversation:buffer t))
    (test-browser:wait-for-applied page)
    (views-test/settled:settle! page (views:id view))
    (let ([window (box (format "[data-view=\"~a\"]" (views:id view)))] [question (box ".chat-question")])
      (check (<= (rectangle-y window) (rectangle-y question)))
      (check (<= (bottom question) (+ (bottom window) 1))))
    (views:end-preview! view)))
