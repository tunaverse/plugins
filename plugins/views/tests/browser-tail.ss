#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options)
        (views-test settled) (views-test box))

(define page (test-browser:open (page-options [width 1000] [height 600] [color-scheme (color-scheme light)])))

(views-test/box:install! page)

(define b (buffers:make (buffers:free-name "output") (apply string-append (map (lambda (i) (format "output ~a\n" i)) (iota 200)))))

(buffers:with-buffer b (options:set-local! views:tail #t))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(test-browser:wait-for-applied page)

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define (settled!) (evaluate (format "window.__settled(~a)" (views:id v))))

(define (view-js expression)
  (evaluate (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id v) expression)))

(define (at-end?) (view-js "scrollBox(view).scrollTop >= scrollBox(view).scrollHeight - scrollBox(view).clientHeight - 1"))

;; The line at the top edge and how far its top lies above the edge.
(define (top-line)
  (view-js (string-append
             "(() => { const top = view.getBoundingClientRect().top;"
             " const line = [...view.querySelectorAll('.line')].find((l) => l.getBoundingClientRect().bottom > top);"
             " return [line.dataset.line, top - line.getBoundingClientRect().top]; })()")))

(define (wheel! dy)
  (let ([box (test-browser:call (lambda () (element-box (car (page-query page (format "#view-~a" (views:id v)))))))])
    (test-browser:call
      (lambda () (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 100)) 0 dy)))
    (settled!)))

(define written 200)

;; Output comes a line at a time, each drawn before the next.
(define (write-lines! n)
  (for-each
    (lambda (i)
      (buffers:insert! b (- (document:length (buffers:document b)) 1) (format "output ~a\n" written))
      (set! written (+ written 1))
      (test-browser:wait-for-applied page)
      (settled!))
    (iota n)))

(test "a page a hand leaves at the end of a view that tails is kept at the end as output streams in"
  (wheel! 100000)
  (test-runner:wait-until at-end?)
  (write-lines! 10)
  (check (at-end?))
  (check-equal? (format "output ~a" (- written 1))
                (view-js "[...view.querySelectorAll('.line')].at(-2).textContent")))

(test "a hand that scrolls away from the end leaves the view where it put it while output streams in"
  (wheel! -300)
  (check (not (at-end?)))
  (let ([before (top-line)])
    (write-lines! 10)
    (let ([after (top-line)])
      (check-equal? (vector-ref before 0) (vector-ref after 0))
      (check (< (abs (- (vector-ref before 1) (vector-ref after 1))) 1)))))

(test "back at the end, the view follows the output again"
  (wheel! 100000)
  (test-runner:wait-until at-end?)
  (write-lines! 10)
  (check (at-end?)))

(test "a page step leaves the end, and output leaves the view where the step put it"
  (test-browser:press! page "M-v")
  (settled!)
  (check (not (at-end?)))
  (let ([before (top-line)])
    (write-lines! 3)
    (check-equal? (vector-ref before 0) (vector-ref (top-line) 0))))

(test "steps back to the end follow the output again, and so does a view a step finds at its end"
  (do ([k 0 (+ k 1)]) ((or (at-end?) (= k 5)))
    (test-browser:press! page "C-v")
    (settled!))
  (write-lines! 3)
  (check (at-end?))
  (check-equal? '("end of buffer")
    (map condition-message (test-runner:reports-during (lambda () (test-browser:press! page "C-v")) 1)))
  (settled!)
  (write-lines! 3)
  (check (at-end?)))
