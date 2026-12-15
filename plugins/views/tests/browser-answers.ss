(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (views) (layout) (buffers) (document) (editing)
        (options) (timers) (web-test relay) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700]) web-test/relay:script))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "lines") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 3000)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define id (number->string (views:id v)))

(define (settle!)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" id)))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define answers "hold('\"q\":')")

(define facts "hold('\"type\":\"view\"')")

(define keys "hold('\"type\":\"key\"')")

(define (held) (vector->list (relay "bodies()")))

(define (wait-held n) (test-runner:wait-until (lambda () (= n (length (held)))) held))

;; A key the page takes as a user's, sent without waiting for what Tuna
;; makes of it: test-browser:press! returns only once the key has run,
;; which a key held behind a waiting command has not.
(define (key! key code . held)
  (evaluate
    (format "document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: '~a', code: '~a'~a }))"
      key code (apply string-append (map (lambda (m) (format ", ~aKey: true" m)) held)))))

(define (text) (document:text (buffers:document b)))

;; The positions of CHAR, which no line of the buffer holds until a test
;; types it.
(define (typed char)
  (let ([text (text)])
    (let loop ([i (- (string-length text) 1)] [found '()])
      (cond
        [(< i 0) found]
        [(char=? (string-ref text i) char) (loop (- i 1) (cons (+ i 1) found))]
        [else (loop (- i 1) found)]))))

(define (line-of position) (document:line (buffers:document b) position))

(define (scroll-top) (evaluate (format "document.getElementById('view-~a').scrollTop" id)))

(define (held-shown?) (evaluate "document.querySelector('main#screen').hasAttribute('data-tuna-held')"))

;; The lines the view shows, first and last, read from the page.
(define (lines-in-view)
  (vector->list
    (evaluate
      (format
        (string-append
          "(() => { const v = document.getElementById('view-~a'); const box = v.getBoundingClientRect();"
          " const shown = [...v.querySelectorAll('.line')].filter((l) => { const r = l.getBoundingClientRect();"
          "   return r.bottom > box.top + 1 && r.top < box.bottom - 1; });"
          " const number = (l) => Number(/line (\\d+)/.exec(l.textContent)[1]);"
          " return [number(shown[0]), number(shown[shown.length - 1])]; })()")
        id))))

(define (in-view? position)
  (let ([shown (lines-in-view)] [line (line-of position)])
    (<= (car shown) line (cadr shown))))

(define (start!)
  (relay "hold(null)")
  (test-browser:press! page "M-<")
  (settle!))

(settle!)

(test "M-r whose answer comes late holds the key typed after it, which then runs at the row the page named"
  (start!)
  (relay answers)
  (test-browser:press! page "M-r")
  (wait-held 1)
  (test-browser:press! page "x")
  (check-equal? (list '() #t) (list (typed #\x) (held-shown?)))
  (relay "send(0)")
  (test-runner:wait-until (lambda () (pair? (typed #\x))))
  (settle!)
  (check-equal? (list (- (views:point v) 1)) (typed #\x))
  (check (< 5 (line-of (views:point v)) 40))
  (check-equal? #f (held-shown?)))

(test "C-v whose answer comes late holds the key typed after it, which then runs in the view the step left"
  (start!)
  (relay answers)
  (test-browser:press! page "C-v")
  (wait-held 1)
  (test-browser:press! page "y")
  (let ([top (scroll-top)])
    (check (> top 0))
    (check-equal? (list '() #t) (list (typed #\y) (held-shown?)))
    (relay "send(0)")
    (test-runner:wait-until (lambda () (pair? (typed #\y))))
    (settle!)
    (check-equal? (list (- (views:point v) 1)) (typed #\y))
    (check (in-view? (views:point v)))
    (check-equal? (list top #f) (list (scroll-top) (held-shown?)))))
