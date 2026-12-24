#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (haml) (tables) (layout) (buffers))

(define (home-file path) (string-append (getenv "HOME") "/.config/tuna/" path))

(call-with-output-file (home-file "calls.js")
  (lambda (p)
    (put-string p "import { action } from \"datastar\";\n")
    (put-string p "import { event } from \"tuna\";\n")
    (put-string p "import \"media\";\n")
    (put-string p "let runs = 0;\n")
    (put-string p "action({\n")
    (put-string p "  name: \"webTestRun\",\n")
    (put-string p "  apply(ctx, value) {\n")
    (put-string p "    runs += 1;\n")
    (put-string p "    return event({ type: \"run\", value, runs });\n")
    (put-string p "  },\n")
    (put-string p "});\n"))
  'replace)

(tables:set! web:scripts 'calls "calls.js")

(define (draw-media node view)
  (haml (:tuna-media ([id "web-test-media"] ["query" "(prefers-color-scheme: dark)"]
                      [data-on:tuna-media "@tunaEvent({type: 'media', matches: evt.detail.matches})"]))))

(buffers:define-kind media (content atom) (draw draw-media))

(define b (buffers:make (buffers:free-name "calls") ""))

(buffers:insert! b 1 (media '()))

(layout:switch-to-buffer b)

(define (field alist name) (cdr (assoc name alist)))

(define seen '())

(define (taken!) (let ([l (reverse seen)]) (set! seen '()) l))

(tables:set! web:input-handlers "media" (lambda (c item) (set! seen (cons (field item "matches") seen))))

(tables:set! web:input-handlers "run" (lambda (c item) (set! seen (cons (list (field item "value") (field item "runs")) seen))))

(define page (test-browser:open (page-options [width 800] [height 500] [color-scheme (color-scheme light)])))

(define client (test-browser:client page))

(define (cdp method . parameters)
  (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(define (evaluate expression)
  (field (field (cdp "Runtime.evaluate" (cons "expression" expression) (cons "returnByValue" #t)) "result") "value"))

(define (scheme! dark?)
  (cdp "Emulation.setEmulatedMedia"
       (cons "features" (vector (list (cons "name" "prefers-color-scheme") (cons "value" (if dark? "dark" "light")))))))

(define (screens! n)
  (do ([i 0 (fx+ i 1)]) ((fx= i n))
    (buffers:insert! b 2 "x")
    (test-browser:wait-for-applied page)))

(define (calls-on-page) (evaluate "document.querySelectorAll('[id^=\"tuna-call-\"]').length"))

(test "tuna-media tells whether its query matches when it starts and each time the answer changes"
  (test-runner:wait-until (lambda () (equal? '(#f) seen)))
  (taken!)
  (scheme! #t)
  (test-runner:wait-until (lambda () (equal? '(#t) seen)))
  (scheme! #f)
  (test-runner:wait-until (lambda () (equal? '(#t #f) (reverse seen))))
  (taken!))

(test "a call runs its action once with its value, whatever screens come after it, and once the page says it ran, no screen draws it"
  (let ([value "</div><b class=\"x\">'&amp;'</b>"])
    (web:call-page! client "webTestRun" value)
    (screens! 3)
    (test-runner:wait-until (lambda () (pair? seen)))
    (screens! 3)
    (check-equal? (list (list value 1)) (taken!))
    (check-equal? 0 (calls-on-page))))

(test "calls made together run in the order made, each once"
  (web:call-page! client "webTestRun" "one")
  (web:call-page! client "webTestRun" "two")
  (screens! 2)
  (test-runner:wait-until (lambda () (= 2 (length seen))))
  (screens! 2)
  (check-equal? '(("one" 2) ("two" 3)) (taken!))
  (check-equal? 0 (calls-on-page)))
