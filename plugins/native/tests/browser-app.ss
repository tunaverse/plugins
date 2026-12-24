#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (web) (hooks) (native))

(define app
  "window.tunaApp = Object.assign(new EventTarget(), {
     heard: [],
     postMessage(text) {
       this.heard.push(JSON.parse(text));
       if (JSON.parse(text).type === 'hello') this.say({ type: 'app', system: 'linux', abilities: ['open-url'], buttons: null });
     },
     say(message) { this.dispatchEvent(new MessageEvent('message', { data: JSON.stringify(message) })); },
   });")

(define page (test-browser:open (page-options) app))

(define client (test-browser:client page))

(define (evaluate expression)
  (define (field alist name) (cdr (assoc name alist)))
  (field (field (test-browser:call
                  (lambda () (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" expression) (cons "returnByValue" #t)))))
                "result")
         "value"))

(define (heard) (evaluate "JSON.stringify(window.tunaApp.heard)"))

(define hello "{\"type\":\"hello\"}")

(test "the page says hello to its app once as it loads, and Tuna learns the answer and what the app says later"
  (test-runner:wait-until (lambda () (eq? 'linux (native:system client))))
  (check-equal? (string-append "[" hello "]") (heard))
  (evaluate "window.tunaApp.say({ type: 'app', system: 'linux', abilities: [], buttons: { left: 0, right: 138, height: 33 } }), 0")
  (test-runner:wait-until (lambda () (native:buttons client)))
  (check-equal? 138 (native:buttons-right (native:buttons client))))

(test "what Tuna tells the app reaches it"
  (evaluate "window.tunaApp.say({ type: 'app', system: 'linux', abilities: ['open-url'], buttons: null }), 0")
  (test-runner:wait-until (lambda () (native:can? client (native:ability open-url))))
  (native:tell! client (native:ability open-url) '(("url" . "https://tuna.example/a?b=\"c\"")))
  (test-browser:wait-for-applied page)
  (check-equal? (string-append "[" hello ",{\"type\":\"open-url\",\"url\":\"https://tuna.example/a?b=\\\"c\\\"\"}]") (heard)))

(test "a page that loads again is a new client that starts with nothing known and says hello again"
  (let* ([added #f] [known-at-first 'unasked]
         [note (lambda (c) (set! known-at-first (native:system c)) (set! added c))])
    (hooks:add! web:client-added note)
    (evaluate "location.reload(), 0")
    (test-runner:wait-until (lambda () (and added (eq? 'linux (native:system added)))))
    (hooks:remove! web:client-added note)
    (check-equal? #f known-at-first)
    (check (not (eq? client added)))
    (check-equal? (string-append "[" hello "]") (heard))))
