#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (tables) (timers) (json) (layout) (buffers)
        (web-test relay))

(define (home-file path) (string-append (getenv "HOME") "/.config/tuna/" path))

(call-with-output-file (home-file "posts.js")
  (lambda (p)
    (put-string p "import { action } from \"datastar\";\n")
    (put-string p "import { report } from \"tuna\";\n")
    (put-string p "action({\n")
    (put-string p "  name: \"webTestLater\",\n")
    (put-string p "  apply(ctx) {\n")
    (put-string p "    window.__later = () => report({ type: \"told\", connected: ctx.el.isConnected });\n")
    (put-string p "  },\n")
    (put-string p "});\n"))
  'replace)

(tables:set! web:scripts 'posts "posts.js")
(tables:set! web:page-attributes "data-on:web-test-note__window" "@tunaEvent({type: 'note', ...evt.detail})")
(tables:set! web:page-attributes "data-on:web-test-told__window" "@tunaReport({type: 'told', ...evt.detail})")
(tables:set! web:page-attributes "data-signals:web-test-extra" "7")

(define client #f)

(define seen '())

(define (taken!) (let ([l (reverse seen)]) (set! seen '()) l))

(define (keep c item) (when (eq? c client) (set! seen (cons item seen))))

(tables:set! web:input-handlers "note" keep)
(tables:set! web:input-handlers "told" keep)

;; A handler of uploads runs on a server thread.
(define uploads (box '()))

(tables:set! web:upload-handlers "count"
  (lambda (c bytes) (set-box! uploads (cons (list c (bytevector-length bytes)) (unbox uploads)))))

(define b (buffers:make (buffers:free-name "posts") ""))

(layout:switch-to-buffer b)
(test-runner:wait-for-batch)

(define page (test-browser:open (page-options [width 800] [height 500]) web-test/relay:script))

(set! client (test-browser:client page))

(define (evaluate js)
  (let* ([answer (test-browser:call
                   (lambda ()
                     (cdp-call (page-session page) "Runtime.evaluate"
                       (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))]
         [thrown (assoc "exceptionDetails" answer)])
    (when thrown
      (error 'evaluate "the page's script threw" js (cdr thrown)))
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (keys-of alist) (list-sort string<? (map car alist)))

(define (held) (map string->json (vector->list (relay "bodies()"))))

(define (wait-held n) (test-runner:wait-until (lambda () (= n (length (held)))) held))

(define (posts) (evaluate "window.__relay.log.length"))

(define (posts-from from)
  (map string->json (vector->list (evaluate (format "window.__relay.log.slice(~a)" from)))))

(define (item-of body) (or (field body "event") (field body "report")))

(define (posts-of text from)
  (filter (lambda (body) (let ([item (item-of body)]) (and item (equal? text (field item "text"))))) (posts-from from)))

(define (raise! name . details)
  (evaluate
    (string-append
      (apply string-append
        (map (lambda (detail) (format "window.dispatchEvent(new CustomEvent('~a', {detail: ~a})); " name detail)) details))
      "true")))

(define shown-screen "Number(document.querySelector('main#screen').dataset.count)")

(define (screen!)
  (buffers:insert! b 1 "x")
  (test-browser:wait-for-applied page))

(define (without-number item) (remp (lambda (pair) (member (car pair) '("n" "r"))) item))

(define page-id (evaluate "JSON.parse(document.body.getAttribute('data-signals')).client"))

;; A wait that could run out is made with the clock free: while the
;; clock is held no wait of the test's ends by time. A raise leaves the
;; clock free too, for the tests after it.
(define (with-clock-held thunk)
  (timers:hold-clock!)
  (guard (e [#t (timers:release-clock!) (raise e)])
    (thunk))
  (timers:release-clock!))

;; The clock is held while the second input has arrived and the first
;; has not, or Tuna's wait for the first could run out before it comes.
(test "two equal inputs raised in one turn of the page go in two posts, each with a number of its own, and run in the order made though the second arrives first"
  (relay "hold('\"text\":\"twin\"')")
  (raise! "web-test-note" "{text: 'twin'}" "{text: 'twin'}")
  (wait-held 2)
  (let* ([bodies (held)] [numbers (map (lambda (body) (field (field body "event") "n")) bodies)])
    (check-equal? (list (car numbers) (+ (car numbers) 1)) numbers)
    (check-equal? '((("type" . "note") ("text" . "twin")) (("type" . "note") ("text" . "twin")))
                  (map (lambda (body) (without-number (field body "event"))) bodies))
    (with-clock-held
      (lambda ()
        (relay "send(1)")
        (test-runner:wait-for-batch)
        (check-equal? '() (taken!))
        (relay "send(0)")))
    (test-runner:wait-until (lambda () (= 2 (length seen))) (lambda () seen))
    (check-equal? numbers (map (lambda (item) (field item "n")) (taken!))))
  (relay "hold(null)"))

(test "the body of a post has the keys of its kind and no other, whatever signals the page holds, and names its page"
  (check-equal? 7 (evaluate "Number(document.body.getAttribute('data-signals:web-test-extra'))"))
  (let ([from (posts)])
    (raise! "web-test-note" "{text: 'keys'}")
    (raise! "web-test-told" "{text: 'keys'}")
    (test-runner:wait-until (lambda () (= 2 (length seen))))
    (taken!)
    (screen!)
    (let ([bodies (posts-from from)])
      (check-equal? '(("after" "applied" "client" "event") ("after" "applied" "client" "report"))
                    (map keys-of (posts-of "keys" from)))
      (check (member '("applied" "client") (map keys-of bodies)))
      (check (for-all (lambda (body) (member (keys-of body) '(("after" "applied" "client" "event")
                                                              ("after" "applied" "client" "report")
                                                              ("applied" "client"))))
                      bodies))
      (check (for-all (lambda (body) (equal? page-id (field body "client"))) bodies)))))

(test "a field given as null reaches its handler as null, in an item and in an object within it, and a field left out does not arrive"
  (raise! "web-test-note" "{extra: null}" "{inner: {deep: null, gone: undefined}}" "{extra: undefined}")
  (test-runner:wait-until (lambda () (= 3 (length seen))))
  (check-equal? '((("type" . "note") ("extra" . null))
                  (("type" . "note") ("inner" . (("deep" . null))))
                  (("type" . "note")))
                (map without-number (taken!))))

;; The number of the screen the page shows, read in the turn that raises
;; the note, so no screen is applied between the two.
(define (raise-at-screen! text)
  (evaluate
    (format "(() => { const n = ~a; window.dispatchEvent(new CustomEvent('web-test-note', {detail: {text: '~a'}})); return n; })()"
      shown-screen text)))

(test "a post names the last screen its page had applied when its item was raised"
  (screen!)
  (let ([from (posts)] [held-at (evaluate (string-append "(window.__relay.holdStream(), " shown-screen ")"))])
    (buffers:insert! b 1 "x")
    (test-runner:wait-until (lambda () (> (evaluate "window.__relay.chunks.length") 0)))
    (let ([behind (raise-at-screen! "behind")])
      (relay "sendStream()")
      (test-browser:wait-for-applied page)
      (let ([level (raise-at-screen! "level")])
        (test-runner:wait-until (lambda () (= 2 (length seen))))
        (taken!)
        (check-equal? held-at behind)
        (check (> level behind))
        (check-equal? (list (list behind) (list level))
                      (list (map (lambda (body) (field body "applied")) (posts-of "behind" from))
                            (map (lambda (body) (field body "applied")) (posts-of "level" from))))))))

(test "a report made once its action's element has left the page is posted"
  (web:call-page! client "webTestLater" #f)
  (screen!)
  (test-runner:wait-until (lambda () (evaluate "typeof window.__later === 'function'")))
  (test-runner:wait-until
    (lambda ()
      (screen!)
      (evaluate "document.querySelector('[id^=\"tuna-call-\"]') === null")))
  (evaluate "window.__later(), true")
  (test-runner:wait-until (lambda () (= 1 (length seen))))
  (check-equal? '((("type" . "told") ("connected" . #f))) (map without-number (taken!))))

(test "an upload carries its page's identity: its handler gets the page's client and the bytes"
  (check-equal? 204 (evaluate "import('tuna').then((tuna) => tuna.upload('count', new Uint8Array([1, 2, 3]))).then((answer) => answer.status)"))
  (check-equal? (list (list client 3)) (unbox uploads)))

;; A request that will be sent again says so as it fails, and one that
;; will not ends then. Other requests of the page may end meanwhile, so
;; what is told is whether either stage came after the drop.
(evaluate "window.__stages = []; document.addEventListener('datastar-fetch', (e) => window.__stages.push(e.detail.type)); true")

(define (stages) (vector->list (evaluate "window.__stages")))

(define (drop-held!)
  (evaluate "window.__stages.length = 0; true")
  (relay "drop(0)")
  (test-runner:wait-until (lambda () (or (member "finished" (stages)) (member "retrying" (stages)))) stages)
  (let ([stages (stages)])
    (list (if (member "finished" stages) 'ended 'open) (if (member "retrying" stages) 'sent-again 'sent-once))))

(test "the post that says a screen is applied goes once: when it fails it is not sent again"
  (test-browser:wait-for-applied page)
  (relay "hold('^(?!.*\"(event|report)\")')")
  (let ([from (posts)])
    (buffers:insert! b 1 "x")
    (wait-held 1)
    (let ([applied (field (car (held)) "applied")])
      (check-equal? '(ended sent-once) (drop-held!))
      (check-equal? 1 (length (filter (lambda (body) (and (not (item-of body)) (eqv? applied (field body "applied"))))
                                      (posts-from from))))))
  (relay "hold(null)")
  (screen!))

;; The lost input leaves its number missing, so no test after this one
;; raises an input for Tuna to run.
(test "a post that fails is not sent again: its request ends at once, and the page made it once"
  (let ([from (posts)])
    (relay "hold('\"text\":\"lost\"')")
    (raise! "web-test-note" "{text: 'lost'}")
    (wait-held 1)
    (check-equal? '(ended sent-once) (drop-held!))
    (check-equal? 1 (length (posts-of "lost" from)))
    (relay "hold(null)")))

(test "an item raised while nothing on the page posts items throws where it was raised, and nothing is posted"
  (let ([from (posts)])
    (check-equal? "no element posts the page's items"
      (evaluate
        (string-append
          "(async () => {"
          " document.body.removeAttribute('data-on:tuna-post__prevent');"
          " await new Promise((resolve) => setTimeout(resolve));"
          " const { event } = await import('tuna');"
          " try { event({ type: 'note', text: 'unheard' }); return 'posted'; } catch (error) { return error.message; } })()")))
    (check-equal? '() (posts-of "unheard" from))))
