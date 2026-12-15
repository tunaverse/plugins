(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (editing) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "lines") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 3000)))))

(layout:switch-to-buffer b)

(define id (number->string (views:id (layout:selected-view))))

(define (settle!)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" id)))

;; A finger lifted leaves the hand on the view until its scroll rests, so
;; the key that comes first brings the rest, in the key's own task.
(define (posted-with-key)
  (settle!)
  (evaluate
    (string-append
      "(async () => { const v = document.getElementById('view-" id "');"
      " v.shadowRoot.getElementById('scroller').dispatchEvent(new Event('touchstart'));"
      " v.shadowRoot.getElementById('scroller').scrollTop = 6000;"
      " await window.__settled(" id ");"
      " const lifted = new Event('touchend'); Object.defineProperty(lifted, 'touches', { value: [] }); v.shadowRoot.getElementById('scroller').dispatchEvent(lifted);"
      " const bodies = []; const plain = window.fetch;"
      " window.fetch = (url, options) => { if (String(url).endsWith('/input')) bodies.push(options.body); return plain(url, options); };"
      " document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'x', code: 'KeyX' }));"
      " window.fetch = plain;"
      " return bodies.map((body) => { const s = JSON.parse(body); const e = s.event ?? s.report;"
      "   return [e.type, s.event ? s.after : e.r, e.rest === true]; }); })()")))

(test "a key that brings a hand's scroll to rest posts the rest and then the key, each in a post of its own, and the key says it came after the rest's report"
  (let ([posts (vector->list (posted-with-key))])
    (check-equal? '(("view" #t) ("key" #f)) (map (lambda (p) (list (vector-ref p 0) (vector-ref p 2))) posts))
    (check-equal? (vector-ref (car posts) 1) (vector-ref (cadr posts) 1)))
  (settle!)
  (let ([at (views:point (layout:selected-view))])
    (check-equal? "x" (buffers:text-between (buffers:document b) (- at 1) at))
    (check (> at 1000))))
