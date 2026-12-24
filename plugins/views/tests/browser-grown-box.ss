#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (editing) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define b (buffers:make (buffers:free-name "lines") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 300)))))

(layout:switch-to-buffer b)

(define id (number->string (views:id (layout:selected-view))))

(evaluate views-test/settled:install-js)

(define (settle!)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" id)))

;; The browser clamps the offset of a view at its end when the view's
;; box grows, and a press elsewhere brings rest to a view a hand holds.
(define (rests-after-growing px)
  (evaluate
    (string-append
      "(async () => { const v = document.getElementById('view-" id "');"
      " const frames = async (n) => { for (let i = 0; i < n; i++) await new Promise((done) => requestAnimationFrame(done)); };"
      " let rests = 0; const plain = window.fetch;"
      " window.fetch = (url, options) => {"
      "   try { const event = JSON.parse(options?.body ?? 'null')?.report; if (event?.type === 'view' && event.rest) rests++; } catch (e) {}"
      "   return plain(url, options); };"
      " v.style.setProperty('max-block-size', (v.offsetHeight - " (number->string px) ") + 'px');"
      " await frames(3); await window.__settled(" id ");"
      " v.style.removeProperty('max-block-size');"
      " await frames(3); await window.__settled(" id ");"
      " document.body.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, pointerType: 'mouse' }));"
      " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
      " await frames(3); await window.__settled(" id ");"
      " window.fetch = plain; return rests; })()")))

(test "a view at its end whose box shrinks and grows back with no input tells no rest"
  (settle!)
  (test-browser:press! page "M->")
  (settle!)
  (check-equal? 0 (rests-after-growing 100)))
