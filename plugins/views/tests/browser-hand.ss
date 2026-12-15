(import (tuna) (test) (test-browser) (cdp) (cdp page) (haml) (views) (layout) (buffers) (document) (views-test md) (views-test settled))

;; Blocks whose heights differ a hundredfold, as a chat's or a mixed
;; buffer's do, so every estimate of what is not drawn is off.
(define (draw-card node view)
  (haml (:div ([style (format "block-size: ~apx; border: 1px solid" (document:node-attribute node 'height 40))])
          (views:draw-children view node))))

(buffers:define-kind card (draw draw-card))

(define (mixed-datums)
  (let loop ([i 0] [acc '()])
    (if (= i 300)
        (reverse acc)
        (loop (+ i 1)
              (cons* (card `((height . ,(+ 20 (* 37 (mod (* i 7919) 61))))) (format "Card ~a\n" i))
                     (apply string-append (map (lambda (k) (format "Line ~a of part ~a\n" k i)) (iota (+ 1 (mod i 13)))))
                     acc)))))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define b (buffers:make (buffers:free-name "mixed heights") (document:from-datum (apply views-test/md:doc (quote ()) (mixed-datums)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(test-browser:wait-for-applied page)

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define view-selector (format "#view-~a" (views:id v)))

(evaluate views-test/settled:install-js)

(define watch-js
  (string-append
    "window.__geometry = (selector) => { const v = document.querySelector(selector);"
    " const read = () => [v.shadowRoot.getElementById('scroller').scrollHeight, v.shadowRoot.getElementById('scroller').scrollWidth, v.shadowRoot.getElementById('scroller').clientHeight, v.shadowRoot.getElementById('scroller').clientWidth].join(' ');"
    " let first = null; const changed = []; let on = true;"
    " const begin = () => { if (first === null) first = read(); };"
    " const look = () => { if (first === null) return; const now = read(); if (now !== first) changed.push(now); };"
    " const frame = () => { if (!on) return; look(); requestAnimationFrame(frame); };"
    " document.addEventListener('pointerdown', begin, true);"
    " document.addEventListener('datastar-fetch', look);"
    " requestAnimationFrame(frame);"
    " return { stop: () => { on = false; document.removeEventListener('datastar-fetch', look);"
    "   document.removeEventListener('pointerdown', begin, true);"
    "   look(); return [first !== null, changed]; } }; };"))

(test "under a thumb drag the view's scroll height, scroll width and client size never change from the press to the release"
  (evaluate watch-js)
  (check-equal? '#(#t #())
    (evaluate
      (string-append
        "(async () => { const v = document.querySelector('" view-selector "');"
        " const r = v.getBoundingClientRect(); const w = window.__geometry('" view-selector "');"
        " v.shadowRoot.getElementById('scroller').dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, composed: true, pointerType: 'mouse', clientX: r.right - 2, clientY: r.top + 5 }));"
        " const range = v.shadowRoot.getElementById('scroller').scrollHeight - v.shadowRoot.getElementById('scroller').clientHeight;"
        " for (const share of [0.1, 0.3, 0.5, 0.72, 0.9, 0.4]) {"
        "   for (let i = 0; i < 4; i++) { v.shadowRoot.getElementById('scroller').scrollTop = Math.round(range * share) + i * 40;"
        "     await window.__settled(" (number->string (views:id v)) "); } }"
        " const changed = w.stop();"
        " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
        " return changed; })()"))))
