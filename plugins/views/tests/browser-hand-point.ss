(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (editing) (options)
        (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define (id) (number->string (views:id (layout:selected-view))))

(define (settle!)
  (test-browser:wait-for-applied page)
  (evaluate (format "window.__settled(~a)" (id))))

(define one-line
  (let ([p (open-output-string)])
    (let loop ([i 0])
      (when (< i 750000)
        (put-char p (if (= (mod i 7) 6) #\space (integer->char (+ 97 (mod i 26)))))
        (loop (+ i 1))))
    (get-output-string p)))

(define lines (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 3000))))

(define (cursor-in-view?)
  (evaluate
    (string-append
      "(() => { const v = document.getElementById('view-" (id) "'); const c = document.getElementById('view-" (id) "-point');"
      " if (c === null) return false;"
      " const a = v.getBoundingClientRect(); const r = c.getBoundingClientRect();"
      " return r.top >= a.top && r.bottom <= a.bottom; })()")))

(define (wheel-down! px)
  (let* ([selector (format "#view-~a" (id))]
         [box (test-browser:call (lambda () (element-box (car (page-query page selector)))))])
    (do ([k 0 (+ k 1)]) ((= k (quotient px 300)))
      (test-browser:call
        (lambda ()
          (page-wheel! page (make-point (+ (rectangle-x box) 200) (+ (rectangle-y box) 200)) 0 300))))
    (evaluate
      (string-append
        "(async () => { const v = document.getElementById('view-" (id) "');"
        " for (let last = -1; v.shadowRoot.getElementById('scroller').scrollTop !== last;) { last = v.shadowRoot.getElementById('scroller').scrollTop;"
        "   for (let i = 0; i < 5; i++) await new Promise((done) => requestAnimationFrame(done)); }"
        " return true; })()"))
    (settle!)))

(define (typed-after-scrolling text moves-point?)
  (options:set! views:hand-scroll-moves-point moves-point?)
  (let ([b (buffers:make (buffers:free-name "scrolled") text)])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #t))
    (layout:switch-to-buffer b)
    (settle!)
    (let ([v (layout:selected-view)] [from (views:point (layout:selected-view))])
      (wheel-down! 6000)
      (let ([moved (not (= from (views:point v)))] [shown (cursor-in-view?)])
      (test-browser:type! page "x")
      (settle!)
      (let ([at (- (views:point v) 1)])
        (list moved shown (cursor-in-view?)
              (buffers:text-between (buffers:document b) at (+ at 1))))))))


;; The key comes in the task of the thumb's release, before the scroll
;; has ended, so the rest is the key's to bring.
(define (typed-before-rest text moves-point?)
  (options:set! views:hand-scroll-moves-point moves-point?)
  (let ([b (buffers:make (buffers:free-name "scrolled") text)])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #t))
    (layout:switch-to-buffer b)
    (settle!)
    (let ([v (layout:selected-view)] [from (views:point (layout:selected-view))])
      (evaluate
        (string-append
          "(async () => { const v = document.getElementById('view-" (id) "');"
          " const r = v.getBoundingClientRect();"
          " v.shadowRoot.getElementById('scroller').dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, pointerType: 'mouse', clientX: r.right - 2, clientY: r.top + 5 }));"
          " v.shadowRoot.getElementById('scroller').scrollTop = 6000;"
          " await window.__settled(" (id) ");"
          " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
          " document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'x', code: 'KeyX' }));"
          " return true; })()"))
      (settle!)
      (let ([at (let loop ([p from]) (if (equal? "x" (buffers:text-between (buffers:document b) p (+ p 1))) p (loop (+ p 1))))])
        (list (cursor-in-view?) (if (= at from) 'at-the-start 'in-view))))))

(test "in a wrapped line of 750,000 characters, a hand's scroll moves point into view, and what is typed shows there"
  (check-equal? '(#t #t #t "x") (typed-after-scrolling one-line #t)))

(test "in a buffer of lines, a hand's scroll moves point into view, and what is typed shows there"
  (check-equal? '(#t #t #t "x") (typed-after-scrolling lines #t)))

(test "in a wrapped line of 750,000 characters, where a hand's scroll leaves point, typing brings the view to it"
  (check-equal? '(#f #f #t "x") (typed-after-scrolling one-line #f)))

(test "in a buffer of lines, where a hand's scroll leaves point, typing brings the view to it"
  (check-equal? '(#f #f #t "x") (typed-after-scrolling lines #f)))

(test "in a wrapped line of 750,000 characters, a key that brings a hand's scroll to rest types where the rest moved point"
  (check-equal? '(#t in-view) (typed-before-rest one-line #t)))

(test "in a buffer of lines, a key that brings a hand's scroll to rest types where the rest moved point"
  (check-equal? '(#t in-view) (typed-before-rest lines #t)))

(test "in a wrapped line of 750,000 characters, where a hand's scroll leaves point, a key that brings it to rest brings the view to point"
  (check-equal? '(#t at-the-start) (typed-before-rest one-line #f)))

(test "in a buffer of lines, where a hand's scroll leaves point, a key that brings it to rest brings the view to point"
  (check-equal? '(#t at-the-start) (typed-before-rest lines #f)))

