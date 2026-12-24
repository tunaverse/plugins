#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options) (views-test settled) (views-test box))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(views-test/box:install! page)

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "awaitPromise" #t) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(evaluate views-test/settled:install-js)

(define words '#("alpha" "beta" "gamma" "delta" "epsilon" "zeta"))

;; One line of 750,000 characters, words of several lengths, so the line
;; wraps at other places than its pieces' edges.
(define one-line
  (let ([p (open-output-string)])
    (let loop ([i 0] [n 0])
      (when (< n 750000)
        (let ([w (vector-ref words (mod (* i 7919) 6))])
          (put-string p w)
          (put-char p #\space)
          (loop (+ i 1) (+ n (string-length w) 1)))))
    (substring (get-output-string p) 0 750000)))

(define (selector) (format "#view-~a" (views:id (layout:selected-view))))

(define (id) (number->string (views:id (layout:selected-view))))

;; A hand takes the view to the middle and rests there; the piece the
;; test watches is the first whose top lies a third of the way down.
(define (scroll-to-middle!)
  (evaluate
    (string-append
      "(async () => { const v = document.querySelector('" (selector) "');"
      " const r = v.getBoundingClientRect();"
      " scrollBox(v).dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, composed: true, pointerType: 'mouse', clientX: r.right - 2, clientY: r.top + 5 }));"
      " scrollBox(v).scrollTop = Math.round((scrollBox(v).scrollHeight - scrollBox(v).clientHeight) / 2);"
      " await window.__settled(" (id) ");"
      " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
      " await window.__settled(" (id) "); return true; })()")))

(define (watched)
  (evaluate
    (string-append
      "(() => { const v = document.querySelector('" (selector) "'); const top = v.getBoundingClientRect().top;"
      " const p = Array.from(v.querySelectorAll('[data-tuna-piece]')).find((e) => e.getClientRects()[0].top - top > scrollBox(v).clientHeight / 3);"
      " return [Number(p.dataset.tunaPiece), Number(p.dataset.tunaPiece) * 512 + 5]; })()")))

(define (piece-top piece)
  (evaluate
    (string-append
      "(() => { const v = document.querySelector('" (selector) "');"
      " const p = v.querySelector('[data-tuna-piece=\"" (number->string piece) "\"]');"
      " return p ? p.getClientRects()[0].top - v.getBoundingClientRect().top : null; })()")))

;; Where lines do not wrap the line is one row and its pieces lie across:
;; the cursor's piece is watched across, with the cursor well inside the
;; view so that keeping it in view moves nothing.
(define (cursor-piece-left)
  (evaluate
    (string-append
      "(() => { const v = document.querySelector('" (selector) "');"
      " const c = caretOf(v).getBoundingClientRect(); const x = c.left + 1; const y = (c.top + c.bottom) / 2;"
      " const p = Array.from(v.querySelectorAll('[data-tuna-piece]'))"
      ".find((e) => Array.from(e.getClientRects()).some((r) => r.left <= x && x <= r.right && r.top <= y && y <= r.bottom));"
      " return p.getBoundingClientRect().left - v.getBoundingClientRect().left; })()")))

(define (typed-twenty-across!)
  (let* ([b (buffers:make (buffers:free-name "one line") one-line)] [v #f] [at 375000])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (layout:switch-to-buffer b)
    (set! v (layout:selected-view))
    (test-browser:wait-for-applied page)
    (views:set-point! v (+ at 60))
    (test-browser:wait-for-applied page)
    (evaluate (format "window.__settled(~a)" (id)))
    (views:set-point! v at)
    (test-browser:wait-for-applied page)
    (evaluate (format "window.__settled(~a)" (id)))
    (let ([before (cursor-piece-left)])
      (let loop ([k 0] [worst 0])
        (if (= k 20)
            (< worst 1)
            (begin
              (buffers:insert! b (+ at k) "z")
              (test-browser:wait-for-applied page)
              (evaluate (format "window.__settled(~a)" (id)))
              (loop (+ k 1) (max worst (abs (- (cursor-piece-left) before))))))))))

(define (typed-twenty! wrap?)
  (let ([b (buffers:make (buffers:free-name "one line") one-line)])
    (buffers:with-buffer b (options:set-local! views:wrap-lines wrap?))
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)
    (evaluate (format "window.__settled(~a)" (id)))
    (scroll-to-middle!)
    (let* ([w (watched)] [piece (vector-ref w 0)] [at (+ 1 (vector-ref w 1))] [before (piece-top piece)])
      (views:set-point! (layout:selected-view) at)
      (test-browser:wait-for-applied page)
      (let loop ([k 0] [worst 0])
        (if (= k 20)
            (list (if wrap? 'wrapped 'across) (< worst 1))
            (begin
              (buffers:insert! b (+ at k) "z")
              (test-browser:wait-for-applied page)
              (evaluate (format "window.__settled(~a)" (id)))
              (let ([now (if wrap? (piece-top piece) before)])
                (loop (+ k 1) (max worst (abs (- now before)))))))))))

(test "typing twenty characters in the middle of a view of one line of 750,000 characters moves the piece typed into under a pixel, where it wraps"
  (check-equal? '(wrapped #t) (typed-twenty! #t)))

(test "typing twenty characters in the middle of a view of one line of 750,000 characters moves the piece typed into under a pixel, where it does not wrap"
  (check-equal? #t (typed-twenty-across!)))
