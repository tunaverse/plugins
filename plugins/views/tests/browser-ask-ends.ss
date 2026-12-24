#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (editing) (options)
        (views-test settled) (views-test box))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(views-test/box:install! page)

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

(define (drawn-rows)
  (vector->list
    (evaluate
      (string-append
        "(() => { const v = document.getElementById('view-" (id) "');"
        " return Array.from(v.querySelectorAll('[data-tuna-row]')).flatMap((r) => {"
        "   const pieces = r.querySelectorAll('[data-tuna-piece]');"
        "   return pieces.length > 0 ? Array.from(pieces, (p) => p.textContent) : [r.textContent]; }); })()"))))

(define (drawn-text) (apply string-append (drawn-rows)))

(define (prefix? a b) (and (<= (string-length a) (string-length b)) (string=? a (substring b 0 (string-length a)))))

(define one-line
  (let ([p (open-output-string)])
    (let loop ([i 0])
      (when (< i 750000)
        (put-char p (if (= (mod i 7) 6) #\space (integer->char (+ 97 (mod i 26)))))
        (loop (+ i 1))))
    (get-output-string p)))

(define (show-one-line!)
  (let ([b (buffers:make (buffers:free-name "one line") one-line)])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #t))
    (layout:switch-to-buffer b)
    (settle!)
    b))

(test "typing at the start of a wrapped line of 750,000 characters keeps all that was drawn, one character on"
  (show-one-line!)
  (let ([before (drawn-text)])
    (test-browser:type! page "x")
    (settle!)
    (check-equal? #t (prefix? (string-append "x" before) (drawn-text)))))

(test "deleting at the start of a wrapped line of 750,000 characters keeps all that was drawn but the character deleted"
  (show-one-line!)
  (let ([before (drawn-text)])
    (test-browser:press! page "C-d")
    (settle!)
    (check-equal? #t (prefix? (substring before 1 (string-length before)) (drawn-text)))))

(define (scroll-by-hand! to)
  (evaluate
    (string-append
      "(async () => { const v = document.getElementById('view-" (id) "');"
      " const r = v.getBoundingClientRect();"
      " scrollBox(v).dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, composed: true, pointerType: 'mouse', clientX: r.right - 2, clientY: r.top + 5 }));"
      " scrollBox(v).scrollTop = " (number->string to) ";"
      " await window.__settled(" (id) ");"
      " window.dispatchEvent(new PointerEvent('pointerup', { bubbles: true, pointerType: 'mouse' }));"
      " await window.__settled(" (id) "); return true; })()")))

(test "joining the line after the last drawn to the one above keeps the last drawn line's text"
  (let ([b (buffers:make (buffers:free-name "lines") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 3000))))])
    (layout:switch-to-buffer b)
    (settle!)
    (scroll-by-hand! 30000)
    (let* ([rows (drawn-rows)] [last (car (last-pair rows))]
           [n (string->number (substring last 5 (string-length last)))]
           [newline (- (document:line-start (buffers:document b) (+ n 1)) 1)])
      (buffers:replace! b newline (+ newline 1) "")
      (settle!)
      (check-equal? #t (prefix? (apply string-append rows) (drawn-text))))))
