#!tuna
(plugin (views-test box))
(import (tuna) (test-browser) (cdp) (cdp page))

;; A view's scrolling box is in the shadow root of the view's element,
;; where no selector on the page reaches. The page is given one function
;; that finds it, so a test's script names the box in one way.
(define (install! page)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Runtime.evaluate"
        (list (cons "expression"
                    (string-append
                      "window.scrollBox = (view) => view.shadowRoot.getElementById('scroller');"
                      " window.caretOf = (view) => view.shadowRoot.querySelector(':is(#carets, #foot-carets) > [part~=\"primary\"]:not([hidden])');"
                      " true"))))))
  (void))

;; The primary cursor's caret is painted in that shadow root too. Its
;; box, or #f where the view paints none; called where an element's box
;; is read, in a task of the browser's.
(define (caret page view)
  (let* ([answer (cdp-call (page-session page) "Runtime.evaluate"
                   (list (cons "expression"
                               (format (string-append
                                         "(() => { const c = document.getElementById('view-~a').shadowRoot"
                                         ".querySelector(':is(#carets, #foot-carets) > [part~~=\"primary\"]:not([hidden])');"
                                         " if (c === null) return null; const r = c.getBoundingClientRect();"
                                         " return [r.left, r.top, r.width, r.height]; })()")
                                       view))
                         (cons "returnByValue" #t)))]
         [value (assoc "value" (cdr (assoc "result" answer)))])
    (and value (vector? (cdr value))
         (let ([b (cdr value)])
           (make-rectangle (vector-ref b 0) (vector-ref b 1) (vector-ref b 2) (vector-ref b 3))))))

;; Every caret the view paints, the primary's or not, as its box; called
;; as caret is.
(define (carets page view)
  (let* ([answer (cdp-call (page-session page) "Runtime.evaluate"
                   (list (cons "expression"
                               (format (string-append
                                         "[...document.getElementById('view-~a').shadowRoot.querySelectorAll(':is(#carets, #foot-carets) > [part~~=\"caret\"]:not([hidden])')]"
                                         ".map((c) => { const r = c.getBoundingClientRect(); return [r.left, r.top, r.width, r.height]; })")
                                       view))
                         (cons "returnByValue" #t)))]
         [value (assoc "value" (cdr (assoc "result" answer)))])
    (map (lambda (b) (make-rectangle (vector-ref b 0) (vector-ref b 1) (vector-ref b 2) (vector-ref b 3)))
         (if (and value (vector? (cdr value))) (vector->list (cdr value)) '()))))
