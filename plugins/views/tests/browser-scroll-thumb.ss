#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (views) (layout) (buffers)
        (minibuffer) (completion) (completion-list) (command-picker) (views-test box))

(define page (test-browser:open (page-options [width 1000] [height 700])))

(views-test/box:install! page)

(define (evaluate js)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" js) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define file ".layout-view.selected > .view")

(define listed ".view .view:has(.completion-row)")

;; The thumb's alpha, the first colour of the computed scrollbar-color,
;; which Chromium writes as rgba() or with a slash before the alpha.
(define (thumb-alpha selector)
  (evaluate (string-append "(() => { const c = getComputedStyle(scrollBox(document.querySelector('" selector "'))).scrollbarColor.split(')')[0];"
                           " return Number(c.includes('/') ? c.split('/')[1] : c.startsWith('rgba') ? c.split(',')[3] : 1); })()")))

(define (point-at selector)
  (vector->list (evaluate (string-append "(() => { const r = document.querySelector('" selector "').getBoundingClientRect();"
                                         " return [r.left + r.width / 2, r.top + r.height / 2]; })()"))))

(define (move-to! selector)
  (let ([at (point-at selector)])
    (test-browser:call
      (lambda ()
        (cdp-call (page-session page) "Input.dispatchMouseEvent"
          (list (cons "type" "mouseMoved") (cons "x" (inexact (car at))) (cons "y" (inexact (cadr at)))))))))

(define (thumb-comes-to? selector alpha)
  (test-runner:wait-until (lambda () (= alpha (thumb-alpha selector))))
  #t)

(test "a view's scroll thumb shows only while the pointer is over it, a view inside another's content too"
  (let ([b (buffers:make (buffers:free-name "long")
             (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 500))))])
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)
    (check (thumb-comes-to? file 0))
    (move-to! file)
    (check (thumb-comes-to? file 0.4))
    (test-browser:press! page "M-x")
    (test-browser:wait-for-applied page)
    (check (thumb-comes-to? listed 0))
    (move-to! listed)
    (check (thumb-comes-to? listed 0.4))
    (test-browser:press! page "C-g")))
