#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (layout) (layout-split) (buffers) (document) (editing) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700])))
(define (evaluate js) (views-test/settled:evaluate page js))
(define b (buffers:make (buffers:free-name "text") "one\n"))
(define (text) (document:text (buffers:document b)))

(test "a page types on after the view an input method composed in has closed"
  (layout:switch-to-buffer b)
  (test-browser:wait-for-applied page)
  (test-browser:press! page "C-x 2")
  (test-browser:wait-for-applied page)
  (test-browser:call
    (lambda () (cdp-call (page-session page) "Input.imeSetComposition" '(("text" . "App") ("selectionStart" . 3) ("selectionEnd" . 3)))))
  (layout:delete-view)
  (test-browser:wait-for-applied page)
  (evaluate "(() => { const h = document.querySelector('.view-lines[contenteditable=\"true\"]'); h.focus(); document.getSelection().collapse(h.querySelector('.line').firstChild, 0); return true; })()")
  (test-browser:wait-for-applied page)
  (test-browser:call (lambda () (page-type! page "kept")))
  (test-runner:wait-until (lambda () (equal? "keptone\n" (text))) text))
