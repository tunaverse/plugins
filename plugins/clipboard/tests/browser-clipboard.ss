(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (clipboard))

(define page (test-browser:open (page-options [width 800] [height 500])))

(define (evaluate expression)
  (test-browser:call
    (lambda () (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" expression))))))

(test "a paste on the page puts its text at point"
  (test-user:show! "one |two")
  (test-browser:wait-for-applied page)
  (evaluate "(() => { const data = new DataTransfer(); data.setData('text/plain', 'pasted '); document.body.dispatchEvent(new ClipboardEvent('paste', { clipboardData: data, bubbles: true })); })()")
  (test-runner:wait-until (lambda () (equal? "one pasted |two" (test-user:text)))))
