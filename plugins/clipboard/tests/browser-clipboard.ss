#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (clipboard) (echo-area))

(define page (test-browser:open (page-options [width 800] [height 500])))

(define (evaluate expression)
  (test-browser:call
    (lambda () (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" expression))))))

(test "a paste on the page puts its text at point"
  (test-user:show! "one |two")
  (test-browser:wait-for-applied page)
  (evaluate "(() => { const data = new DataTransfer(); data.setData('text/plain', 'pasted '); document.body.dispatchEvent(new ClipboardEvent('paste', { clipboardData: data, bubbles: true })); })()")
  (test-runner:wait-until (lambda () (equal? "one pasted |two" (test-user:text)))))

;; The page's call has run, and its element has left the page, by the
;; time the browser answers the write.
(test "a copy the browser refuses is told to the user"
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Browser.setPermission"
        (list (cons "permission" (list (cons "name" "clipboard-write"))) (cons "setting" "denied")))))
  (clipboard:copy-to! (test-browser:client page) "copied")
  (test-user:show! "copied|")
  (test-runner:wait-until
    (lambda () (equal? "Copy failed: the browser refused the clipboard (NotAllowedError)" (echo-area:current-message)))
    echo-area:current-message))

(test "a copy too large to reach the page says so"
  (let ([reported (test-runner:reports-during
                    (lambda ()
                      (clipboard:copy-to! (test-browser:client page) (make-string 5000000 #\x))
                      (test-user:show! "large|")
                      (test-runner:wait-until (lambda () (equal? "Copied in Tuna; too large for the computer's clipboard" (echo-area:current-message))) echo-area:current-message)))])
    (check-equal? '(web) (map condition-who reported))))
