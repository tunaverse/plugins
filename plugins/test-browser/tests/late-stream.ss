#!tuna
(import (tuna) (test) (test-browser) (test-runner) (web) (tables) (cdp page) (layout) (echo-area))

;; Datastar opens the stream with the global fetch, which a script run
;; before the page's own replaces. Holding the stream's fetch back stands
;; for a loaded machine, on which the page loads before its stream opens.
(define late-stream
  (string-append
    "const fetchNow = window.fetch;\n"
    "window.fetch = (resource, options) => String(resource).includes(\"/screen\")\n"
    "  ? new Promise((resolve) => setTimeout(resolve, 1000)).then(() => fetchNow(resource, options))\n"
    "  : fetchNow(resource, options);\n"))

(test "open returns once the page's stream has opened, though the page loaded before it"
  (let* ([page (test-browser:open (page-options) late-stream)] [client (test-browser:client page)])
    (check (memq client (web:clients)))
    (echo-area:message! "Drawn")
    (test-browser:wait-for-applied page)
    (check-equal? '("Drawn") (test-browser:call (lambda () (map element-text (page-query page ".echo-area-message")))))))
