#!tuna
(import (tuna) (options) (ask) (downloads) (downloads-test))

(downloads-test:launched!)
(downloads-test:define-tool! "1" "gated")
(options:set! downloads:when-missing (downloads:missing always))

;; The launching test opens the server's gate once both Tunas are
;; downloading, so the second's fetch starts while the first's runs.
(options:set! ask:message-writer
  (lambda (text)
    (when (string=? text "Downloading the test tool 1…")
      (downloads-test:write-file! (string-append (getenv "HOME") "/downloading") ""))))

(call-with-output-file (string-append (getenv "HOME") "/result") (lambda (p) (write (downloads-test:fetch 'test:tool) p)))
