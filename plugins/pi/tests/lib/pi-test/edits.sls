#!tuna
(plugin (pi-test edits))
(import (test-pi))

;; The second message's turn was stopped, so leaving it asks nothing.
(define (save!)
  (test-pi:save-session! "edited-session"
    (list (test-pi:entry "m1" #f (test-pi:user-message "First"))
          (test-pi:entry "r1" "m1" (test-pi:assistant-message "stop" (test-pi:text-block "Done")))
          (test-pi:entry "m2" "r1" (test-pi:user-message "And then"))
          (test-pi:entry "r2" "m2" (test-pi:assistant-message "aborted" (test-pi:text-block "Half"))))))
