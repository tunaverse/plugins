#!tuna
(import (test-pi) (hooks))

;; A Pi that outlived Tuna says that it still works when asked; the fake
;; has to be told to.
(when (file-exists? "streaming")
  (hooks:add! test-pi:fake-started (lambda (f) (test-pi:set-state! f '(("isStreaming" . #t))))))

(when (file-exists? "hold-name")
  (hooks:add! test-pi:fake-started (lambda (f) (test-pi:hold! f "set_session_name"))))

(import (automations prompt) (pi))
