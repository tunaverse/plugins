#!tuna
;; A start may restore buffers before a test file's imports are loaded, and
;; what restoring says goes to standard error with no echo area.
(import (tuna) (options) (test-pi) (pi client) (acp-test) (undo-log) (echo-area))

(acp-test:use-fake!)
(use-plugin terminal
  (config
    (options:set! terminal:shell '("bash" "--norc" "--noprofile"))
    (options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))))
(use-plugin runs
  (config (options:set! runs:shell '("/bin/sh" "-c"))))
;; The test home is under /tmp, where undo-log keeps no log by default.
(options:set! undo-log:keep-log? (lambda (path) #t))
