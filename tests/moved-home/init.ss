#!tuna
(import (tuna) (options) (test-pi) (pi client) (acp-test) (undo-log))

(acp-test:use-fake!)
(use-plugin terminal
  (config
    (options:set! terminal:shell '("bash" "--norc" "--noprofile"))
    (options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))))
(use-plugin runs
  (config (options:set! runs:shell '("/bin/sh" "-c"))))
;; The test home is under /tmp, where undo-log keeps no log by default.
(options:set! undo-log:keep-log? (lambda (path) #t))
