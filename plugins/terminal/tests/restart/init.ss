(use-plugin terminal
  (config
    (options:set! terminal:shell '("bash" "--norc" "--noprofile"))
    (options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))
    (hooks:add! terminal:started
      (lambda (b) (putprop 'restart 'started (cons (buffers:name b) (getprop 'restart 'started '())))))))
