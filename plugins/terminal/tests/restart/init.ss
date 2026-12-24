#!tuna
(use-plugin terminal
  (config
    (options:set! terminal:shell '("bash" "--norc" "--noprofile"))
    (options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))
    (hooks:add! terminal:restored
      (lambda () (putprop 'restart 'restored (cons (getprop 'restart 'started '()) (getprop 'restart 'restored '())))))
    (hooks:add! terminal:started
      (lambda (b) (putprop 'restart 'started (cons (buffers:name b) (getprop 'restart 'started '())))))))
