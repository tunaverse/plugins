#!tuna
(use-plugin terminal
  (config
    (options:set! terminal:shell '("bash" "--norc" "--noprofile"))
    (options:set! terminal:environment '(("PS1" . "$ ") ("HISTFILE" . #f)))
    (options:set! terminal:save-interval 0.1)
    (hooks:add! terminal:started
      (lambda (b) (putprop 'restart 'started (cons (buffers:name b) (getprop 'restart 'started '())))))
    (hooks:add! terminal:restored
      (lambda () (putprop 'restart 'restored (cons (length (getprop 'restart 'started '())) (getprop 'restart 'restored '())))))
    (hooks:add! terminal:reports-changed
      (lambda (b) (putprop 'restart 'changed (cons (buffers:name b) (getprop 'restart 'changed '())))))))
