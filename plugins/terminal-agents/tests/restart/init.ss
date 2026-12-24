#!tuna
(use-plugin terminal
  (config
    (options:set! terminal:shell '("bash" "--norc" "--noprofile"))
    (options:set! terminal:environment (list (cons "PS1" "$ ") (cons "HISTFILE" #f)))
    (options:set! terminal:save-interval 0.1)))
;; Reading a program's output goes on while the main thread is busy, so an
;; end can arrive before the entries below run.
(hooks:add! terminal:started
  (lambda (b)
    (when (and (file-exists? "go") (member (buffers:name b) '("10" "15")))
      (let wait ([end (+ (time-second (current-time)) 20)])
        (unless (or (processes:status (terminal:process b)) (> (time-second (current-time)) end))
          (wait end)))))
  -100)
(use-plugin terminal-agents
  (config
    (hooks:add! agents:status-changed
      (lambda (a old new) (putprop 'restart 'changes (cons (list (agents:title a) old new) (getprop 'restart 'changes '())))))))
