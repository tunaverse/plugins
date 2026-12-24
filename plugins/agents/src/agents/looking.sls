#!tuna
(plugin (agents looking))
(import (agents) (layout) (views) (buffers) (commands) (hooks))

;; Whoever runs a command was looking at the window selected before it, and
;; at the one it runs in: a click runs in the window clicked. A window that
;; only shows an agent may have nobody before it.
(define (%look command)
  (let ([left (views:buffer (layout:selected-view))] [here (buffers:current)])
    (for-each
      (lambda (b) (when b (for-each agents:mark-seen! (agents:in-buffer b))))
      (if (eq? left here) (list here) (list left here)))))

(hooks:add! commands:before-command %look)
