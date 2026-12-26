#!tuna
(plugin (agents marks))
(import (icons))

;; A shape for each status, so a status is told without its colour.
(define (status-icon status)
  (case status
    [(waiting) (icons:icon 'question "?")]
    [(failed) (icons:icon 'error "×")]
    [(notified) (icons:icon 'bell "!")]
    [(working) (icons:icon 'loading "◐")]
    [(finished) (icons:icon 'pass-filled "✓")]
    [(stopped) (icons:icon 'debug-stop "■")]
    [(unknown) (icons:icon 'dash "–")]
    [(starting) (icons:icon 'ellipsis "…")]
    [else (icons:icon 'circle-large "○")]))
