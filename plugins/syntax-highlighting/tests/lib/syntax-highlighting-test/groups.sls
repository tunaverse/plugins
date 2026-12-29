#!tuna
(plugin (syntax-highlighting-test groups))
(import (test-runner) (document) (modes) (buffers) (jobs) (syntax-highlighting) (syntax-highlighting-test highlight) (hooks) (tables))

(tables:define-table keymap "Keys.")
(hooks:define-hook mode-hook "Setup.")
(modes:define-major-mode mode (keymap keymap) (hook mode-hook))

(buffers:define-layer layer (evaporate))

(jobs:define-worker (%groups input emit receive)
  (import (syntax-highlighting job) (syntax-highlighting-test highlight))
  (serve input emit receive make-groups-highlight))

(define (texts b)
  (test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (buffers:version b))))
  (map (lambda (s) (document:text (buffers:document b) (car s) (cadr s)))
       (buffers:spans (buffers:layer b layer) 0 (document:length (buffers:document b)))))

(tables:set! syntax-highlighting:highlighters mode
  (syntax-highlighting:make-highlighter %groups (list layer) (lambda (buffer language data) '())))
