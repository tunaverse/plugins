#!tuna
(plugin codicons)
(import (icons))

(icons:define-set codicons
  (for interface)
  (folder "codicons/vscode-codicons/src/icons")
  (monochrome)
  (aliases
    (region primitive-square) (tabs window) (floats layers) (keyboard record-keys)
    (symbol-package symbol-namespace) (symbol-function symbol-method) (symbol-constructor symbol-method)
    (symbol-macro symbol-keyword) (symbol-heading symbol-string)))
