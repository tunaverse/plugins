#!tuna
(plugin (mode-icons-test marks))
(import (icons))

(icons:define-set marks
  (for files)
  (folder "marks")
  (aliases (parent-lang mark) (child-lang mark) (plugin-choice mark) (user-choice mark) (parent-choice mark)))
