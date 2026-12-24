#!tuna
(plugin (mode-icons-test modes))
(import (modes) (languages) (mode-icons) (hooks) (tables))

(tables:define-table keymap)

(hooks:define-hook hook)

(modes:define-major-mode parent (keymap keymap) (hook hook))
(modes:define-major-mode child (parent parent) (keymap keymap) (hook hook))
(modes:define-major-mode grandchild (parent child) (keymap keymap) (hook hook))
(modes:define-major-mode sibling (parent parent) (keymap keymap) (hook hook))
(modes:define-major-mode bare (keymap keymap) (hook hook))

(languages:define-language "parent-lang" (mode parent))
(languages:define-language "child-lang" (mode child))

(tables:set! mode-icons:icons child 'plugin-choice)
