#!tuna
(import (tuna) (test) (test-runner) (hooks) (options) (tables) (buffers) (languages) (modes) (treesit)
        (treesit-install) (treesit-install-test) (syntax-highlighting-test marks) (syntax-highlighting-test embedding))

(languages:define-grammar python (git treesit-install-test:vendored treesit-install-test:pinned))

(tables:define-table keymap "Keys.")
(hooks:define-hook hook "Setup.")
(modes:define-major-mode pyish (keymap keymap) (hook hook))
(languages:define-language "pyish" (mode pyish) (grammar python))

(test "a range of another buffer in a language whose grammar is installed is coloured once the build ends"
  (let ([host (syntax-highlighting-test/embedding:hosted "host" "<<pyish def f(x):\n    return x\n>>")])
    (syntax-highlighting-test/marks:faces-become host '(("<<pyish def f(x):\n    return x\n>>" string)))
    (options:set! treesit-install:when-missing (treesit-install:missing always))
    (treesit-install-test:buffer-in pyish)
    (treesit-install-test:wait-told "Installed the tree-sitter grammar for python")
    (test-runner:wait-until
      (lambda () (member '("def" keyword.function) (syntax-highlighting-test/marks:faces host)))
      (lambda () (syntax-highlighting-test/marks:faces host)))))
