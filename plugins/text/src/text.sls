#!tuna
(plugin text)
(import (modes) (files) (views) (languages) (syntax) (hooks) (options) (tables))

(tables:define-table keymap
  "Keys in every buffer whose major mode derives from text:mode, searched after the mode's own keymap.")

(hooks:define-hook mode-hook
  "Called in each buffer that turns on a mode derived from text:mode, before the mode's own hook.")

(modes:define-major-mode mode
  (lighter "Text")
  (keymap keymap)
  (hook mode-hook))

(languages:define-language "plaintext"
  (mode mode)
  (aliases "text" "fundamental")
  (file-names "txt" "text"))

(define (%set-local-options) (options:set-local! files:require-final-newline #t views:wrap-lines #t))

(hooks:add! mode-hook %set-local-options)
;; Emacs's text-mode-syntax-table: the apostrophe, the Hebrew geresh and
;; gershayim, the middle dot, the hyphenation point and the fullwidth
;; colon join the letters around them, as Unicode's word boundaries say.
(tables:set! syntax:word-characters mode "'\x5f3;\x5f4;\xb7;\x2027;\xff1a;")
