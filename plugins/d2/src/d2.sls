#!tuna
(plugin d2)
(import (languages) (modes) (prog) (indentation) (hooks) (options) (tables))

(tables:define-table keymap "Keys in D2 buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on d2:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "D2")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar d2
  (git "https://github.com/ravsii/tree-sitter-d2" "6268cff492e3e5579a30ae81feffbe7e222f0a04"))

;; A label need not be quoted, so a quote inside a word, as in it's, opens
;; no string.
(languages:define-language "d2"
  (mode mode)
  (aliases "d2lang")
  (file-names "d2")
  (grammar d2)
  (line-comments ("#"))
  (block-comments ("\"\"\"" "\"\"\""))
  (strings ("\"" "\"" (escape #\\) word-start line-bound) ("'" "'" word-start line-bound)
           ("|||" "|||" word-start) ("||" "||" word-start) ("|`" "`|" word-start) ("|" "|" word-start))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_-|"))

;; d2 fmt indents by 2 spaces.
(hooks:add! mode-hook (lambda () (options:set-local! indentation:step 2)))
