#!tuna
(plugin fish)
(import (lsp) (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in fish script buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on fish:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Fish")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar fish
  (git "https://github.com/ram02z/tree-sitter-fish" "b7f1d682941e0c62dfcd6bf9ef481638351bab16"))

(languages:define-language "fish"
  (mode mode)
  (file-names "fish")
  (interpreters "fish")
  (grammar fish)
  (line-comments ("#" word-start))
  (strings ("\"" "\"" (escape #\\)) ("'" "'" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_-"))

(lsp:define-server fish-lsp '("fish-lsp" "start"))

(tables:set! lsp:language-servers "fish" (list fish-lsp))
