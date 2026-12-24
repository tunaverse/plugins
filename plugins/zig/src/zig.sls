#!tuna
(plugin zig)
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in Zig buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on zig:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Zig")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar zig
  (git "https://github.com/tree-sitter-grammars/tree-sitter-zig" "6479aa13f32f701c383083d8b28360ebd682fb7d"))

(languages:define-language "zig"
  (mode mode)
  (file-names "zig" "zon")
  (grammar zig)
  (line-comments ("//"))
  (strings ("\"" "\"" (escape #\\) line-bound) ("'" "'" (escape #\\) line-bound))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_"))
