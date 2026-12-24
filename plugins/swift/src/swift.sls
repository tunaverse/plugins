#!tuna
(plugin swift)
(import (lsp) (languages) (modes) (prog) (indentation) (hooks) (options) (tables))

(tables:define-table keymap "Keys in Swift buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on swift:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Swift")
  (keymap keymap)
  (hook mode-hook))

;; nvim-treesitter's revision commits no parser.c, which treesit-install
;; cannot generate; this tag's commit, 0.7.4-with-generated-files, does.
(languages:define-grammar swift
  (git "https://github.com/alex-pinkus/tree-sitter-swift" "82bb3a533e0801fd2bbaa11dc49676e10bf41948"))

(languages:define-language "swift"
  (mode mode)
  (file-names "swift" "swiftinterface")
  (interpreters "swift")
  (grammar swift)
  (line-comments ("//"))
  (block-comments ("/*" "*/"))
  (strings ("#\"\"\"" "\"\"\"#") ("\"\"\"" "\"\"\"" (escape #\\))
           ("#\"" "\"#" line-bound) ("\"" "\"" (escape #\\) line-bound))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "_"))

(lsp:define-server sourcekit-lsp '("sourcekit-lsp"))

(tables:set! lsp:language-servers "swift" (list sourcekit-lsp))

;; sourcekit-lsp formats with swift-format, which indents by 2 spaces.
(hooks:add! mode-hook (lambda () (options:set-local! indentation:step 2)))
