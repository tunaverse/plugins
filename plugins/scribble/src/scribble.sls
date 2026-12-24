#!tuna
(plugin scribble)
(import (languages) (modes) (prog) (hooks) (tables) (jobs) (lsp) (sexp) (at-syntax) (scribble lexer) (racket lexer))

(tables:define-table keymap "Keys in Scribble buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on scribble:mode, after prog:mode-hook.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Scribble")
  (keymap keymap)
  (hook mode-hook))

(languages:define-language "scribble"
  (mode mode)
  (aliases "scrbl")
  (file-names "scrbl")
  (line-comments ("@;"))
  (block-comments ("@;{" "}"))
  (strings ("\"" "\"" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "!$%&*+-./:<=>?^_~#|\\"))

(jobs:define-worker (%highlighter input emit receive)
  (import (syntax-highlighting job) (at-syntax highlight) (racket lexer) (scribble lexer))
  (serve input emit receive
    (lambda () (make-at-highlight read-lexeme (lambda (datum text) (page-header text))))))

(define (%space-before-pair? buffer position open)
  (at-syntax:space-before-pair? #\@ buffer position open))

(at-syntax:register-mode! mode read-lexeme page-header %highlighter (lambda (buffer) #f))
(tables:set! lsp:language-servers "scribble" (list lsp:racket-langserver))
(hooks:add! mode-hook (lambda () (hooks:add-local! sexp:space-before-pair? %space-before-pair?)))
