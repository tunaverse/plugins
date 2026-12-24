#!tuna
(plugin dingo)
(import (languages) (modes) (prog) (hooks) (tables) (options) (jobs) (buffers) (document) (auto-mode) (comment-syntax)
        (sexp) (at-syntax) (only (at-syntax lexer) header-command) (dingo lexer))

(tables:define-table keymap "Keys in Dingo buffers.")

(tables:define-table languages
  "Maps the name on a page's #! line to the character that starts its commands, such as #\\◊; a name without an entry reads with @ commands.")

(hooks:define-hook mode-hook "Called in each buffer that turns on dingo:mode, after prog:mode-hook.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Dingo")
  (keymap keymap)
  (hook mode-hook))

(languages:define-language "dingo"
  (mode mode)
  (file-names "dm")
  (line-comments ("@;"))
  (block-comments ("@;{" "}"))
  (strings ("\"" "\"" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "!$%&*/:<=>?^_~+-."))

(jobs:define-worker (%highlighter input emit receive)
  (import (syntax-highlighting job) (at-syntax highlight) (dingo lexer))
  (serve input emit receive
    (lambda () (make-at-highlight read-chez page-header))))

(define (%header text) (page-header (tables:entries languages) text))

(define (%first-line b)
  (let ([doc (buffers:document b)])
    (document:text doc 0 (fxmin 1000 (document:length doc)))))

;; The #! line names the language, so it outranks the file's name, as
;; auto-mode's programs do.
(define (%choose buffer name)
  (let ([page (page-name (%first-line buffer))])
    (and page (tables:ref languages page #f) mode)))

;; The languages' comment starts with @, which a page of another command
;; character reads as text.
(define (%comment-start! b)
  (let* ([header (%header (%first-line b))]
         [command (if header (header-command header) #\@)])
    (buffers:with-buffer b
      (if (char=? command #\@)
          (options:unset-local! comment-syntax:start)
          (options:set-local! comment-syntax:start (string command #\;))))))

(define (%space-before-pair? b position open)
  (let ([header (%header (%first-line b))])
    (at-syntax:space-before-pair? (if header (header-command header) #\@) b position open)))

(define (%after-edit b edit)
  (let ([doc (buffers:document b)])
    (when (fx= (document:line doc (buffers:edit-start edit)) 1)
      (%comment-start! b))))

(define (%set-up)
  (%comment-start! (buffers:current))
  (hooks:add-local! buffers:after-edit %after-edit)
  (hooks:add-local! sexp:space-before-pair? %space-before-pair?))

(at-syntax:register-mode! mode read-chez %header %highlighter
  (lambda (buffer) (tables:entries languages)))
(tables:set! languages "dingo" #\@)
(hooks:add! mode-hook %set-up)
(hooks:add! auto-mode:choosers %choose -10)
