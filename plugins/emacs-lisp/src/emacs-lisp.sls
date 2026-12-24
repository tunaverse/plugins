#!tuna
(plugin emacs-lisp)
(import (languages) (modes) (prog) (hooks) (options) (tables) (buffers) (document) (syntax) (indentation) (lisp-indentation)
        (comment-syntax) (only (syntax-highlighting job) position-mapping) (emacs-lisp lexer))

(tables:define-table keymap "Keys in Emacs Lisp buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on emacs-lisp:mode, after prog:mode-hook.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "ELisp")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar elisp
  (git "https://github.com/Wilfred/tree-sitter-elisp" "0cbf0906d9ee707c8c109422fba9cdd17ae13dcf"))

(languages:define-language "emacs-lisp"
  (mode mode)
  (aliases "elisp" "el" "emacs")
  (file-names "el" ".emacs" ".gnus" ".viper" "_emacs" "Project.ede")
  (interpreters "emacs")
  (grammar elisp)
  (line-comments (";"))
  (strings ("\"" "\"" (escape #\\)))
  (brackets ("(" ")") ("[" "]"))
  (symbol-characters "!$%&*+-./:<=>?@^_{|}~"))

(define %no-marks (syntax:lexeme-marks))
(define %open-ended (syntax:lexeme-marks open-ended))
(define %mismatched (syntax:lexeme-marks mismatched))

(define (lexer document)
  (unless (document? document)
    (assertion-violation 'emacs-lisp:lexer "not a document" document))
  (let ([text (document:text document)] [acc '()])
    (let-values ([(start-of end-of) (position-mapping document (string-length text))])
      (lex text
        (lambda (class start end depth open-ended? mismatched?)
          (set! acc (cons (syntax:make-lexeme class (start-of start) (end-of end) depth
                            (cond [open-ended? %open-ended] [mismatched? %mismatched] [else %no-marks]))
                          acc)))))
    (list->vector (reverse acc))))

(tables:define-table indent-rules
  "Maps a symbol to how a form with that head indents, as the lisp-indent-function property does in Emacs: the number of arguments it takes before its body, or (emacs-lisp:indent-method defun), which puts the next line 2 columns past the opening bracket while the last argument before it is on the bracket's line.")

(define-enumeration indent-method (defun) %indent-methods)

(define (%text-at buffer position)
  (document:token (buffers:document buffer) position))

;; A line starting with a keyword lines up under the keyword that starts
;; the nearest line above in the list, as calculate-lisp-indent does, so
;; the pairs of a plist stay in one column.
(define (%keyword-column buffer position children)
  (and (eqv? (%text-at buffer position) #\:)
       (let loop ([rest (reverse children)])
         (let ([start (lisp-indentation:sexp-start (car rest))])
           (cond
             [(null? (cdr rest)) #f]
             [(lisp-indentation:first-on-line? buffer start)
              (and (eqv? (%text-at buffer start) #\:) (indentation:column buffer start))]
             [else (loop (cdr rest))])))))

;; Emacs's lisp--local-defform-body-p: the definitions cl-flet and its
;; kin take indent as defun does.
(define (%local-definition? buffer position)
  (let ([openings (syntax:openings buffer position)])
    (and (fx>= (length openings) 3)
         (let* ([tail (list-tail openings (fx- (length openings) 3))]
                [form (car tail)]
                [bindings (cadr tail)]
                [found (lisp-indentation:children buffer (syntax:lexeme-end form) (syntax:lexeme-end bindings))])
           (and (fx= (length found) 2)
                (member (lisp-indentation:name buffer (car found))
                        '("cl-flet" "cl-labels" "cl-macrolet" "cl-flet*" "cl-symbol-macrolet"))
                #t)))))

(define (%list-column buffer position open children)
  (let ([name (let ([text (lisp-indentation:name buffer (car children))])
                ;; To Emacs a head starting with \, such as \n, is no symbol.
                (and text (not (char=? (string-ref text 0) #\\)) text))]
        [local? (%local-definition? buffer position)])
    (if (or name local?)
        (let ([method (if local?
                          (indent-method defun)
                          (tables:ref indent-rules (string->symbol name) #f))])
          (or (lisp-indentation:method-column buffer open children method)
              (%keyword-column buffer position children)
              (lisp-indentation:normal-column buffer open children)))
        (lisp-indentation:data-column buffer open children))))

(define (indenter buffer position)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'emacs-lisp:indenter "not a buffer" buffer))
  (unless (and (fixnum? position) (fx<= 0 position (document:length (buffers:document buffer))))
    (assertion-violation 'emacs-lisp:indenter "not a position in the buffer" position))
  (lisp-indentation:line buffer position
    (lambda (open children) (%list-column buffer position open children))))

;; The lisp-indent-function properties Emacs sets, with the libraries
;; whose macros Emacs Lisp files use, such as cl-lib, loaded.
(for-each
  (lambda (group)
    (for-each (lambda (name) (tables:set! indent-rules name (car group))) (cdr group)))
  (list
    (cons 0
          '(atomic-change-group benchmark-elapse benchmark-progn combine-after-change-calls debugger-env-macro
            delay-mode-hooks dont-compile eval-and-compile eval-when-compile ignore-errors inline progn
            replace--push-stack save-current-buffer save-excursion save-mark-and-excursion save-match-data
            save-restriction save-selected-window save-window-excursion thread-first thread-last track-mouse
            transient-with-shadowed-buffer while-no-input with-auto-compression-mode
            with-buffer-unmodified-if-unchanged with-existing-directory with-local-quit
            with-minibuffer-completions-window with-minibuffer-selected-window with-no-warnings
            with-output-to-string with-silent-modifications with-temp-buffer with-undo-amalgamate
            without-remote-files without-restriction))
    (cons 1
          '(and-let* backtrace--with-output-variables benchmark-run benchmark-run-compiled
            byte-compile-maybe-guarded byte-optimize--pcase catch cl-block cl-case cl-defstruct cl-do-all-symbols
            cl-do-symbols cl-dolist cl-dotimes cl-ecase cl-etypecase cl-eval-when cl-flet cl-flet*
            cl-generic-define-generalizer cl-labels cl-letf cl-letf* cl-macrolet cl-multiple-value-setq cl-once-only
            cl-return-from cl-symbol-macrolet cl-the cl-typecase cl-with-gensyms cps--add-state
            cps--with-value-wrapper def-edebug-elem-spec def-edebug-spec define-generic-mode define-ibuffer-sorter
            deftheme defvar-keymap dlet dolist dotimes easy-mmode-defmap easy-mmode-defsyntax ert-font-lock-deftest
            ert-font-lock-deftest-file ert-info eval-after-load group-n gv-define-expander handler-bind handler-case
            ignore-error inline--leteval inline--letlisteval inline-letevals iter-do let let* let-alist
            let-when-compile letrec macroexp--accumulate macroexp--with-extended-form-stack
            minibuffer-with-setup-hook oclosure-define pcase pcase-dolist pcase-exhaustive pcase-let pcase-let*
            prog1 report-errors rx-let rx-let-eval seq-doseq submatch-n thunk-let thunk-let* unless unwind-protect
            use-package-with-elapsed-timer wallpaper-setter-create when when-let when-let* while while-let
            with-case-table with-category-table with-coding-priority with-connection-local-application-variables
            with-current-buffer with-delayed-message with-demoted-errors with-environment-variables
            with-eval-after-load with-file-modes with-help-window with-locale-environment with-memoization
            with-mutex with-output-to-temp-buffer with-selected-frame with-selected-window with-suppressed-warnings
            with-syntax-table with-temp-file with-temp-message with-timeout with-window-non-dedicated))
    (cons 2
          '(** bindings--define-key cl--define-built-in-type cl--parsing-keywords cl-callf cl-defgeneric
            cl-define-compiler-macro cl-defmacro cl-defsubst cl-deftype cl-defun cl-destructuring-bind cl-do cl-do*
            cl-iter-defun cl-multiple-value-bind cl-progv combine-change-calls comment-with-narrowing condition-case
            condition-case-unless-debug cps--with-dynamic-binding defadvice define-advice define-ibuffer-filter
            define-ibuffer-op defmacro defsubst defun defvar-local dolist-with-progress-reporter
            dotimes-with-progress-reporter eldoc--documentation-strategy-defcustom ert-deftest gv-define-setter
            gv-letplace if if-let if-let* macroexp-let2* map-let named-let oclosure-lambda pcase-defmacro prog2
            seq-let static-if with-restriction with-slots with-wrapper-hook))
    (cons 3
          '(cl-callf2 macroexp-let2 oclosure--lambda with-current-buffer-window with-displayed-buffer-window
            with-temp-buffer-window))
    (cons 5
          '(easy-mmode-define-navigation))
    (cons (indent-method defun)
          '(autoload cl-defmethod cl-generic-define-context-rewriter defalias defclass defconst defcustom defface
            defgroup defimage define-abbrev define-abbrev-table define-alternatives define-auto-insert
            define-button-type define-category define-ccl-program define-char-code-property define-charset
            define-charset-internal define-coding-system define-derived-mode define-fringe-bitmap
            define-global-minor-mode define-globalized-minor-mode define-ibuffer-column define-inline
            define-iso-single-byte-charset define-key-after define-keymap define-mail-user-agent define-minor-mode
            define-multisession-variable define-obsolete-function-alias define-obsolete-variable-alias
            define-short-documentation-group define-skeleton define-translation-hash-table define-translation-table
            define-widget define-widget-keywords defmath defvar defvaralias easy-menu-define
            easy-mmode-define-global-mode easy-mmode-define-minor-mode isearch-define-mode-toggle iter-defun
            iter-lambda keymap-set-after lambda pcase-lambda rx-define transient--with-emergency-exit
            transient-append-suffix transient-augment-suffix transient-define-argument transient-define-infix
            transient-define-prefix transient-define-suffix transient-insert-suffix transient-remove-suffix
            transient-replace-suffix use-package use-package-as-one use-package-only-one
            use-package-process-keywords which-key-add-keymap-based-replacements
            which-key-add-major-mode-key-based-replacements))))

(tables:set! syntax:lexers mode lexer)
(tables:set! syntax:escapes mode #\\)
(tables:set! indentation:indenters mode indenter)
(hooks:add! mode-hook
  (lambda ()
    (options:set-local! indentation:step 2)
    (options:set-local! comment-syntax:add 1)
    (options:set-local! comment-syntax:column 40)))
