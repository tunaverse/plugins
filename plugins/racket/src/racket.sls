#!tuna
(plugin racket)
(import (languages) (modes) (prog) (hooks) (options) (tables) (buffers) (document) (syntax) (indentation) (lisp-indentation)
        (comment-syntax) (only (syntax-highlighting job) position-mapping) (racket lexer))

(tables:define-table keymap "Keys in Racket buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on racket:mode, after prog:mode-hook.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Racket")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar racket
  (git "https://github.com/6cdh/tree-sitter-racket" "b3cbbde75ce2de3079e33c7fe90bd41b1d45be48"))

(languages:define-language "racket"
  (mode mode)
  (aliases "rkt")
  (file-names "rkt" "rktd" "rktl")
  (interpreters "racket")
  (grammar racket)
  (line-comments (";"))
  (block-comments ("#|" "|#"))
  (strings ("\"" "\"" (escape #\\)))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "!$%&*+-./:<=>?@^_~#|\\"))

(define %no-marks (syntax:lexeme-marks))
(define %open-ended (syntax:lexeme-marks open-ended))
(define %mismatched (syntax:lexeme-marks mismatched))

(define (lexer document)
  (unless (document? document)
    (assertion-violation 'racket:lexer "not a document" document))
  (let ([text (document:text document)] [acc '()])
    (let-values ([(start-of end-of) (position-mapping document (string-length text))])
      (lex text
        (lambda (class start end depth open-ended? mismatched?)
          (set! acc (cons (syntax:make-lexeme class (start-of start) (end-of end) depth
                            (cond [open-ended? %open-ended] [mismatched? %mismatched] [else %no-marks]))
                          acc)))))
    (list->vector (reverse acc))))

(tables:define-table indent-rules
  "Maps a symbol to how a form with that head indents: the number of arguments it takes before its body, negative to line up the later ones under the first rather than two steps in; (racket:indent-method defun), which puts the body one step in; or a procedure of the buffer and the position of the form's opening bracket that returns that number.")

(define-enumeration indent-method (defun) %indent-methods)

(define (%class? lexeme class) (eq? (syntax:lexeme-class lexeme) class))

(define (%text buffer lexeme)
  (document:text (buffers:document buffer) (syntax:lexeme-start lexeme) (syntax:lexeme-end lexeme)))

(define (%prefix? prefix s)
  (let ([n (string-length prefix)])
    (and (fx<= n (string-length s)) (string=? prefix (substring s 0 n)))))

(define (%line buffer position) (document:line (buffers:document buffer) position))

;; Lines are added until count lexemes are found, so asking about a
;; form's head does not read the rest of the buffer.
(define (%lexemes-after buffer bracket count)
  (let* ([doc (buffers:document buffer)] [last-line (document:line doc (document:length doc))])
    (let loop ([line (document:line doc bracket)])
      (let* ([end (if (fx< line last-line) (fx- (document:line-start doc (fx+ line 1)) 1) (document:length doc))]
             [found (remp (lambda (l) (%class? l (syntax:class comment))) (syntax:lexemes buffer (fx+ bracket 1) end))])
        (if (or (fx>= (length found) count) (fx= line last-line))
            found
            (loop (fx+ line 1)))))))

(define (%let-count buffer bracket)
  (let ([ls (%lexemes-after buffer bracket 3)])
    (if (fx< (length ls) 2)
        2
        (let ([next (cadr ls)])
          (cond
            [(and (member (%text buffer next) '("(" "[" "{"))
                  (fx= (%line buffer (syntax:lexeme-start next)) (%line buffer bracket)))
             1]
            [(member (%text buffer next) '("#:forall" "#:∀")) -3]
            [(and (pair? (cddr ls)) (string=? (%text buffer (caddr ls)) ":")) -4]
            [else 2])))))

(define (%second-starts? buffer bracket chars)
  (let ([ls (%lexemes-after buffer bracket 2)])
    (and (pair? ls) (pair? (cdr ls)) (memv (string-ref (%text buffer (cadr ls)) 0) chars))))

(define (%for-count buffer bracket)
  (if (%second-starts? buffer bracket '(#\: #\#)) -3 -1))

(define (%for/fold-count buffer bracket)
  (if (%second-starts? buffer bracket '(#\:)) -4 -2))

(define (%method buffer name bracket)
  (let ([rule (or (tables:ref indent-rules (string->symbol name) #f)
                  (cond
                    [(or (%prefix? "def" name) (%prefix? "with-" name)) (indent-method defun)]
                    [(%prefix? "begin" name) 0]
                    [(or (%prefix? "for/" name) (%prefix? "for*/" name)) %for-count]
                    [else #f]))])
    (if (procedure? rule)
        (let ([n (rule buffer bracket)])
          (unless (fixnum? n)
            (assertion-violation 'racket:indenter "the rule did not return a count" name rule n))
          n)
        rule)))

(define (%normal-column buffer children)
  (let ([column-of (lambda (s) (indentation:column buffer (lisp-indentation:sexp-start s)))]
        [line-of (lambda (s) (%line buffer (lisp-indentation:sexp-start s)))])
    (cond
      [(find (lambda (s) (lisp-indentation:first-on-line? buffer (lisp-indentation:sexp-start s))) (reverse children)) => column-of]
      [(and (pair? (cdr children)) (fx= (line-of (cadr children)) (line-of (car children)))) (column-of (cadr children))]
      [else (column-of (car children))])))

(define (%special-column buffer bracket-column children count)
  (let ([distinguished (fxabs count)]
        [k (fx- (length children) 1)]
        [step (buffers:with-buffer buffer (indentation:step))])
    (cond
      [(fx= distinguished k) (fx+ bracket-column step)]
      [(fx< distinguished k) (%normal-column buffer children)]
      [(or (fx>= count 0) (fx= k 0)) (fx+ bracket-column (fx* 2 step))]
      [else (indentation:column buffer (lisp-indentation:sexp-start (cadr children)))])))

;; A line starting with : after a list, as Typed Racket's result type
;; does after the formals, lines up under it.
(define (%defun-column buffer position bracket-column children)
  (let* ([last (car (last-pair children))]
         [l (lisp-indentation:sexp-lexeme last)])
    (if (and (eqv? (document:token (buffers:document buffer) position) #\:)
             (%class? l (syntax:class open))
             (fx= (lisp-indentation:sexp-start last) (syntax:lexeme-start l)))
        (indentation:column buffer (syntax:lexeme-start l))
        (fx+ bracket-column (buffers:with-buffer buffer (indentation:step))))))

(define (%list-column buffer position open children)
  (let* ([doc (buffers:document buffer)]
         [bracket (fx- (syntax:lexeme-end open) 1)]
         [inside (syntax:lexeme-end open)]
         [head (car children)]
         [next (and (fx< (fx+ inside 1) (document:length doc)) (document:token doc (fx+ inside 1)))]
         ;; As racket-mode, only a head right after the bracket has rules.
         [name (and (fx= (syntax:lexeme-start (lisp-indentation:sexp-lexeme head)) inside)
                    (lisp-indentation:name buffer head))])
    (cond
      ;; A list of data, such as #hash's pairs or a contract's #:keyword
      ;; arguments, and redex's --- line.
      [(or (and (eqv? (document:token doc inside) #\#) (not (eqv? next #\%)))
           (and name (fx>= (string-length name) 3) (for-all (lambda (c) (char=? c #\-)) (string->list name))))
       (indentation:column buffer inside)]
      [else
       (let ([method (and name (%method buffer name bracket))]
             [bracket-column (indentation:column buffer bracket)])
         (cond
           [(eq? method (indent-method defun)) (%defun-column buffer position bracket-column children)]
           [method (%special-column buffer bracket-column children method)]
           [else (%normal-column buffer children)]))])))

(define (indenter buffer position)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'racket:indenter "not a buffer" buffer))
  (unless (and (fixnum? position) (fx<= 0 position (document:length (buffers:document buffer))))
    (assertion-violation 'racket:indenter "not a position in the buffer" position))
  ;; racket-mode indents a comment line as code.
  (lisp-indentation:calculate buffer position
    (lambda (open children) (%list-column buffer position open children))))

(for-each
  (lambda (rule)
    (let ([name (symbol->string (car rule))])
      ;; Typed Racket's older spellings, such as let:.
      (tables:set! indent-rules (car rule) (cdr rule))
      (tables:set! indent-rules (string->symbol (string-append name ":")) (cdr rule))))
  `((begin0 . 1) (c-declare . 0) (c-lambda . 2) (call-with-input-file . ,(indent-method defun))
    (call-with-input-file* . ,(indent-method defun)) (call-with-output-file . ,(indent-method defun))
    (call-with-output-file* . ,(indent-method defun)) (case . 1) (case-lambda . 0) (catch . 1)
    (class . ,(indent-method defun)) (class* . ,(indent-method defun)) (compound-unit/sig . 0) (cond . 0) (delay . 0)
    (do . 2) (dynamic-wind . 0) (fn . 1) (for . ,%for-count) (for/lists . ,%for/fold-count) (for/fold . ,%for/fold-count)
    (for/foldr . ,%for/fold-count) (for* . ,%for-count) (for*/lists . ,%for/fold-count) (for*/fold . ,%for/fold-count)
    (for*/foldr . ,%for/fold-count) (instantiate . 2) (interface . 1) (λ . ,(indent-method defun))
    (lambda . ,(indent-method defun)) (lambda/kw . ,(indent-method defun)) (let . ,%let-count) (let* . 1) (letrec . 1)
    (letrec-values . 1) (let-values . 1) (let*-values . 1) (let+ . 1) (let-syntax . 1) (let-syntaxes . 1)
    (letrec-syntax . 1) (letrec-syntaxes . 1) (letrec-syntaxes+values . -2) (local . 1) (let/cc . ,(indent-method defun))
    (let/ec . ,(indent-method defun)) (match . 1) (match* . 1) (match-define . ,(indent-method defun)) (match-lambda . 0)
    (match-lambda* . 0) (match-let . 1) (match-let* . 1) (match-let*-values . 1) (match-let-values . 1)
    (match-letrec . 1) (match-letrec-values . 1) (match/values . 1) (mixin . 2) (module . 2) (module+ . 1) (module* . 2)
    (opt-lambda . 1) (parameterize . 1) (parameterize-break . 1) (parameterize* . 1) (place . 1) (place/context . 1)
    (quasisyntax/loc . 1) (receive . 2) (require/typed . 1) (require/typed/provide . 1) (send* . 1) (shared . 1)
    (sigaction . 1) (splicing-let . 1) (splicing-letrec . 1) (splicing-let-values . 1) (splicing-letrec-values . 1)
    (splicing-let-syntax . 1) (splicing-letrec-syntax . 1) (splicing-let-syntaxes . 1) (splicing-letrec-syntaxes . 1)
    (splicing-letrec-syntaxes+values . -2) (splicing-local . 1) (splicing-syntax-parameterize . 1)
    (struct . ,(indent-method defun)) (syntax-case . 2) (syntax-case* . 3) (syntax-rules . 1) (syntax-id-rules . 1)
    (syntax-parse . 1) (syntax-parser . 0) (syntax-parameterize . 1) (syntax/loc . 1) (test-begin . 0) (test-case . 1)
    (unit . ,(indent-method defun)) (unit/sig . 2) (unless . 1) (when . 1) (while . 1)))

(tables:set! syntax:lexers mode lexer)
(tables:set! syntax:escapes mode #\\)
(tables:set! syntax:interchangeable-brackets mode #t)
(tables:set! indentation:indenters mode indenter)
(hooks:add! mode-hook
  (lambda ()
    (options:set-local! indentation:step 2)
    (options:set-local! comment-syntax:add 1)
    (options:set-local! comment-syntax:column 40)))
