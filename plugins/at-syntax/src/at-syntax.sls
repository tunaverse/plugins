#!tuna
(plugin at-syntax)
(import (buffers) (document) (syntax) (syntax-highlighting) (only (syntax-highlighting job) position-mapping) (faces) (tables)
        (at-syntax lexer))

(define %face-roles
  (list (cons 'comment faces:comment) (cons 'string faces:string) (cons 'number faces:number)
        (cons 'boolean faces:boolean) (cons 'character faces:character) (cons 'keyword faces:keyword)
        (cons 'command faces:function) (cons 'prefix faces:punctuation.special)
        (cons 'directive faces:keyword.directive) (cons 'module faces:variable)))

(define %no-marks (syntax:lexeme-marks))
(define %open-ended (syntax:lexeme-marks open-ended))
(define %mismatched (syntax:lexeme-marks mismatched))

(define (%lexeme class start end depth open-ended? mismatched?)
  (syntax:make-lexeme class start end depth
    (cond [open-ended? %open-ended] [mismatched? %mismatched] [else %no-marks])))

(define (%header header doc)
  (header (document:text doc 0 (fxmin header-limit (document:length doc)))))

(define (%plain-header) (make-header #\@ #t '()))

;; A file's text sits inside its root node, whose opening and closing are
;; the only such tokens at the edges of its first and last lines, so they
;; are told apart without a lookup per lexeme.
(define (%position-mapping doc from to text)
  (let* ([lead (if (and (fx< from to) (document:node? (document:token doc from))) 1 0)]
         [trail (if (and (fx< (fx+ from lead) to) (eq? (document:token doc (fx- to 1)) 'close)) 1 0)])
    (if (fx= (string-length text) (fx- (fx- to from) (fx+ lead trail)))
        (let ([shift (fx+ from lead)])
          (values (lambda (i) (fx+ shift i)) (lambda (i) (fx+ shift i))))
        (let* ([unit (document:unit characters)] [base (document:offset doc from unit)])
          (values (lambda (i) (fx- (document:position doc (fx+ base i 1) unit) 1))
                  (lambda (i) (if (fx= i 0) from (document:position doc (fx+ base i) unit))))))))

;; A page's header says how to read it, and a text without one is a list
;; or a character read alone, as syntax reads a list's text from its
;; opening bracket, or a file of code.
(define (%lexer read-scheme header)
  (lambda (document)
    (unless (document? document)
      (assertion-violation 'at-syntax "not a document" document))
    (let* ([text (document:text document)] [found (%header header document)] [acc '()])
      (let-values ([(start-of end-of) (position-mapping document (string-length text))])
        (lex text (if found #f 'fragment) (or found (%plain-header)) read-scheme #t start-of
          (lambda (class start end depth open-ended? mismatched? role)
            (set! acc (cons (%lexeme class (start-of start) (end-of end) depth open-ended? mismatched?) acc)))
          (lambda (index state) #f)))
      (list->vector (reverse acc)))))

;; Lines are read in blocks that double, and a block that ends inside a
;; string or comment is read again with the lines after it, so a line
;; start inside one has its state too. A lexeme that ends before the line
;; asked for is one the caller holds. While a text has no header, a line
;; typed where one is looked for can make the lines above it part of one,
;; so a line start there has no state, and the lex goes on past them.
(define (%resumer read-scheme header)
  (lambda (doc start state need)
    (let* ([found (%header header doc)] [stated-from (if found 0 header-limit)] [need (fxmax need stated-from)]
           [size (document:length doc)] [last-line (document:line doc size)])
      (let loop ([from start] [state state]
                 [lines (fxmax 1 (fx+ 1 (fx- (document:line doc (fxmin need size)) (document:line doc start))))]
                 [lexemes '()] [states '()])
        (let* ([text-from (or (and state (state-open-start state)) from)]
               [last-of (fx+ (document:line doc from) lines)]
               [to (if (fx> last-of last-line) size (document:line-start doc last-of))]
               [text (document:text doc text-from to)]
               [skip (if (fx= text-from from) 0 (string-length (document:text doc text-from from)))]
               [last? (fx= to size)]
               [seen lexemes]
               [started states])
          (let-values ([(start-of end-of) (%position-mapping doc text-from to text)])
            (let ([end (lex text state (or found (%plain-header)) read-scheme last? start-of
                         (lambda (class s e depth open-ended? mismatched? role)
                           (when (fx>= (end-of e) from)
                             (set! seen (cons (%lexeme class (start-of s) (end-of e) depth open-ended? mismatched?) seen))))
                         (lambda (index state)
                           (when (fx> index skip)
                             (set! started (cons (and (fx>= (start-of index) stated-from) state) started)))))])
              (cond
                [(not end) (loop from state (fx* lines 2) lexemes states)]
                [(or last? (fx>= to need))
                 (values (list->vector (reverse seen)) to (list->vector (reverse started)))]
                [else (loop to end (fx* lines 2) seen started)]))))))))

(define (register-mode! mode read-scheme header worker datum)
  (unless (symbol? mode)
    (assertion-violation 'at-syntax:register-mode! "not a mode" mode))
  (unless (procedure? read-scheme)
    (assertion-violation 'at-syntax:register-mode! "not a procedure" read-scheme))
  (unless (procedure? header)
    (assertion-violation 'at-syntax:register-mode! "not a procedure" header))
  (unless (procedure? datum)
    (assertion-violation 'at-syntax:register-mode! "not a procedure" datum))
  (let ([lexer (%lexer read-scheme header)])
    (tables:set! syntax:lexers mode lexer)
    (tables:set! syntax:resumers lexer (%resumer read-scheme header))
    (tables:set! syntax:escapes mode #\\)
    (tables:set! syntax-highlighting:highlighters mode
      (syntax-highlighting:make-highlighter worker (list syntax-highlighting:faces syntax:brackets)
        (lambda (buffer language data)
          (list %face-roles (syntax:brackets-used? buffer) (datum buffer)))))))

(define (%command? buffer command lexeme)
  (let ([l (if (eq? (syntax:lexeme-class lexeme) (syntax:class atom))
               (syntax:lexeme-ending-at buffer (syntax:lexeme-start lexeme))
               lexeme)])
    (let loop ([l l])
      (and l (eq? (syntax:lexeme-class l) (syntax:class prefix))
           (or (eqv? (document:token (buffers:document buffer) (fx- (syntax:lexeme-end l) 1)) command)
               (loop (syntax:lexeme-ending-at buffer (syntax:lexeme-start l))))))))

;; A [ or { apart from a command's name or arguments is text, so none goes
;; before one typed there.
(define (space-before-pair? command buffer position open)
  (let ([l (syntax:lexeme-ending-at buffer position)])
    (not (and (member open '("[" "{"))
              l
              (case (syntax:lexeme-class l)
                [(atom) (%command? buffer command l)]
                [(close) (let* ([opening (syntax:match buffer l)]
                                [before (and opening (syntax:lexeme-ending-at buffer (syntax:lexeme-start opening)))])
                           (and before (%command? buffer command before)))]
                [else #f])))))
