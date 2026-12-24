#!tuna
(plugin dust)
(import (languages) (modes) (prog) (hooks) (tables) (document) (syntax) (icons) (mode-icons) (dust lexer))

(tables:define-table keymap "Keys in DUST buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on dust:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "DUST")
  (keymap keymap)
  (hook mode-hook))

(icons:define-set logo (for files) (folder "dust/icons"))

(languages:define-language "dust"
  (mode mode)
  (file-names "dust")
  (line-comments (";"))
  (brackets ("(" ")") ("[" "]") ("{" "}")))

(define %no-marks (syntax:lexeme-marks))
(define %open-ended (syntax:lexeme-marks open-ended))
(define %mismatched (syntax:lexeme-marks mismatched))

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

;; Lines are read in blocks that double, and a block that ends inside a
;; multiline string or template is read again with the lines after it,
;; so a line start inside one has its state too.
(define (%lex-from doc from state need)
  (let* ([size (document:length doc)] [last-line (document:line doc size)])
    (let loop ([from from] [state state] [lines (fxmax 1 (fx+ 1 (fx- (document:line doc (fxmin need size)) (document:line doc from))))]
               [lexemes '()] [states '()])
      (let* ([text-from (or (state-open-start state) from)]
             [last-of (fx+ (document:line doc from) lines)]
             [to (if (fx> last-of last-line) size (document:line-start doc last-of))]
             [text (document:text doc text-from to)]
             [skip (if (fx= text-from from) 0 (string-length (document:text doc text-from from)))]
             [last? (fx= to size)]
             [found lexemes]
             [started states])
        (let-values ([(start-of end-of) (%position-mapping doc text-from to text)])
          (let ([end (lex text state start-of end-of last?
                       (lambda (class start end depth open-ended? mismatched?)
                         (set! found (cons (syntax:make-lexeme class start end depth
                                             (cond [open-ended? %open-ended] [mismatched? %mismatched] [else %no-marks]))
                                           found)))
                       (lambda (index state) (when (fx> index skip) (set! started (cons state started)))))])
            (cond
              [(not end) (loop from state (fx* lines 2) lexemes states)]
              [(or last? (fx>= to need)) (values (list->vector (reverse found)) to (list->vector (reverse started)))]
              [else (loop to end (fx* lines 2) found started)])))))))

(define (lexer document)
  (unless (document? document)
    (assertion-violation 'dust:lexer "not a document" document))
  (let-values ([(lexemes stop states) (%lex-from document 0 start-state (document:length document))])
    lexemes))

(tables:set! syntax:lexers mode lexer)
(tables:set! syntax:resumers lexer
  (lambda (doc start state need) (%lex-from doc start (or state start-state) need)))
(tables:set! mode-icons:icons mode 'stardust)
