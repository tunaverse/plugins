(library (chez-scheme highlight)
  (export lex-document make-highlight find-sorted)
  (import (chezscheme) (document) (only (syntax-highlighting job) position-mapping) (chez-scheme lexer))

  (define (lex-document doc proc)
    (let ([text (document:text doc)])
      (let-values ([(start-of end-of) (position-mapping doc (string-length text))])
        (vector-for-each
          (lambda (t)
            (proc (lexeme-kind t) (start-of (lexeme-start t)) (end-of (lexeme-end t))
                  (lexeme-depth t) (lexeme-open-ended? t) (lexeme-mismatched? t)))
          (lex text)))))

  (define (after-colon head)
    (let loop ([i (fx- (string-length head) 1)])
      (cond
        [(fx< i 0) head]
        [(char=? (string-ref head i) #\:) (substring head (fx+ i 1) (string-length head))]
        [else (loop (fx- i 1))])))

  (define (definer? head)
    (let ([name (after-colon head)])
      (and (fx>= (string-length name) 6)
           (string=? (substring name 0 6) "define")
           name)))

  (define (type-definer? name)
    (member name '("define-record-type" "define-enumeration" "define-condition-type" "define-ftype")))

  (define (primitive-name? text)
    (let ([n (string-length text)])
      (and (fx>= n 3) (char=? (string-ref text 0) #\#)
           (or (char=? (string-ref text 1) #\%)
               (and (fx>= n 4) (memv (string-ref text 1) '(#\2 #\3)) (char=? (string-ref text 2) #\%))))))

  (define (prefix-context text context)
    (cond
      [(string=? text "'") (if (eq? context 'code) 'quoted context)]
      [(string=? text "`") (if (eq? context 'code) 'quasi context)]
      [(or (string=? text ",") (string=? text ",@")) (if (eq? context 'quasi) 'code context)]
      [else context]))

  (define (string-spans text start end open-ended? string-face escape-face shift)
    (let ([last (if open-ended? end (fx- end 1))])
      (let loop ([i (fx+ start 1)] [piece start] [acc '()])
        (define (escape-end i)
          (let ([j (fx+ i 1)])
            (cond
              [(fx>= j last) last]
              [(char=? (string-ref text j) #\x)
               (let hex ([k (fx+ j 1)])
                 (cond
                   [(fx>= k last) last]
                   [(char=? (string-ref text k) #\;) (fx+ k 1)]
                   [(char-whitespace? (string-ref text k)) k]
                   [else (hex (fx+ k 1))]))]
              [(char-whitespace? (string-ref text j))
               (let blank ([k j] [seen-newline? #f])
                 (cond
                   [(fx>= k last) last]
                   [(char=? (string-ref text k) #\newline) (if seen-newline? k (blank (fx+ k 1) #t))]
                   [(char-whitespace? (string-ref text k)) (blank (fx+ k 1) seen-newline?)]
                   [else k]))]
              [(char<=? #\0 (string-ref text j) #\7)
               (let octal ([k j] [count 0])
                 (if (and (fx< k last) (fx< count 3) (char<=? #\0 (string-ref text k) #\7))
                     (octal (fx+ k 1) (fx+ count 1))
                     k))]
              [else (fx+ j 1)])))
        (cond
          [(fx>= i last) (reverse (if (fx< piece end) (cons (list (fx- piece shift) (fx- end shift) string-face) acc) acc))]
          [(char=? (string-ref text i) #\\)
           (let ([e (escape-end i)])
             (loop e e (cons (list (fx- i shift) (fx- e shift) escape-face)
                             (if (fx< piece i) (cons (list (fx- piece shift) (fx- i shift) string-face) acc) acc))))]
          [else (loop (fx+ i 1) piece acc)]))))

  ;; Chez's read makes boxes, special vectors, the end-of-file object and
  ;; cycles from text, none of which a job may emit.
  (define (spec-datum? v)
    (let ([seen (make-eq-hashtable)])
      (let datum? ([v v])
        (or (symbol? v) (number? v)
            (let elements? ([p v])
              (cond
                [(null? p) #t]
                [(and (pair? p) (not (eq-hashtable-contains? seen p)))
                 (eq-hashtable-set! seen p #t)
                 (and (datum? (car p)) (elements? (cdr p)))]
                [else #f]))))))

  (define (clause-specs clause)
    (if (list? clause) (filter spec-datum? (cdr clause)) '()))

  ;; A scope lists its sources in the order that resolves a name. A
  ;; plugin's body imports the kernel's replaced names inside its first line's
  ;; libraries and outside its own imports, and a file that is no plugin's
  ;; or library's is evaluated in the REPL's environment, as a
  ;; configuration is, which is the only file with use-plugin lines.
  (define (scope-of items)
    (let* ([first-line (and (pair? items) (eq? (caar items) 'line) (cdar items))]
           [line-libraries (assoc first-line '(("#!tuna" (tuna replaced) (chezscheme) (tuna))
                                               ("#!kernel" (kernel replaced) (chezscheme) (kernel))))]
           [module-file? (and line-libraries (assq 'plugin items) #t)]
           [line-specs (if module-file? (cdr line-libraries) '())])
      (let loop ([items items] [specs '()] [own #f] [library? module-file?] [configuration? (and line-libraries (not module-file?))])
        (if (null? items)
            (list (append (reverse specs) (if (and library? (not configuration?)) line-specs '(repl)))
                  own module-file?)
            (let ([item (car items)])
              (case (car item)
                [(import) (loop (cdr items) (append (reverse (cdr item)) specs) own library? configuration?)]
                [(use-plugin) (loop (cdr items) (if (cdr item) (cons (list (cdr item)) specs) specs) own library? #t)]
                [(library) (loop (cdr items) (append (reverse (cadr item)) specs) (caddr item) #t configuration?)]
                [else (loop (cdr items) specs own library? configuration?)]))))))

  (define (find-sorted v spelling word)
    (let loop ([low 0] [high (vector-length v)])
      (and (fx< low high)
           (let* ([mid (fxsrl (fx+ low high) 1)] [element (vector-ref v mid)] [s (spelling element)])
             (cond
               [(string=? word s) element]
               [(string<? word s) (loop low mid)]
               [else (loop (fx+ mid 1) high)])))))

  (define (pair-spelling pair) (symbol->string (car pair)))

  (define (text-length doc)
    (document:offset doc (document:length doc) (document:unit characters)))

  ;; A list's waiting? holds its chunk open until what the list gives the
  ;; outline or the scope is known, so a definition starts and is named
  ;; in one chunk and a source is read whole; its positions, start, name
  ;; and name-start, are then never needed past a chunk's end.
  (define-record-type frame
    (sealed #t)
    (fields context (mutable count) (mutable head) role (mutable formals?)
            place (mutable kind) (mutable scope) (mutable container?) (mutable entry?)
            (mutable specs) (mutable library-name) (mutable waiting?)
            start (mutable name) (mutable name-start) (mutable procedure?)))

  (define (new-frame context role place start)
    (make-frame context 0 #f role #f place #f #f #f #f #f #f (and place #t) start #f #f 'unknown))

  ;; What a frame keeps past a chunk's end. No role depends on a count
  ;; past three, so counts stop at four, and a chunk end never falls
  ;; while a frame waits, so its positions are not kept.
  (define (frame-key f)
    (let ([count (fxmin 4 (frame-count f))])
      (vector (frame-context f) count (and (fx< count 4) (frame-head f)) (frame-role f)
              (and (fx< count 4) (frame-formals? f)) (frame-place f) (frame-kind f) (frame-scope f)
              (frame-container? f) (frame-entry? f) (frame-specs f) (frame-library-name f))))

  (define (key-frame v)
    (make-frame (vector-ref v 0) (vector-ref v 1) (vector-ref v 2) (vector-ref v 3) (vector-ref v 4)
      (vector-ref v 5) (vector-ref v 6) (vector-ref v 7) (vector-ref v 8) (vector-ref v 9)
      (vector-ref v 10) (vector-ref v 11) #f #f #f #f 'unknown))

  ;; Text after two places in equal states reads the same, so reading
  ;; after an edit stops at the first old chunk start whose state it
  ;; reaches again.
  (define-record-type state
    (sealed #t)
    (fields r6rs? shapes frames))

  (define start-state
    (make-state #f '() (list (frame-key (new-frame 'code #f #f #f)))))

  (define (state=? a b)
    (and (eq? (state-r6rs? a) (state-r6rs? b))
         (equal? (state-shapes a) (state-shapes b))
         (equal? (state-frames a) (state-frames b))))

  ;; A chunk is a run of lines; its spans, definitions and sources are
  ;; kept at offsets from its start, so an edit before it leaves them as
  ;; they are. definitions holds (entry start head name name-start
  ;; procedure?) where a definition starts and (end position) where one
  ;; that started ends.
  (define-record-type chunk
    (sealed #t)
    (fields length state faces brackets definitions scope))

  ;; Chunks end at the first line start this far past their own start
  ;; where they may, about Emacs's jit-lock-chunk-size, so an edit is read
  ;; again with about this much text around it.
  (define chunk-size 1500)

  (define (directive-r6rs text t r6rs?)
    (let ([d (substring text (lexeme-start t) (lexeme-end t))])
      (cond [(string=? d "#!r6rs") #t] [(string=? d "#!chezscheme") #f] [else r6rs?])))

  (define (shape-of text t)
    (if (char=? (string-ref text (fx- (lexeme-end t) 1)) #\[) 'bracket 'paren))

  (define (text-datum text start end)
    (guard (c [(or (lexical-violation? c) (i/o-error? c)) #f])
      (let ([d (read (open-string-input-port (substring text start end)))])
        (and (pair? d) (list? d) d))))

  ;; Lexes the text from offset start, where a chunk starts in state, a
  ;; window at a time, and cuts it into chunks until (synced position
  ;; state-of) gives a true value at a chunk's end, state-of giving the
  ;; state there. A chunk ends only at a line start no lexeme spans, with
  ;; no prefix waiting for its datum, no string waiting to be told a
  ;; documentation string, and no frame waiting. A window short of the
  ;; text's end may cut a lexeme, so only chunks that end inside it are
  ;; kept.
  (define (read-chunks doc n start-of end-of start state size synced faces names heads)
    (define (face role) (cdr (assq role faces)))
    (define (definer-head? head)
      (or (definer? head) (member head heads) (member (after-colon head) heads)))
    (let window ([start start] [state state] [size size] [acc '()])
      (let* ([to (fxmin n (fx+ start size))]
             [whole? (fx= to n)]
             [text (if (fx< start to) (document:text doc (start-of start) (end-of to)) "")]
             [length (string-length text)]
             [lexemes (lex-text text start (state-r6rs? state) (state-shapes state))]
             [m (vector-length lexemes)]
             [frames (map key-frame (state-frames state))]
             [r6rs? (state-r6rs? state)] [shapes (state-shapes state)]
             [pending #f] [doc #f] [held '()]
             [base 0] [base-state state] [spans '()] [brackets '()] [entries '()] [items '()])
        (define (add! start end role)
          (let ([span (list (fx- start base) (fx- end base) (face role))])
            (if doc (set! held (cons span held)) (set! spans (cons span spans)))))
        (define (add-string! t)
          (for-each (lambda (span) (set! spans (cons span spans)))
            (string-spans text (lexeme-start t) (lexeme-end t) (lexeme-open-ended? t) (face 'string) (face 'escape) base)))
        ;; Whether a string third in a definition is its documentation
        ;; depends on what follows it, so its spans and those of the
        ;; comments after it wait for the next element.
        (define (settle-doc! followed?)
          (when doc
            (let ([t doc])
              (set! doc #f)
              (if followed? (add! (lexeme-start t) (lexeme-end t) 'documentation) (add-string! t))
              (set! spans (append held spans))
              (set! held '()))))
        (define (entry! f head name name-start procedure?)
          (frame-entry?-set! f #t)
          (set! entries (cons (list 'entry (fx- (frame-start f) base) head name (fx- name-start base) procedure?) entries)))
        (define (definer-done! f)
          (entry! f (frame-head f) (frame-name f) (frame-name-start f) (eq? (frame-procedure? f) #t))
          (frame-waiting?-set! f (and (frame-scope f) #t)))
        (define (drop-kind! f)
          (frame-kind-set! f #f)
          (frame-waiting?-set! f (and (frame-scope f) #t)))
        (define (definer-waiting? f)
          (and (eq? (frame-kind f) 'definer) (not (frame-entry? f)) (frame-waiting? f)))
        (define (definer-of frames)
          (find (lambda (f) (eq? (frame-kind f) 'definer)) frames))
        (define (named! owner word start)
          (cond
            [(not word) (drop-kind! owner)]
            [else
             (frame-name-set! owner word)
             (frame-name-start-set! owner start)
             (unless (eq? (frame-procedure? owner) 'unknown) (definer-done! owner))]))
        (define (outline! f index kind word start child)
          (case (frame-place f)
            [(top body)
             (when (fx= index 0)
               (cond
                 [(not word) (drop-kind! f)]
                 [(and (eq? (frame-place f) 'top) (member word '("library" "module")))
                  (frame-kind-set! f (string->symbol word))]
                 [else
                  (let ([parent (and (eq? (frame-place f) 'body) (cadr frames))])
                    (cond
                      [(and (eq? (frame-place f) 'top) (member word '("import" "use-plugin" "plugin")))
                       (frame-scope-set! f (string->symbol word))]
                      [(and parent (eq? (frame-kind parent) 'library) (string=? word "import") (not (frame-specs parent)))
                       (frame-scope-set! f 'import-clause)]))
                  (if (definer-head? word) (frame-kind-set! f 'definer) (drop-kind! f))]))]
            [(seek)
             (when (fx= index 0)
               (frame-waiting?-set! f #f)
               (cond
                 [(eq? kind 'symbol) (named! (definer-of (cdr frames)) word start)]
                 [(not child) (named! (definer-of (cdr frames)) #f #f)]))]
            [(lambda)
             (when (fx= index 0)
               (frame-waiting?-set! f #f)
               (let ([owner (definer-of (cdr frames))])
                 (frame-procedure?-set! owner (and word (member word '("lambda" "case-lambda")) #t))
                 (definer-done! owner)))])
          (case (frame-kind f)
            [(definer)
             (cond
               [(and (fx= index 1) (eq? kind 'symbol))
                (frame-procedure?-set! f 'unknown)
                (named! f word start)]
               [(fx= index 1) (if child (frame-procedure?-set! f #t) (drop-kind! f))]
               [(and (fx= index 2) (definer-waiting? f) (frame-name f) (not child))
                (frame-procedure?-set! f #f)
                (definer-done! f)])]
            [(library)
             (when (and (fx= index 1) (not child))
               (frame-waiting?-set! f (and (frame-scope f) #t)))]
            [(module)
             (when (fx= index 1)
               (cond
                 [child (frame-container?-set! f #t)]
                 [(eq? kind 'symbol)
                  (frame-container?-set! f #t)
                  (entry! f "module" word start #f)]
                 [else (frame-kind-set! f #f)])
               (frame-waiting?-set! f #f))]))
        (define (place-in f index)
          (cond
            [(null? (cdr frames)) 'top]
            [(and (eq? (frame-place f) 'seek) (fx= index 0) (frame-waiting? f)) 'seek]
            [(definer-waiting? f)
             (cond
               [(fx= index 1) 'seek]
               [(and (fx= index 2) (frame-name f)) 'lambda]
               [else #f])]
            [(and (eq? (frame-kind f) 'library) (fx= index 1)) 'library-name]
            [(and (frame-container? f) (fx>= index 2)) 'body]
            [else #f]))
        (define (closed! f end)
          (case (frame-place f)
            [(seek) (when (frame-waiting? f) (named! (definer-of frames) #f #f))]
            [(lambda)
             (when (frame-waiting? f)
               (let ([owner (definer-of frames)])
                 (frame-procedure?-set! owner #f)
                 (definer-done! owner)))]
            [(library-name)
             (let ([parent (car frames)] [datum (text-datum text (frame-start f) end)])
               (frame-library-name-set! parent (and datum (spec-datum? datum) datum))
               (frame-container?-set! parent #t)
               (frame-waiting?-set! parent #f)
               (entry! parent "library" (substring text (frame-start f) end) (frame-start f) #f))])
          (when (and (definer-waiting? f) (frame-name f))
            (frame-procedure?-set! f #f)
            (definer-done! f))
          (when (frame-entry? f)
            (set! entries (cons (list 'end (fx- end base)) entries)))
          (let ([datum (and (frame-scope f) (text-datum text (frame-start f) end))])
            (when datum
              (case (frame-scope f)
                [(import) (set! items (cons (cons 'import (clause-specs datum)) items))]
                [(use-plugin)
                 (set! items (cons (cons 'use-plugin (and (pair? (cdr datum)) (symbol? (cadr datum)) (cadr datum))) items))]
                [(plugin)
                 (when (and (list? datum) (pair? (cdr datum)))
                   (if (null? (cddr datum))
                       (set! items (cons '(plugin) items))
                       (for-each
                         (lambda (form)
                           (when (and (pair? form) (eq? (car form) 'import))
                             (set! items (cons (cons 'import (clause-specs form)) items))))
                         (cddr datum))))]
                [(import-clause) (frame-specs-set! (car frames) (clause-specs datum))])))
          (when (eq? (frame-kind f) 'library)
            (set! items (cons (list 'library (or (frame-specs f) '()) (frame-library-name f)) items))))
        (define (cuttable?)
          (not (or pending doc (exists frame-waiting? frames))))
        (define (state-here)
          (make-state r6rs? shapes (map frame-key frames)))
        (define (cut! end)
          (set! acc (cons (make-chunk (fx- end base) base-state (list->vector (reverse spans)) (list->vector (reverse brackets))
                            (reverse entries) (reverse items))
                          acc))
          (set! spans '()) (set! brackets '()) (set! entries '()) (set! items '()))
        (define (line-start-in from to)
          (let loop ([k from])
            (cond
              [(fx>= k to) #f]
              [(char=? (string-ref text k) #\newline) (fx+ k 1)]
              [else (loop (fx+ k 1))])))
        (define (step! t)
          (let* ([start (lexeme-start t)] [end (lexeme-end t)] [kind (lexeme-kind t)]
                 [f (car frames)] [context (or pending (frame-context f))])
            (define (element!)
              (let ([index (frame-count f)])
                (frame-count-set! f (fx+ index 1))
                index))
            (unless (memq kind '(line-comment block-comment datum-comment directive))
              (settle-doc! (not (eq? kind 'close))))
            (case kind
              [(line-comment block-comment datum-comment) (add! start end 'comment)]
              [(directive)
               (add! start end 'directive)
               (set! r6rs? (directive-r6rs text t r6rs?))]
              [(prefix)
               (add! start end 'punctuation)
               (set! pending (prefix-context (substring text start end) context))]
              [(open)
               (let* ([index (element!)] [head (frame-head f)]
                      [role (cond
                              [(not (eq? context 'code)) #f]
                              [(and head (fx= index 1) (definer? head))
                               => (lambda (name)
                                    (frame-formals?-set! f #t)
                                    (if (type-definer? name) 'type-definition 'definition))]
                              [(and head (fx= index 1) (string=? head "library")) 'library-name]
                              [(and head (fx<= 2 index 3) (string=? head "library") (eq? (frame-role f) 'top-level-form))
                               'library-clause]
                              [(null? (cdr frames)) 'top-level-form]
                              [else #f])]
                      [child (new-frame context role (place-in f index) start)])
                 (set! shapes (cons (shape-of text t) shapes))
                 (set! pending #f)
                 (outline! f index 'open #f start child)
                 (set! frames (cons child frames)))]
              [(close)
               (unless (null? (cdr frames))
                 (set! frames (cdr frames))
                 (closed! f end))
               (unless (null? shapes) (set! shapes (cdr shapes)))
               (set! pending #f)]
              [(dot) (set! pending #f)]
              [(symbol)
               (let* ([index (element!)] [word (substring text start end)]
                      [role (symbol-role f index context word)])
                 (when (fx= index 0) (frame-head-set! f word))
                 (when role (add! start end role))
                 (set! pending #f)
                 (outline! f index 'symbol word start #f))]
              [(string)
               (let ([index (element!)])
                 (if (and (fx= index 2) (frame-formals? f) (eq? context 'code))
                     (set! doc t)
                     (add-string! t))
                 (set! pending #f)
                 (outline! f index 'string #f start #f))]
              [else
               (element!)
               (add! start end
                 (case kind
                   [(number) 'number]
                   [(boolean) 'boolean]
                   [(character) 'character]
                   [else (if (and (fx< (fx+ start 1) end) (char=? (string-ref text (fx+ start 1)) #\!))
                             'object
                             'punctuation)]))
               (set! pending #f)
               (outline! f (fx- (frame-count f) 1) kind #f start #f)])
            (when (memq kind '(open close))
              ;; An opening's lexeme holds its prefix, as #vu8( does, and
              ;; only the bracket is coloured.
              (set! brackets
                (cons (list (fx- end (fx+ base 1)) (fx- end base)
                            (list (cons 'bracket
                                        (cond
                                          [(lexeme-mismatched? t) 'mismatched]
                                          [(fx= (lexeme-depth t) 0) 'unmatched]
                                          [else (lexeme-depth t)]))))
                      brackets)))))
        (define (symbol-role frame index context word)
          (let ([head (frame-head frame)])
            (cond
              [(not (eq? context 'code)) 'quoted]
              [(and (eq? (frame-role frame) 'definition) (fx= index 0)) 'function]
              [(and (eq? (frame-role frame) 'type-definition) (fx= index 0)) 'type]
              [(and head (fx= index 1) (definer? head))
               => (lambda (name) (if (type-definer? name) 'type 'function))]
              [(and head (fx= index 1) (string=? head "let")) 'function]
              [(eq? (frame-role frame) 'library-name) 'module]
              ;; A library's and a program's own words: (rnrs) exports none
              ;; of them, so the names in scope may not hold them.
              [(and (fx= index 0) (eq? (frame-role frame) 'top-level-form) (member word '("library" "import"))) 'keyword]
              [(and (fx= index 0) (eq? (frame-role frame) 'library-clause) (member word '("export" "import"))) 'keyword]
              [(primitive-name? word) 'builtin]
              [(and names (find-sorted names pair-spelling word))
               => (lambda (pair) (if (eq? (cdr pair) 'syntax) 'keyword 'builtin))]
              [else #f])))
        (when (and (fx= start 0) (fx> m 0)
                   (fx= (lexeme-start (vector-ref lexemes 0)) 0)
                   (eq? (lexeme-kind (vector-ref lexemes 0)) 'directive))
          (set! items (list (cons 'line (substring text 0 (lexeme-end (vector-ref lexemes 0)))))))
        (let loop ([i 0] [after 0])
          (cond
            [(fx< i m)
             (let* ([t (vector-ref lexemes i)]
                    [p (let ([p (line-start-in (fxmax after base) (lexeme-start t))]) (and p (cuttable?) p))]
                    [found (and p (fx< base p) (synced (fx+ start p) state-here))])
               (cond
                 [found (cut! p) (values (reverse acc) found)]
                 [(and p (fx>= (fx- p base) chunk-size))
                  (cut! p)
                  (set! base p)
                  (set! base-state (state-here))
                  (step! t)
                  (loop (fx+ i 1) (lexeme-end t))]
                 [else (step! t) (loop (fx+ i 1) (lexeme-end t))]))]
            [whole?
             (settle-doc! #f)
             (when (fx< base length) (cut! length))
             (values (reverse acc) (synced n state-here))]
            [(fx= base 0) (window start state (fx* size 2) acc)]
            [else (window (fx+ start base) base-state size acc)])))))

  (define (chunk-starts chunks)
    (let* ([k (vector-length chunks)] [starts (make-fxvector (fx+ k 1) 0)])
      (do ([i 0 (fx+ i 1)]) ((fx= i k) starts)
        (fxvector-set! starts (fx+ i 1) (fx+ (fxvector-ref starts i) (chunk-length (vector-ref chunks i)))))))

  (define (index-at starts position)
    (let loop ([low 0] [high (fx- (fxvector-length starts) 1)])
      (if (fx>= low high)
          low
          (let ([mid (fxsrl (fx+ low high 1) 1)])
            (if (fx<= (fxvector-ref starts mid) position) (loop mid high) (loop low (fx- mid 1)))))))

  (define (edited-range edits)
    (let loop ([edits edits] [start #f] [end #f] [moved 0])
      (if (null? edits)
          (values start end moved)
          (let* ([e (caar edits)] [removed (cadar edits)] [by (fx- (caddar edits) removed)])
            (if start
                (loop (cdr edits) (fxmin start e) (fx+ (fxmax end (fx+ e removed)) by) (fx+ moved by))
                (loop (cdr edits) e (fx+ e removed by) by))))))

  (define (spans-from chunks base field)
    (let loop ([i 0] [base base] [acc '()])
      (if (fx= i (vector-length chunks))
          (list->vector (reverse acc))
          (let ([c (vector-ref chunks i)])
            (loop (fx+ i 1) (fx+ base (chunk-length c))
                  (fold-left (lambda (acc span) (cons (list (fx+ base (car span)) (fx+ base (cadr span)) (caddr span)) acc))
                             acc (vector->list (field c))))))))

  (define (data-of chunks start-of end-of n)
    (let ([open '()] [done '()])
      (define (finish! end)
        (let* ([v (car open)]
               [d (list (vector-ref v 0) (vector-ref v 1) (vector-ref v 2) (end-of end) (vector-ref v 3) (vector-ref v 4)
                        (reverse (vector-ref v 5)))])
          (set! open (cdr open))
          (if (null? open)
              (set! done (cons d done))
              (vector-set! (car open) 5 (cons d (vector-ref (car open) 5))))))
      (let loop ([i 0] [base 0] [items '()])
        (if (fx= i (vector-length chunks))
            (begin
              (let close () (unless (null? open) (finish! n) (close)))
              (list (scope-of (apply append (reverse items))) (reverse done)))
            (let ([c (vector-ref chunks i)])
              (for-each
                (lambda (e)
                  (if (eq? (car e) 'entry)
                      (let-values ([(start head name name-start procedure?) (apply values (cdr e))])
                        (set! open (cons (vector head name (start-of (fx+ base start)) (start-of (fx+ base name-start)) procedure? '())
                                         open)))
                      (finish! (fx+ base (cadr e)))))
                (chunk-definitions c))
              (loop (fx+ i 1) (fx+ base (chunk-length c)) (cons (chunk-scope c) items)))))))

  (define (make-highlight)
    (let ([given #f] [faces #f] [names #f] [chunks '#()])
      (lambda (doc input edits)
        (let ([n (text-length doc)] [brackets? (cadr input)] [heads (cadddr input)])
          (let-values ([(start-of end-of) (position-mapping doc n)])
            (define (read start state size synced)
              (read-chunks doc n start-of end-of start state size synced faces names heads))
            (cond
              [(not (eq? input given))
               (set! given input)
               (set! faces (map (lambda (role) (cons (car role) (list (cons 'face (cdr role))))) (car input)))
               (set! names (caddr input))
               (let-values ([(new found) (read 0 start-state n (lambda (position state-of) #f))])
                 (set! chunks (list->vector new)))
               (values (list (spans-from chunks 0 chunk-faces) (if brackets? (spans-from chunks 0 chunk-brackets) '#()))
                       (data-of chunks start-of end-of n))]
              [(null? edits)
               (values (list (list 0 0 '#()) (list 0 0 '#())) (data-of chunks start-of end-of n))]
              [else
               (let*-values ([(start end moved) (edited-range edits)]
                             [(starts) (chunk-starts chunks)]
                             [(k) (vector-length chunks)]
                             [(old-n) (fx- n moved)]
                             [(r) (if (fx= start 0) 0 (index-at starts (fx- start 1)))]
                             [(r) (fxmin r (fxmax 0 (fx- k 1)))]
                             [(from) (if (fx= k 0) 0 (fxvector-ref starts r))]
                             [(hint) (fx+ (fxvector-ref starts (fxmin k (fx+ (index-at starts (fx- end moved)) 1))) moved)]
                             [(new j) (read from (if (fx< r k) (chunk-state (vector-ref chunks r)) start-state)
                                        (fxmax 4096 (fx+ (fx- hint from) 256))
                                        (lambda (position state-of)
                                          (and (fx>= position end)
                                               (let* ([old (fx- position moved)] [j (index-at starts old)])
                                                 (cond
                                                   [(fx= old old-n) k]
                                                   ;; The first chunk was read at the text's start,
                                                   ;; where a #! line means more than
                                                   ;; elsewhere, so it is never kept at another place.
                                                   [(and (fx< 0 j k) (fx= (fxvector-ref starts j) old)
                                                         (state=? (state-of) (chunk-state (vector-ref chunks j))))
                                                    j]
                                                   [else #f])))))]
                             [(new) (list->vector new)]
                             [(to) (fold-left (lambda (to c) (fx+ to (chunk-length c))) from (vector->list new))])
                 (set! chunks (vector-append (vector-copy chunks 0 r) new (vector-copy chunks j (fx- k j))))
                 (values (list (list from to (spans-from new from chunk-faces))
                               (list from to (if brackets? (spans-from new from chunk-brackets) '#())))
                         (data-of chunks start-of end-of n)))])))))))
