#!tuna
(plugin sql)
(import (languages) (modes) (prog) (hooks) (tables) (options) (commands) (keys) (buffers) (document) (views) (editing)
        (sexp) (syntax) (only (syntax-highlighting job) position-mapping) (outline) (faces)
        (sql lexer) (sql statements))

(tables:define-table keymap "Keys in SQL buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on sql:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "SQL")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar sql
  (git "https://github.com/derekstride/tree-sitter-sql" "2d088525f3f986108d969dab526a0d7129281e24"))

(languages:define-language "sql"
  (mode mode)
  (aliases "sqlite")
  (file-names "sql")
  (grammar sql)
  (line-comments ("--"))
  (block-comments ("/*" "*/"))
  (strings ("'" "'") ("\"" "\""))
  (brackets ("(" ")") ("[" "]"))
  (symbol-characters "_"))

(options:define-option dialect 'postgres (lambda (v) (and (memq v '(postgres sqlite)) #t))
  "The dialect of a buffer's SQL, postgres or sqlite, which splitting it into statements follows.")

(define (%check-buffer who buffer)
  (unless (buffers:buffer? buffer) (assertion-violation who "not a buffer" buffer)))

(define (buffer-text buffer)
  "Returns the text of buffer, the string (sql statements) and (sql completion) read."
  (%check-buffer 'sql:buffer-text buffer)
  (let ([doc (buffers:document buffer)])
    (document:text doc 0 (document:length doc))))

(define (buffer-position buffer index)
  "Returns the position in buffer of the character at index of its buffer-text, or of the text's end."
  ;; A file's text sits inside its root node, so a position counts more
  ;; than the characters before it.
  (%check-buffer 'sql:buffer-position buffer)
  (let ([doc (buffers:document buffer)] [characters (document:unit characters)])
    (if (fx< index (document:offset doc (document:length doc) characters))
        (fx- (document:position doc (fx+ index 1) characters) 1)
        (document:position doc index characters))))

(define (buffer-index buffer position)
  "Returns the index in buffer's buffer-text of position."
  (%check-buffer 'sql:buffer-index buffer)
  (document:offset (buffers:document buffer) position (document:unit characters)))

(define (%dialect-of buffer) (buffers:with-buffer buffer (dialect)))

(define-record-type %known (sealed #t) (fields reading dialect (mutable version)))
(define %known-buffers (make-weak-eq-hashtable))

(define (%follow-edit! buffer edit)
  (let ([k (eq-hashtable-ref %known-buffers buffer #f)])
    (when k
      (cond
        [(fx= (fx+ (%known-version k) 1) (buffers:edit-version edit))
         (reading-forget! (%known-reading k) (buffer-index buffer (buffers:edit-start edit)))
         (%known-version-set! k (buffers:edit-version edit))]
        [else (eq-hashtable-delete! %known-buffers buffer)]))))

(define (statement-at-position buffer position)
  "Returns the statement of buffer that position is in or belongs to, as (sql statements)'s statement-at does, its places indexes in buffer's buffer-text; or #f. Only what was not read since the last edit before it is read."
  (%check-buffer 'sql:statement-at-position buffer)
  (let* ([k (eq-hashtable-ref %known-buffers buffer #f)] [d (%dialect-of buffer)] [doc (buffers:document buffer)]
         [k (if (and k (eq? d (%known-dialect k)) (fx= (%known-version k) (buffers:version buffer))) k (make-%known (make-reading d) d (buffers:version buffer)))])
    (eq-hashtable-set! %known-buffers buffer k)
    (reading-statement-at (%known-reading k)
      (lambda (from to) (document:text doc (buffer-position buffer from) (buffer-position buffer to)))
      (document:offset doc (document:length doc) (document:unit characters))
      (buffer-index buffer position))))

(define (%move who n starts? message)
  (unless (and (integer? n) (exact? n))
    (assertion-violation who "not an exact integer" n))
  (let* ([view (views:command-view who)]
         [b (views:buffer view)]
         [positions (map (lambda (s) (buffer-position b (if starts? (statement-code-start s) (statement-end s))))
                         (split-statements (buffer-text b) (%dialect-of b)))])
    (editing:move-cursors! who view n
      (lambda (cursor doc lo hi)
        (let* ([point (views:cursor-point cursor)]
               [backward? (if starts? (> n 0) (< n 0))]
               [ahead (if backward?
                          (reverse (filter (lambda (p) (fx< p point)) positions))
                          (filter (lambda (p) (fx> p point)) positions))])
          (values (if (or (= n 0) (null? ahead))
                      point
                      (list-ref ahead (fx- (fxmin (abs n) (length ahead)) 1)))
                  #f)))
      message)))

(commands:define-command (beginning-of-statement [n (commands:prefix-number)])
  "Moves each cursor to the start of the Nth statement that starts before it; with a negative N, to the start of the -Nth that starts after it."
  (%move 'sql:beginning-of-statement n #t (lambda (n) (if (> n 0) "no previous statement" "no next statement"))))

(commands:define-command (end-of-statement [n (commands:prefix-number)])
  "Moves each cursor past the terminator of the Nth statement that ends after it; with a negative N, to the end of the -Nth that ends before it."
  (%move 'sql:end-of-statement n #f (lambda (n) (if (> n 0) "no next statement" "no previous statement"))))

(define (%outline-kind kind)
  (case kind
    [(procedure aggregate) 'function]
    [(domain) 'type]
    [(user) 'role]
    [else kind]))

(define (%outline-source buffer)
  (and (memq mode (modes:ancestry (modes:major-mode buffer)))
       (let ([sql-text (buffer-text buffer)] [sql-dialect (%dialect-of buffer)])
         (outline:make-outline buffer (buffers:version buffer)
           (fold-right
             (lambda (s entries)
               (let-values ([(kind name at) (created-object sql-text s sql-dialect)])
                 (if kind
                     (cons (outline:make-entry name (%outline-kind kind) (buffer-position buffer (statement-start s))
                             (buffer-position buffer (statement-end s)) (buffer-position buffer at))
                           entries)
                     entries)))
             '()
             (split-statements sql-text sql-dialect))))))

;; Lines are read in blocks that double, and a block that ends inside a
;; string or comment is read again with the lines after it.
(define (%lex-from doc from state need)
  (let* ([size (document:length doc)] [last-line (document:line doc size)])
    (let loop ([from from]
               [state state]
               [lines (fxmax 1 (fx+ 1 (fx- (document:line doc (fxmin need size)) (document:line doc from))))]
               [lexemes '()]
               [states '()])
      (let* ([text-from (or (state-open-start state) from)]
             [last-of (fx+ (document:line doc from) lines)]
             [to (if (fx> last-of last-line) size (document:line-start doc last-of))]
             [chunk (document:text doc text-from to)]
             [skip (if (fx= text-from from) 0 (string-length (document:text doc text-from from)))]
             [last? (fx= to size)]
             [found lexemes]
             [started states])
        (let-values ([(start-of end-of) (position-mapping (document:slice doc text-from to) (string-length chunk))])
          (let ([end (lex chunk state
                       (lambda (i) (fx+ text-from (start-of i)))
                       (lambda (i) (fx+ text-from (end-of i)))
                       last?
                       (lambda (class start end depth open-ended? mismatched?)
                         (set! found (cons (syntax:make-lexeme class start end depth
                                             (cond [open-ended? %open-ended] [mismatched? %mismatched] [else %no-marks]))
                                           found)))
                       (lambda (i state) (when (fx> i skip) (set! started (cons state started)))))])
            (cond
              [(not end) (loop from state (fx* lines 2) lexemes states)]
              [(or last? (fx>= to need)) (values (list->vector (reverse found)) to (list->vector (reverse started)))]
              [else (loop to end (fx* lines 2) found started)])))))))

(define %no-marks (syntax:lexeme-marks))
(define %open-ended (syntax:lexeme-marks open-ended))
(define %mismatched (syntax:lexeme-marks mismatched))

(define (%lexer document)
  (unless (document? document)
    (assertion-violation 'sql:lexer "not a document" document))
  (let-values ([(lexemes stop states) (%lex-from document 0 start-state (document:length document))])
    lexemes))

(keys:remap! keymap sexp:beginning-of-defun beginning-of-statement)
(keys:remap! keymap sexp:end-of-defun end-of-statement)

(for-each (lambda (k) (tables:set! outline:kinds (car k) (apply outline:make-kind (cdr k))))
  (list (list 'table "Tables" faces:type 'symbol-structure)
        (list 'view "Views" faces:type 'symbol-structure)
        (list 'index "Indexes" faces:variable.member 'symbol-field)
        (list 'trigger "Triggers" faces:function 'symbol-event)
        (list 'type "Types" faces:type 'symbol-enum)
        (list 'sequence "Sequences" faces:variable 'symbol-variable)
        (list 'schema "Schemas" faces:type 'symbol-namespace)
        (list 'extension "Extensions" faces:type 'symbol-package)
        (list 'rule "Rules" faces:function 'symbol-event)
        (list 'policy "Policies" faces:function 'symbol-event)
        (list 'database "Databases" faces:type 'symbol-namespace)
        (list 'role "Roles" faces:variable 'symbol-variable)
        (list 'server "Servers" faces:variable 'symbol-variable)
        (list 'publication "Publications" faces:variable 'symbol-variable)
        (list 'subscription "Subscriptions" faces:variable 'symbol-variable)))

(hooks:add! outline:sources %outline-source)
(hooks:add! buffers:after-edit %follow-edit!)

(tables:set! syntax:lexers mode %lexer)
(tables:set! syntax:resumers %lexer
  (lambda (doc start state need) (%lex-from doc start (or state start-state) need)))
