#!tuna
(plugin (database names))
(import (buffers) (document) (views) (layout) (commands) (hooks) (tables) (keys) (completion) (docs-at-point) (jump-history) (modes) (sql) (ask) (xref)
        (only (sql statements) statement-start statement-end statement-terminated?)
        (only (sql scanner) scan-tokens token-type token-start token-end token-text token-closed? significant-token?)
        (only (sql completion) make-catalogue completions object-at column-reference candidate-text candidate-kind candidate-note candidate-object candidate-type)
        (database shown) (database driver) (database catalogue) (database connections) (database session) (database connecting) (database grid) (database going) (database structure) (database editor))

(define %self (current-owner))

;; What is known of a connection's names, by its subject: a catalogue, or
;; loading. A transaction that made something sees more than others do, so
;; its editor has one of its own while it is open.
(define %catalogues (make-hashtable equal-hash equal?))
(define %own (make-weak-eq-hashtable))
;; Of the relations described so far, by subject, schema and name.
(define %described (make-hashtable equal-hash equal?))

(define (catalogue e)
  (or (eq-hashtable-ref %own e #f)
      (let ([found (hashtable-ref %catalogues (database/editor:editor-subject e) #f)]) (and (not (eq? found 'loading)) found))))

(define (%load! subject)
  (let ([c (database/connecting:open-of subject)] [had (hashtable-ref %catalogues subject #f)])
    (when (and c (not (eq? had 'loading)))
      ;; What cut it off may be over, as the buffer's own session shows.
      (database/session:reopen! (database/connections:lookups c))
      (unless had (hashtable-set! %catalogues subject 'loading))
      (call-as-owner %self
        (lambda ()
          (database/session:start! (database/connections:lookups c) 'names
            (lambda (link tell) (apply make-catalogue (read-completion link)))
            (lambda (how detail)
              (vector-for-each (lambda (key) (when (equal? subject (car key)) (hashtable-delete! %described key))) (hashtable-keys %described))
              (cond
                [(eq? how 'returned) (hashtable-set! %catalogues subject (car detail))]
                [(eq? 'loading (hashtable-ref %catalogues subject #f)) (hashtable-delete! %catalogues subject)]))))))))

;; For what others changed.
(define (reload!) (vector-for-each %load! (hashtable-keys %catalogues)))

;; After the user's own CREATE, ALTER or DROP. In a transaction only its
;; own session sees that.
(define (note-defined! e)
  (let ([s (database/editor:session e)])
    (if (and (eq? 'open (database/editor:transaction e)) s)
        (call-as-owner %self
          (lambda ()
            (database/session:start! s 'names
              (lambda (link tell) (and (eq? 'open (link-transaction link)) (link-apart link (lambda () (apply make-catalogue (read-completion link))))))
              (lambda (how detail) (when (and (eq? how 'returned) (car detail) (database/editor:transaction e)) (eq-hashtable-set! %own e (car detail))))
              void
              (database/editor:link e))))
        (begin
          (eq-hashtable-delete! %own e)
          (%load! (database/editor:editor-subject e))))))

(define (%follow-editor! e)
  (unless (database/editor:transaction e)
    (when (eq-hashtable-ref %own e #f) (eq-hashtable-delete! %own e) (%load! (database/editor:editor-subject e))))
  (%load-once! (database/editor:editor-subject e)))

;; Nothing connects for this, but once one of its sessions stands the
;; connection's names are read.
(define (%load-once! subject)
  (let ([c (database/connecting:open-of subject)])
    (when (and c (not (hashtable-ref %catalogues subject #f)) (exists (lambda (s) (memq (database/session:state s) '(ready busy))) (database/connections:sessions c))) (%load! subject))))

(define (%follow-session! s)
  (when (memq (database/session:state s) '(ready busy))
    (for-each (lambda (e) (%load-once! (database/editor:editor-subject e))) (database/editor:all))))

;;; Completion

(completion:define-category name-category "Names and words of SQL.")
(completion:define-category value-category "Values of an enumeration, in a string.")

(define %none (make-catalogue '() '() '() '() '()))

;; The statement a position is in or follows, as its text up to the
;; position or its end, whichever is later, and the position in that. After
;; a terminator there is a statement yet to be typed.
(define (%around b position)
  (let* ([s (sql:statement-at-position b position)] [index (sql:buffer-index b position)] [doc (buffers:document b)])
    (if (or (not s) (fx> (fx- (statement-end s) (statement-start s)) %longest-read) (fx> (statement-start s) index) (and (statement-terminated? s) (fx>= index (statement-end s))))
        (values "" 0)
        (values (document:text doc (sql:buffer-position b (statement-start s)) (sql:buffer-position b (fxmax index (statement-end s)))) (fx- index (statement-start s))))))

(define (%dialect b) (buffers:with-buffer b (sql:dialect)))

(define (%rank kind) (case kind [(join) 0] [(column) 1] [(alias cte) 2] [(table view) 3] [(schema) 5] [(function type) 6] [else 7]))

;; Whether keywords are typed in small letters here: by the word being
;; typed, and with none, by the first letter of the statement.
(define (%small-letters? text start at)
  (let loop ([i (if (fx< start at) start 0)])
    (and (fx< i (string-length text)) (let ([c (string-ref text i)]) (if (char-alphabetic? c) (char-lower-case? c) (loop (fx+ i 1)))))))

;; Longer than this a statement is data more than SQL, and to read it at
;; each key would be felt.
(define %longest-read 100000)

(define (%candidates cat text at dialect)
  (let*-values ([(start found) (completions cat text at dialect)] [(lower?) (values (%small-letters? text start at))] [(qualified?) (values (and (fx> start 0) (char=? #\. (string-ref text (fx- start 1)))))])
    (values start (list->vector (map (lambda (c) (vector (if (and lower? (eq? 'keyword (candidate-kind c))) (string-downcase (candidate-text c)) (candidate-text c)) c (cons cat qualified?))) (list-sort (lambda (a b) (fx< (%rank (candidate-kind a)) (%rank (candidate-kind b)))) found))))))

(define (find-region)
  (let* ([view (views:current)] [b (views:buffer view)] [e (database/editor:of b)])
    (and e
         (let-values ([(text at) (%around b (views:point view))])
           (let* ([cat (or (catalogue e) (begin (%load-when-asked! e) %none))])
             (or (%value-region e cat view text at (%dialect b))
                 (let-values ([(start found) (%candidates cat text at (%dialect b))])
                   (and (fx> (vector-length found) 0)
                        (completion:region (fx- (views:point view) (fx- at start)) (views:point view)
                          (list (completion:source (candidates found) (category name-category) (in-order)))
                          '(#\.))))))))))

(define (%value-region e cat view text at dialect)
  (let*-values ([(tokens) (values (filter significant-token? (scan-tokens text dialect)))]
                [(string) (values (find (lambda (t) (and (eq? 'string (token-type t)) (char=? #\' (string-ref text (token-start t))) (fx< (token-start t) at)
                                                         (or (fx< at (token-end t)) (not (token-closed? t)))))
                                    tokens))]
                [(column) (values (and string (%compared-column text (reverse (filter (lambda (t) (fx<= (token-end t) (token-start string))) tokens)))))])
    (and column
         (let-values ([(c start end) (object-at cat text (token-end column) dialect)])
           (and c (eq? 'column (candidate-kind c))
                (let* ([object (candidate-object c)] [r (%relation e (car object) (cadr object))] [index (and r (relation-column-index r (caddr object)))]
                       [labels (and index (field-labels (relation-column r index)))])
                  (and labels
                       (completion:region (fx- (views:point view) (fx- at (token-start string) 1)) (views:point view)
                         (list (completion:source
                                 (candidates
                                   (list->vector (map (lambda (label)
                                                        (let ([written (string-append (doubled-quotes label) (if (token-closed? string) "" "'"))])
                                                          (vector written written "value")))
                                                   labels)))
                                 (category value-category) (in-order)))
                         '()))))))))

(define (%compared-column text before)
  (define (is? t . texts) (and (member (string-downcase (token-text text t)) texts) #t))
  (define (name before) (and (pair? before) (memq (token-type (car before)) '(word quoted)) (car before)))
  (cond
    [(null? before) #f]
    [(is? (car before) "=" "<>" "!=") (name (cdr before))]
    [else
     (let skip ([before before])
       (cond
         [(null? before) #f]
         [(or (is? (car before) ",") (eq? 'string (token-type (car before)))) (skip (cdr before))]
         [(and (is? (car before) "(") (pair? (cdr before)) (is? (cadr before) "in"))
          (let ([rest (cddr before)]) (name (if (and (pair? rest) (is? (car rest) "not")) (cdr rest) rest)))]
         [else #f]))]))



;; Asked for by its key, completion may connect.
(define (%load-when-asked! e)
  (when (eq? (commands:this-command) completion:complete-at-point)
    (let ([subject (database/editor:editor-subject e)])
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (database/connecting:connect! subject) (%load! subject))))))))

(define (%annotator session)
  (lambda (c details)
    (let* ([cat (car details)] [object (candidate-object c)] [kind (candidate-kind c)])
      (define (shadow . texts) (map (lambda (text) (cons 'shadow text)) texts))
      (case kind
        [(column)
         (shadow (short-type (or (candidate-type c) ""))
           (cond [(and object (column-reference cat (car object) (cadr object) (caddr object))) => (lambda (to) (string-append "references " to))]
                 [(and object (not (cdr details))) (cadr object)]
                 [else ""]))]
        [(function) (shadow "function" (or (candidate-note c) ""))]
        [(alias) (shadow "alias" (or (candidate-note c) ""))]
        [(keyword) (shadow "" "")]
        [else (shadow (symbol->string kind) (or (candidate-note c) ""))]))))

;;; What a name is

(define (named-at e position)
  (let ([b (database/editor:editor-buffer e)] [cat (catalogue e)])
    (and cat
         (let-values ([(text at) (%around b position)])
           (let-values ([(c start end) (object-at cat text at (%dialect b))]) c)))))

(define (%relation e schema name)
  (let* ([subject (database/editor:editor-subject e)] [key (list subject schema name)])
    (or (hashtable-ref %described key #f)
        (let ([c (database/connecting:open-of subject)])
          (and c (not (eq? 'lost (database/connections:state c)))
               (let ([r (guard (x [(failure? x) #f]) (database/session:call (database/connections:lookups c) #f (lambda (link tell) (read-relation link schema name))))])
                 (when r (hashtable-set! %described key r))
                 r))))))

(define (%facts . parts) (let ([parts (filter values parts)]) (if (null? parts) "" (database/going:join-names parts))))

(define (describe e c)
  (let* ([object (candidate-object c)] [schema (car object)] [name (cadr object)] [shown (database/going:object-text schema name)])
    (case (candidate-kind c)
      [(column)
       (let* ([r (%relation e schema name)] [column (caddr object)] [index (and r (relation-column-index r column))] [f (and index (relation-column r index))] [to (column-reference (catalogue e) schema name column)])
         (string-append shown "." column "  "
           (%facts (if f (field-short-type f) (short-type (or (candidate-type c) ""))) (and f (not (field-nullable? f)) "not null") (and f (field-default f) (string-append "default " (one-line (field-default f)))) (and to (string-append "references " to)))
           (if (and f (field-comment f)) (string-append ". " (one-line (field-comment f))) "")))]
      [(function) (string-append shown (let ([arguments (candidate-note c)]) (if arguments (if (and (fx> (string-length arguments) 0) (char=? #\( (string-ref arguments 0))) arguments (string-append "(" arguments ")")) "")) "  function")]
      [else
       (let ([r (%relation e schema name)])
         (string-append shown "  " (%facts (if r (let ([kind (relation-kind r)]) (if (memq kind '(table partitioned-table)) "table" (symbol->string kind))) "table") (and r (relation-estimate r) (about-rows (relation-estimate r))))
           (if (and r (relation-comment r)) (string-append ". " (one-line (relation-comment r))) "")))])))

(define (%docs view)
  (let* ([e (database/editor:in view)] [c (and e (named-at e (views:point view)))])
    (and c (docs-at-point:make-doc (describe e c)))))

(define (%name-here who)
  (let ([e (or (database/editor:in (views:current)) (error who "This buffer has no connection. C-c C-i chooses one"))])
    (unless (catalogue e)
      (database/connecting:look-up! (database/editor:editor-subject e) #f (lambda (link tell) (void)))
      (error who (format "The names of ~a are being read" (database/editor:name e))))
    (values e (or (named-at e (views:point (views:current))) (error who "No table, column or function is named here")))))

(define (%leaving! go)
  (let* ([view (layout:selected-view)] [b (views:buffer view)] [at (views:point view)])
    (go)
    (jump-history:push! b at view)
    (let ([g (database/grid:in (layout:selected-view))]) (when g (database/going:note-arrival! g)))))

(define (%show-function! subject schema name)
  (let ([found (filter (lambda (o) (and (database/connecting:routine? o) (string=? schema (object-schema o)) (string=? name (object-name o)))) (database/connecting:look-up! subject #f (lambda (link tell) (read-every-object link))))])
    (when (null? found) (error 'database/names (format "~a has no page of its own" name)))
    (database/connecting:show-object! subject
      (if (null? (cdr found)) (car found) (ask:choice (format "Which ~a: " name) (map (lambda (o) (cons (string-append name "(" (or (object-arguments o) "") ")") o)) found))))))

(commands:define-command (go-to-name)
  "Goes to the rows of the table named at point, at the column named, or to the definition of the function."
  (let-values ([(e c) (%name-here 'database/names:go-to-name)])
    (let* ([object (candidate-object c)] [subject (database/editor:editor-subject e)])
      (%leaving!
        (lambda ()
          (if (eq? 'function (candidate-kind c))
              (%show-function! subject (car object) (cadr object))
              (let ([g (database/going:open-table! (car subject) (cdr subject) (car object) (cadr object))] [view (layout:selected-view)])
                (when (eq? 'column (candidate-kind c))
                  (database/going:read-now! g)
                  (let ([index (and (database/grid:relation g) (relation-column-index (database/grid:relation g) (caddr object)))])
                    (when (and index (database/going:shows? view g)) (database/going:go-to-column! g view index)))))))))))

(commands:define-command (show-structure)
  "Shows the structure of the table named at point, or whose column is."
  (let-values ([(e c) (%name-here 'database/names:show-structure)])
    (let* ([object (candidate-object c)] [subject (database/editor:editor-subject e)])
      (%leaving!
        (lambda ()
          (if (eq? 'function (candidate-kind c))
              (%show-function! subject (car object) (cadr object))
              (database/structure:show! (car subject) (cdr subject) (car object) (cadr object) #f (cadr object))))))))

(define (%set-up!) (hooks:add-local! completion:find-region find-region) (hooks:add-local! docs-at-point:sources %docs))

(tables:set! completion:annotators name-category %annotator)
(hooks:add! sql:mode-hook %set-up!)
(hooks:add! database/editor:changed %follow-editor!)
(hooks:add! database/session:changed %follow-session!)
(keys:remap! sql:keymap xref:find-definitions go-to-name)
(for-each (lambda (b) (when (memq sql:mode (modes:ancestry (modes:major-mode b))) (buffers:with-buffer b (%set-up!)))) (buffers:all))
