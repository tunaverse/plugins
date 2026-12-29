#!tuna
(plugin (database structure))
(import (buffers) (document) (views) (layout) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (undo) (files) (ask) (icons) (ui) (haml) (web) (kill-ring) (faces) (editing) (saved)
        (only (sql scanner) scan-tokens token-type token-start token-end token-word)
        (database shown) (database driver) (database catalogue) (database definitions) (database connections) (database session)
        (database table) (database grid) (database look) (database going))

(define %self (current-owner))

(tables:define-table keymap "Keys in the page about a table's structure.")
(hooks:define-hook mode-hook "Called in the page about a table's structure when its mode is set.")
(modes:define-major-mode mode (parent ui:section-mode) (lighter "Structure") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; details is what read-details gave, or for a function its definition, or
;; #f before it is here; problem is why it is not. what is table or an
;; object of another kind. A name of #f is the whole of a database, whose
;; page lists what it holds.
(define-record-type (%page %make-page page?)
  (sealed #t)
  (fields buffer definition-name database schema name object (mutable details) (mutable since) (mutable reading?) (mutable problem)))

(define %pages (make-ephemeron-eq-hashtable))
(define (of b) (and b (eq-hashtable-ref %pages b #f)))
(define (in view) (and view (of (views:buffer view))))
(define (page-definition-name p) (%page-definition-name p))
(define (page-database p) (%page-database p))
(define (page-schema p) (%page-schema p))
(define (page-name p) (%page-name p))
(define (page-object p) (%page-object p))

(define (%here who) (or (in (views:current)) (error who "Not in the page about a table's structure")))

(define (connection-name p) (if (%page-database p) (string-append (%page-definition-name p) "/" (%page-database p)) (%page-definition-name p)))

(hooks:define-hook connection-editors "Called with a definition; shows the form that changes it.")

(commands:define-command (edit-connection)
  "Shows the form of the connection this page is about."
  (let ([d (database/definitions:named (%page-definition-name (%here 'database/structure:edit-connection)))])
    (unless d (error 'database/structure:edit-connection "The connection is gone"))
    (connection-editors d)))

;;; What it is made of

(define (%draw-body node view) (haml (:div.database-page (views:draw-children view node))))
(define (%draw-text node view) (haml (:p (views:draw-children view node))))
(define (%draw-facts node view)
  (haml (:div.database-facts ([data-marked (document:node-attribute node 'marked #f)] [style "--database-fact-columns:" (document:node-attribute node 'tracks)]) (views:draw-children view node))))
(define (%draw-fact node view)
  (haml (:div.database-fact ([aria-current (let ([p (views:point view)]) (and (fx<= (document:node-start node) p) (fx< p (document:node-end node)) "true"))]
                             [class (and (document:node-attribute node 'head #f) "database-fact-head")]) (views:draw-children view node))))
(define (%draw-cell node view) (haml (:span ([data-align (document:node-attribute node 'align #f)] [class (document:node-attribute node 'class #f)]) (views:draw-children view node))))
(define (%draw-mark node view)
  (haml (:span.database-mark-key
          (case (document:node-attribute node 'of) [(key) (icons:icon 'key "key")] [(reference) (icons:icon 'arrow-small-right "references")] [else ""]))))
(define (%draw-code node view) (haml (:div.database-code (views:draw-children view node))))
(define (%draw-state node view)
  (let ([p (in view)])
    (cond
      [(not p) '()]
      [(%page-problem p)
       => (lambda (c)
            (apply database/look:notice (database/look:failure-text c) 'failed
              (append (map database/look:paragraph (database/look:failure-lines c)) (list (apply database/look:buttons (database/look:button refresh "Try again" "g" "Try again  g") (if (database/definitions:named (%page-definition-name p)) (list (database/look:button edit-connection "Edit the connection…" "@ e" "Edit the connection  @ e")) '()))))))]
      [(and (%page-reading? p) (not (%page-details p)) (database/look:waiting-long? (%page-since p))) (database/look:notice "Reading…" #f)]
      [else '()])))

(buffers:define-kind %body (content nodes) (draw %draw-body))
(buffers:define-kind %text (draw %draw-text))
(buffers:define-kind %facts (content nodes) (whole) (draw %draw-facts))
(buffers:define-kind %fact (draw %draw-fact))
(buffers:define-kind %cell (inline) (draw %draw-cell))
(buffers:define-kind %mark (content atom) (inline) (stops none) (draw %draw-mark))
(buffers:define-kind %code (draw %draw-code))
(buffers:define-kind %state (content atom) (stops none) (draw %draw-state))

(define (%fact-row key cells) (apply %fact (list (cons 'key key)) (append (let loop ([cells cells]) (if (null? (cdr cells)) cells (cons* (car cells) "\t" (loop (cdr cells))))) (list "\n"))))
(define (%plain text) (%cell '() text))
(define (%right text) (%cell '((align . "end")) text))
(define (%head . texts) (apply %fact '((key . head) (head . #t)) (let loop ([texts texts]) (let ([cell (if (pair? (car texts)) (%right (caar texts)) (%plain (car texts)))]) (if (null? (cdr texts)) (list cell "\n") (cons* cell "\t" (loop (cdr texts))))))))
(define (%tracks n) (list (cons 'tracks (format "repeat(~a, minmax(0, auto))" n)) (cons 'key 'facts)))

(define (%link schema name) (%table-link (list (cons 'schema schema) (cons 'name name)) (database/going:object-text schema name)))

(define (%section type title body) (apply ui:section (list (cons 'type type)) title body))
(define (%counted title n) (format "~a (~a)" title n))

(define (%part type title v rows)
  (cond
    [(failure? v) (list (%section type title (list (%text '((key . problem)) (failure-message v) "\n"))))]
    [(null? v) '()]
    [else (list (%section type (%counted title (length v)) (list (rows v))))]))

(define (%columns relation)
  (define keys (map key-part-index (or (relation-key relation) '())))
  (define (reference f) (find (lambda (k) (member (field-name f) (foreign-key-columns k))) (relation-foreign-keys relation)))
  (define (default-text f)
    (case (field-generated f)
      [(always) "generated always as identity"] [(by-default) "generated by default as identity"]
      [(stored virtual) (string-append "generated as " (or (field-default f) ""))]
      [else (or (field-default f) "")]))
  (let* ([fields (vector->list (relation-columns relation))] [comments? (exists field-comment fields)])
    (%section 'columns (%counted "Columns" (length fields))
      (list
        (apply %facts (cons '(marked . #t) (%tracks (if comments? 5 4)))
          (apply %head "Name" "Type" "" "Default" (if comments? '("Comment") '()))
          (map (lambda (f i)
                 (%fact-row (field-name f)
                   (cons* (%cell '() (%mark (list (cons 'of (cond [(memv i keys) 'key] [(reference f) 'reference] [else #f])))) (field-name f))
                         (%plain (or (field-type f) "")) (%plain (if (and (field-nullable? f) (not (memv i keys))) "nullable" "not null")) (%plain (default-text f)) (if comments? (list (%plain (one-line (or (field-comment f) "")))) '()))))
               fields (iota (length fields))))))))

(define (%constraints v relation)
  (define (reference c) (and (relation? relation) (constraint-name c) (find (lambda (k) (equal? (constraint-name c) (foreign-key-name k))) (relation-foreign-keys relation))))
  (define (words columns) (string-append "(" (database/going:join-names columns) ")"))
  (%part 'constraints "Keys and constraints" (if (failure? v) v (remp (lambda (c) (eq? 'not-null (constraint-kind c))) v))
    (lambda (v)
      (apply %facts (%tracks 2)
        (map (lambda (c i)
               (let ([k (reference c)])
                 (%fact-row (cons i (constraint-name c))
                   (list (%plain (or (constraint-name c) (case (constraint-kind c) [(primary-key) "primary key"] [(foreign-key) "foreign key"] [else (symbol->string (constraint-kind c))])))
                         (if k
                             (%cell '() (string-append (words (foreign-key-columns k)) " references ") (%link (foreign-key-other-schema k) (foreign-key-other-table k))
                               (string-append " " (words (foreign-key-other-columns k)) (%action-text "delete" (foreign-key-on-delete k)) (%action-text "update" (foreign-key-on-update k))))
                             (%cell (if (eq? 'check (constraint-kind c)) '((class . "database-code")) '())
                               (string-append (one-line (or (constraint-definition c) "")) (if (constraint-validated? c) "" ", not validated"))))))))
             v (iota (length v)))))))

(define (%action-text what action) (if (or (not action) (string=? action "no action")) "" (format ", on ~a ~a" what action)))

(define (%referrers v)
  (%part 'referrers "Referenced by" v
    (lambda (v)
      (apply %facts (%tracks 2)
        (map (lambda (k i)
               (%fact-row (list i (foreign-key-schema k) (foreign-key-table k) (foreign-key-columns k))
                 (list (%link (foreign-key-schema k) (foreign-key-table k))
                       (%plain (string-append "(" (database/going:join-names (foreign-key-columns k)) ")" (%action-text "delete" (foreign-key-on-delete k)))))))
             v (iota (length v)))))))

(define (%index-on x)
  (let* ([text (or (index-definition x) "")] [n (string-length text)]
         [open (let loop ([i 0]) (cond [(fx= i n) #f] [(char=? #\( (string-ref text i)) i] [else (loop (fx+ i 1))]))]
         [close (and open
                     (let loop ([i open] [depth 0])
                       (cond [(fx= i n) #f] [(char=? #\( (string-ref text i)) (loop (fx+ i 1) (fx+ depth 1))]
                             [(char=? #\) (string-ref text i)) (if (fx= depth 1) i (loop (fx+ i 1) (fx- depth 1)))] [else (loop (fx+ i 1) depth)])))])
    (string-append (if close (string-append (substring text (fx+ open 1) close) (let ([rest (substring text (fx+ close 1) n)]) (if (string=? rest "") "" rest))) (one-line text))
      (cond [(index-primary? x) ", primary key"] [(index-unique? x) ", unique"] [else ""])
      (if (member (index-method x) '(#f "btree")) "" (string-append ", " (index-method x))) (if (index-valid? x) "" ", not valid"))))

(define (%indexes v)
  (%part 'indexes "Indexes" v
    (lambda (v)
      (let ([sizes? (exists index-size v)])
        (apply %facts (%tracks (if sizes? 4 2))
          (if sizes? (%head "Name" "On" '("Size") '("Scans")) (%head "Name" "On"))
          (map (lambda (x)
                 (%fact-row (index-name x)
                   (append (list (%plain (index-name x)) (%plain (%index-on x)))
                     (if sizes? (list (%right (if (index-size x) (size-text (index-size x)) "")) (%right (if (index-scans x) (grouped (index-scans x)) ""))) '()))))
               v))))))

(define (%triggers v)
  (%part 'database-triggers "Triggers" v
    (lambda (v)
      (apply %facts (%tracks 2)
        (map (lambda (x) (%fact-row (trigger-name x) (list (%plain (trigger-name x)) (%cell '((class . "database-code")) (string-append (one-line (trigger-definition x)) (if (trigger-enabled? x) "" ", switched off")))))) v)))))

(define (%code-datum text) (%code '((key . code)) (if (and (fx> (string-length text) 0) (char=? #\newline (string-ref text (fx- (string-length text) 1)))) text (string-append text "\n"))))

(define (%definition v)
  (cond
    [(failure? v) (list (%section 'definition "Definition" (list (%text '((key . problem)) (failure-message v) "\n"))))]
    [(not v) '()]
    [else (list (%section 'definition "Definition" (list (%code-datum v))))]))

(define (%part-of p name) (cond [(and (%page-name p) (list? (%page-details p)) (assq name (%page-details p))) => cdr] [else #f]))

(define (%datums p)
  (let ([details (%page-details p)] [state (%state '((key . state)))])
    (cond
      [(not details) (list state)]
      [(string? details) (cons state (list (%code-datum details)))]
      [(not (%page-name p)) (cons state (%object-sections details))]
      [else
       (let ([relation (%part-of p 'relation)])
         (append (list state)
           (if (and (relation? relation) (relation-comment relation)) (list (%text '((key . comment)) (one-line (relation-comment relation)) "\n")) '())
           (if (relation? relation) (list (%columns relation)) (list (%section 'columns "Columns" (list (%text '((key . problem)) (failure-message relation) "\n")))))
           (%constraints (%part-of p 'constraints) relation) (%referrers (%part-of p 'referrers)) (%indexes (%part-of p 'indexes)) (%triggers (%part-of p 'triggers))
           (%definition (%part-of p 'definition))))])))

(define (%object-sections objects)
  (define (of . kinds) (filter (lambda (o) (memq (object-kind o) kinds)) objects))
  (define (list-of type title objects)
    (if (null? objects)
        '()
        (list (%section type (%counted title (length objects))
                (list
                  (apply %facts (%tracks 2)
                    (map (lambda (o) (%fact-row (list (object-schema o) (object-name o))
                                       (list (%link (object-schema o) (object-name o)) (%right (if (object-estimate o) (about-rows (object-estimate o)) "")))))
                         objects)))))))
  (let ([sections (append (list-of 'tables "Tables" (of 'table 'partitioned-table 'virtual-table 'foreign-table)) (list-of 'views "Views" (of 'view 'materialized-view)))])
    (if (null? sections) (list (%text '((key . none)) "It holds no table.\n")) sections)))

;; A cursor on the message in place of the page would frame it.
(define (%write! p)
  (buffers:with-buffer (%page-buffer p) (options:set-local! views:cursor-visible (not (%page-problem p))))
  (buffers:reconcile! (%page-buffer p) (document:token (buffers:document (%page-buffer p)) 0) (%datums p)))

;;; Reading

(define (%read! p)
  (%page-reading?-set! p #t)
  (%page-since-set! p (current-time 'time-utc))
  (%page-problem-set! p #f)
  (database/look:tick-while! (lambda () (%page-reading? p)))
  (guard (c [#t (%page-reading?-set! p #f)
                (let ([c (if (cancelled? c) (cancelled-reason c) c)]) (when (condition? c) (%page-problem-set! p c)))
                (%write! p)
                (raise c)])
    (let* ([d (or (database/definitions:named (%page-definition-name p)) (error 'database (format "There is no connection ~a any more" (%page-definition-name p))))]
           [c (database/connections:open d (%page-database p))] [schema (%page-schema p)] [name (%page-name p)] [object (%page-object p)])
      (when (eq? 'lost (database/connections:state c)) (database/connections:reopen! c))
      (let ([details (database/session:call (database/connections:lookups c) p
                       (lambda (link tell)
                         (cond
                           [object (or (read-routine-definition link object) "It has no source to show")]
                           [name (read-details link schema name)]
                           [else (read-every-object link)])))])
        (%page-details-set! p details)
        (%page-reading?-set! p #f)
        (when (buffers:live? (%page-buffer p)) (%write! p))))))

(define (about-text p)
  (let ([relation (%part-of p 'relation)] [sizes (%part-of p 'sizes)])
    (let ([parts (filter values
                   (list (and (relation? relation) (relation-estimate relation) (about-rows (relation-estimate relation)))
                         ;; A view has none.
                         (and (sizes? sizes) (sizes-table sizes) (> (sizes-table sizes) 0)
                              (string-append (size-text (sizes-table sizes)) (if (and (sizes-indexes sizes) (> (sizes-indexes sizes) 0)) (format " and ~a of indexes" (size-text (sizes-indexes sizes))) "")))))])
      (if (null? parts) "" (database/going:join-names parts)))))

;; What names each page, kept so that it is there again after a restart;
;; nothing is read until a view draws it.
(define (%page-key p) (list (%page-definition-name p) (%page-database p) (%page-schema p) (%page-name p) (%page-object p)))

(saved:define-saved open-pages '()
  (lambda (v)
    (define (text-or-none? x) (or (not x) (string? x)))
    (and (list? v)
         (for-all (lambda (k) (and (list? k) (= (length k) 5) (string? (car k)) (text-or-none? (cadr k)) (string? (caddr k)) (text-or-none? (cadddr k))
                                   (let ([object (list-ref k 4)]) (or (text-or-none? object) (integer? object)))))
                  v))))

(define (%keep-open!) (saved:set! open-pages (map %page-key (filter values (map of (buffers:all))))))
(define (%forget-killed b) (when (of b) (%keep-open!)))

(define (%read-when-drawn view b)
  (let ([p (of b)])
    (when (and p (not (%page-details p)) (not (%page-reading? p)) (not (%page-problem p)) (memq view (views:showing b)))
      (%page-reading?-set! p #t)
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (guard (c [#t (void)]) (restore (lambda () (%read! p)))))))))))

(define (page-buffer definition-name database schema name object shown-name)
  (let* ([connection (if database (string-append definition-name "/" database) definition-name)]
         [title (if name (format "~a:~a structure" connection (database/going:object-text schema shown-name)) connection)]
         [b (or (find (lambda (b) (let ([p (of b)]) (and p (equal? (list definition-name database schema name object) (%page-key p))))) (buffers:all))
                (call-as-owner %self
                  (lambda ()
                    (let ([b (buffers:make (buffers:free-name title) (%body '()))])
                      (buffers:set-silent! b #t)
                      (eq-hashtable-set! %pages b (%make-page b definition-name database schema name object #f (current-time 'time-utc) #f #f))
                      (modes:set-major-mode mode b)
                      (buffers:with-buffer b (options:set-local! files:offer-save? #f undo:limit 0 buffers:revert-function refresh))
                      (buffers:set-read-only! b #t)
                      (%write! (of b))
                      (%keep-open!)
                      b))))])
    b))

(define (forget-connection! definition-name)
  (database/going:forget-tables! definition-name)
  (for-each (lambda (b) (let ([p (of b)]) (when (and p (string=? definition-name (%page-definition-name p))) (buffers:kill! b)))) (buffers:all)))

(define (show! . page) (layout:switch-to-buffer (apply page-buffer page)))

(commands:define-command (show)
  "Shows the structure of the table whose rows are here: its columns, keys, indexes and definition."
  (let ([t (database/grid:grid-table (database/grid:here 'database/structure:show))])
    (show! (database/table:definition-name t) (database/table:database t) (database/table:schema t) (database/table:name t) #f (database/table:name t))))

(commands:define-command (refresh)
  "Reads the structure again, connecting again when the connection is lost."
  (let ([p (%here 'database/structure:refresh)])
    (%read! p)
    (ask:message (string-append "Refreshed " (or (%page-name p) (connection-name p))))))

(commands:define-command (show-rows)
  "Shows the rows of the table whose structure is here."
  (let ([p (%here 'database/structure:show-rows)])
    (when (or (%page-object p) (not (%page-name p))) (error 'database/structure:show-rows "No one table's structure is here"))
    (database/going:open-table! (%page-definition-name p) (%page-database p) (%page-schema p) (%page-name p))))

(commands:define-command (copy-definition)
  "Copies the statement that makes what is shown here."
  (let* ([p (%here 'database/structure:copy-definition)] [text (if (string? (%page-details p)) (%page-details p) (%part-of p 'definition))])
    (unless (string? text) (error 'database/structure:copy-definition "There is no definition to copy"))
    (kill-ring:push! (list text))
    (ask:message (string-append "Copied the definition of " (%page-name p)))))

(define (%link-in-line view)
  (let* ([doc (buffers:document (views:buffer view))] [line (document:line doc (views:point view))] [start (document:line-start doc line)] [end (if (fx= line (document:line doc (document:length doc))) (document:length doc) (document:line-start doc (fx+ line 1)))] [found #f])
    (let walk ([node (document:token doc 0)])
      (document:for-each-child node start end
        (lambda (child at)
          (when (and (document:node? child) (not (document:atom? child)))
            (if (and (document:node-attribute child 'schema #f) (fx>= (document:node-start child) start)) (set! found (or found child)) (walk child))))))
    found))

(commands:define-command (open-here)
  "Shows the rows of the table named in the line at point; where none is, those of the table whose structure is here."
  (let* ([p (%here 'database/structure:open-here)] [link (and (not (%page-name p)) (%link-in-line (views:current)))])
    (cond
      [link (database/going:open-table! (%page-definition-name p) (%page-database p) (document:node-attribute link 'schema) (document:node-attribute link 'name))]
      [(%page-name p) (show-rows)]
      [else (commands:run ui:section-toggle)])))

(define (%to-line! line section) (commands:run (if (%page-name (%here 'database/structure)) section line)))
(commands:define-command (next-line) "Goes to the next table of a database, or the next section of a table's structure." (%to-line! editing:next-logical-line ui:section-forward))
(commands:define-command (previous-line) "Goes to the table before in a database, or the section before of a table's structure." (%to-line! editing:previous-logical-line ui:section-backward))

(commands:define-command (show-table-here)
  "Shows the structure of the table named in the line at point."
  (let* ([p (%here 'database/structure:show-table-here)] [link (%link-in-line (views:current))])
    (unless link (error 'database/structure:show-table-here "No table is named here"))
    (let ([name (document:node-attribute link 'name)]) (show! (%page-definition-name p) (%page-database p) (document:node-attribute link 'schema) name #f name))))

(commands:define-command (go-to-table)
  "Shows the structure of the table named at point or clicked, or its rows from the page about a whole database."
  (let* ([link (ui:pushed-button)] [p (in (let ([e (keys:command-event)]) (if (keys:event? e) (views:posn-view (keys:event-start e)) (views:current))))])
    (let ([schema (document:node-attribute link 'schema)] [name (document:node-attribute link 'name)])
      (if (%page-name p)
          (show! (%page-definition-name p) (%page-database p) schema name #f name)
          (database/going:open-table! (%page-definition-name p) (%page-database p) schema name)))))

(ui:define-link %table-link go-to-table)

;;; The definition's colours

(define %words
  '("create" "table" "view" "materialized" "foreign" "as" "select" "from" "where" "primary" "key" "references" "not" "null" "default" "generated" "always" "by" "identity" "constraint" "check"
    "unique" "on" "delete" "update" "cascade" "restrict" "set" "index" "using" "trigger" "before" "after" "insert" "or" "and" "for" "each" "row" "execute" "function" "procedure" "comment" "is"
    "column" "grant" "to" "returns" "language" "begin" "end" "return" "partition" "of" "in" "left" "right" "inner" "outer" "join" "group" "order" "case" "when" "then" "else" "replace" "stable" "immutable" "volatile" "stored" "virtual" "with" "union" "all" "distinct" "limit" "having" "exists" "like" "between" "without" "rowid" "autoincrement" "collate"))

(define (%spans view client start end)
  (let ([p (in view)])
    (if (not p)
        '()
        (let ([spans '()])
          (let walk ([node (document:token (buffers:document (%page-buffer p)) 0)])
            (document:for-each-child node start end
              (lambda (child at)
                (when (and (document:node? child) (not (document:atom? child)))
                  (if (eq? (document:node-kind child) %code-kind)
                      (set! spans (append (%code-spans child) spans))
                      (walk child))))))
          spans))))

(define %code-kind (buffers:kind-name (buffers:constructor-kind %code)))

(define (%code-spans node)
  (let* ([from (fx+ (document:node-start node) 1)] [text (document:text (document:node-document node) from (fx- (document:node-end node) 1))])
    (fold-left
      (lambda (acc t)
        (let ([face (case (token-type t)
                      [(string) faces:string] [(comment) faces:comment] [(number) faces:number]
                      [(word) (and (member (token-word text t) %words) faces:keyword)]
                      [else #f])])
          (if face (cons (list (fx+ from (token-start t)) (fx+ from (token-end t)) (list (cons 'face face))) acc) acc)))
      '() (scan-tokens text 'postgres))))

(tables:set! ui:section-initial-visibility 'database-triggers 'hide)
(tables:set! views:span-sources %spans 0)
(tables:set! mode-icons:icons mode '(interface info))
(hooks:add! views:drawn-ranges-changed %read-when-drawn)
(hooks:add! buffers:killed %forget-killed)

(for-each
  (lambda (key) (when (database/definitions:named (car key)) (apply page-buffer (append key (list (cadddr key))))))
  (open-pages))
