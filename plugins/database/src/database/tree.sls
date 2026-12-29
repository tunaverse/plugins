#!tuna
(plugin (database tree))
(import (ui) (buffers) (document) (views) (layout) (layout-split) (layout-tabs) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (icons) (haml) (web) (ask)
        (database shown) (database driver) (database catalogue) (database definitions) (database connections) (database session)
        (database changes) (database waiting) (database saving) (database table) (database grid) (database look) (database going) (database structure) (database connecting) (database form) (database names) (database history))

(define %self (current-owner))

(tables:define-table keymap "Keys in the tree of databases, on every row.")
(tables:define-table object-keymap "Keys and clicks on the row of a table, a view, a column or a function, looked up before database/tree:keymap.")
(tables:define-table row-keymap "Clicks on any other row.")
(hooks:define-hook mode-hook "Called in the tree of databases when its mode is set.")
(modes:define-major-mode mode (parent ui:tree-mode) (lighter "Databases") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; A row's key is a list of what it is, and of the names that lead to it:
;; the connection's, the database's or #f for the connection's own, the
;; schema's, the object's.
(define (%what row) (car (ui:tree-row-key row)))
(define (%part row n) (let ([key (ui:tree-row-key row)]) (and (fx< n (length key)) (list-ref key n))))
(define (%subject-of row) (cons (%part row 1) (if (eq? 'connection (%what row)) #f (%part row 2))))

(define (buffer)
  (or (buffers:find " *Databases*")
      (call-as-owner %self
        (lambda ()
          (let ([b (ui:make-tree " *Databases*" %rows %draw-row %parent)])
            (modes:set-major-mode mode b)
            (buffers:with-buffer b
              (options:set-local! layout:view-title "Databases" layout-split:header-actions %header-actions ui:tree-level-opens? %opens-by-level? layout-split:heading? #t))
            (%badge! b)
            b)))))

(define (%badge! b)
  (let ([n (database/waiting:change-count)])
    (buffers:with-buffer b (options:set-local! layout-tabs:badge (and (fx> n 0) (number->string n))))))

(define (%follow-waiting! subject)
  (let ([b (buffers:find " *Databases*")]) (when b (%badge! b))))

;; Showing every level does not connect to every server.
(define (%header-actions view) (if (layout-split:collapsed? (layout:view-node view)) '() (list add-action refresh-action collapse-action)))

(define (%opens-by-level? row)
  (case (%what row) [(connection database) (and (database/connecting:open-of (%subject-of row)) #t)] [else #t]))

(define (%parent key)
  (define (part n) (list-ref key n))
  (case (car key)
    [(object group schema)
     (let ([sqlite? (let ([d (database/definitions:named (part 1))]) (and d (eq? 'sqlite (database/definitions:kind d))))])
       (cond [(eq? 'schema (car key)) (list 'database (part 1) (part 2))] [sqlite? (list 'connection (part 1))] [else (list 'schema (part 1) (part 2) (part 3))]))]
    [(database) (list 'connection (part 1))]
    [else #f]))

(define %marked #f)

(define (%mark!)
  (let ([g (database/grid:in (layout:selected-view))] [b (buffers:find " *Databases*")])
    (when (and g b (not (eq? g %marked)))
      (set! %marked g)
      (let* ([t (database/grid:grid-table g)] [start (list 'object (database/table:definition-name t) (database/table:database t) (database/table:schema t) (database/table:name t))]
             [row (find (lambda (row) (let ([key (ui:tree-row-key row)]) (and (eq? 'object (car key)) (equal? start (list-head key 5))))) (ui:tree-rows b))])
        (when row (for-each (lambda (view) (ui:reveal-tree-row! view (ui:tree-row-key row))) (views:showing b)))))))

(define (%mark-shown! ended)
  (guard (c [(not (cancelled? c)) (report c)]) (%mark!))
  (ended))

(define (%forget-killed b) (when (and %marked (eq? b (database/grid:grid-buffer %marked))) (set! %marked #f)))

;;; Rows

(define (%rows row)
  (if (not row)
      (%connection-rows)
      (case (%what row)
        [(connection) (%inside-connection (%part row 1))]
        [(database) (%schema-rows (%part row 1) (%part row 2))]
        [(schema) (%object-rows (%part row 1) (%part row 2) (%part row 3))]
        [(object) (%column-rows row)]
        [else '()])))

(define (%connection-rows)
  (let ([all (database/definitions:all)])
    (if (null? all)
        (list (ui:tree-leaf '(none) "No connection yet" row-keymap))
        (map (lambda (d) (ui:tree-branch (list 'connection (database/definitions:name d)) (database/definitions:name d) row-keymap d)) all))))

(define (%inside-connection name)
  (let ([d (database/definitions:named name)])
    (cond
      [(not d) '()]
      [(eq? 'sqlite (database/definitions:kind d)) (%object-rows name #f "main")]
      [else
       (let ([all (filter database-info-usable? (database/connecting:look-up! (cons name #f) #f (lambda (link tell) (read-databases link))))])
         (let-values ([(own others) (partition database-info-current? all)])
           (append
             (map (lambda (i) (ui:tree-open-branch (list 'database name #f) (database-info-name i) row-keymap i)) own)
             (map (lambda (i) (ui:tree-branch (list 'database name (database-info-name i)) (database-info-name i) row-keymap i)) others))))])))

(define (%schema-rows name database)
  (let* ([all (database/connecting:look-up! (cons name database) #f
                (lambda (link tell)
                  (let ([schemas (filter schema-usable? (read-schemas link))])
                    (map (lambda (s) (cons s (if (or (database/going:main-schema? (schema-name s)) (null? (cdr schemas))) (length (filter (lambda (o) (and (%rows? o) (not (%view? o)))) (read-objects link (schema-name s)))) #f))) schemas))))]
         [main? (lambda (s) (database/going:main-schema? (schema-name (car s))))])
    (map (lambda (s)
           ((if (or (main? s) (null? (cdr all))) ui:tree-open-branch ui:tree-branch) (list 'schema name database (schema-name (car s))) (schema-name (car s)) row-keymap s))
         (append (filter main? all) (remp main? all)))))

(define (%rows? o) (database/connecting:rows-object? o))
(define (%view? o) (and (memq (object-kind o) '(view materialized-view)) #t))
(define (%type? o) (and (memq (object-kind o) '(enum domain composite range)) #t))

(define (%object-row name database o)
  ((if (%rows? o) ui:tree-branch ui:tree-leaf)
   (list 'object name database (object-schema o) (object-name o) (object-kind o) (if (%rows? o) #f (object-id o))) (one-line (object-name o)) object-keymap o))

(define (%object-rows name database schema)
  (let* ([all (database/connecting:look-up! (cons name database) #f (lambda (link tell) (read-objects link schema)))]
         [names (map object-name all)] [whole? (lambda (o) (not (and (object-parent o) (member (object-parent o) names))))] [part? (lambda (o) (not (whole? o)))]
         [row (lambda (o) (%object-row name database o))]
         [group (lambda (what title objects) (if (null? objects) '() (list (ui:tree-branch (list 'group name database schema what) title row-keymap (length objects) (map row objects)))))]
         [with-rows (filter (lambda (o) (and (%rows? o) (whole? o))) all)])
    (append
      (map row (remp %view? with-rows)) (map row (filter %view? with-rows))
      (group 'partitions "Partitions" (filter part? all))
      (group 'functions "Functions" (filter database/connecting:routine? all))
      (group 'sequences "Sequences" (filter (lambda (o) (eq? 'sequence (object-kind o))) all))
      (group 'types "Types" (filter %type? all)))))

(define (%column-rows row)
  (let* ([schema (%part row 3)] [table (%part row 4)]
         [relation (database/connecting:look-up! (%subject-of row) #f (lambda (link tell) (read-relation link schema table)))]
         [keys (map key-part-index (or (relation-key relation) '()))])
    (map (lambda (f i)
           (ui:tree-leaf (list 'column (%part row 1) (%part row 2) schema table (field-name f)) (one-line (field-name f)) object-keymap
             (list f (and (memv i keys) #t) (let ([k (find (lambda (k) (member (field-name f) (foreign-key-columns k))) (relation-foreign-keys relation))]) (and k (foreign-key-other-table k))))))
         (vector->list (relation-columns relation)) (iota (vector-length (relation-columns relation))))))

;;; Drawing

(define (%icon name title) (haml (:span.database-tree-icon ([title title]) (icons:icon name title))))

(define %note
  (case-lambda
    [(text) (%note text #f #f)]
    [(text state title) (haml (:span.database-tree-note ([data-state (and state (symbol->string state))] [title title]) text))]))

(define (%state-note c d)
  (case (and c (if (database/saving:open-question c) 'asking (database/connections:state c)))
    [(asking) (%note (if (eq? 'lost (database/connections:state c)) "connection lost" "checking") 'failed "Whether changes were written is not known yet")]
    [(lost) (%note (if (null? (database/session:about (database/connections:lookups c))) "cannot connect" "connection lost") 'failed (let ([s (database/look:lost-session c)]) (and s (database/session:why s) (database/look:failure-text (database/session:why s)))))]
    [(connecting) (%note "connecting…")]
    [(ready busy) (%note (database/look:host-text d) #f (%about-text c))]
    [else (%note "not connected" #f (database/look:host-text d))]))

(define (%about-text c)
  (let ([v (assq 'version (database/session:about (database/connections:lookups c)))]) (and v (cdr v))))

(define (%closed-label label open?) (if open? label (haml (:span.database-closed label))))

(define (%draw-row row view label open?)
  (case (%what row)
    [(none) (list (haml (:span.database-muted label)))]
    [(connection)
     (let* ([d (ui:tree-row-value row)] [c (database/connecting:open-of (cons (%part row 1) #f))] [sqlite? (eq? 'sqlite (database/definitions:kind d))])
       (list (if sqlite? (%icon 'file "SQLite file") (%icon 'server "PostgreSQL server"))
             (%closed-label label (and c (memq (database/connections:state c) '(ready busy)))) (database/look:environment-tag d (%part row 1)) (%state-note c d)))]
    [(database)
     (let* ([c (database/connecting:open-of (%subject-of row))] [open? (and c (memq (database/connections:state c) '(ready busy)))])
       (list (%icon 'database "Database") (%closed-label label open?)
             (cond [open? '()] [(not (%part row 2)) '()] [(and c (eq? 'connecting (database/connections:state c))) (%note "opening…")]
                   [(and c (eq? 'lost (database/connections:state c))) (%note "connection lost" 'failed #f)] [else (%note "not open")])))]
    [(schema)
     (let ([n (cdr (ui:tree-row-value row))]) (list (%icon 'symbol-namespace "Schema") label (if n (%note (plural n "table")) '())))]
    [(group)
     (list (case (%part row 4) [(functions) (%icon 'symbol-method "Functions")] [(types) (%icon 'symbol-enum "Types")] [(sequences) (%icon 'symbol-numeric "Sequences")] [else (%icon 'table "Partitions")])
           label (%note (grouped (ui:tree-row-value row))))]
    [(object)
     (let ([o (ui:tree-row-value row)])
       (list (cond [(%view? o) (%icon 'eye "View")] [(%rows? o) (%icon 'table "Table")] [(%type? o) (%icon 'symbol-enum "Type")] [(eq? 'sequence (object-kind o)) (%icon 'symbol-numeric "Sequence")]
                   [else (%icon 'symbol-method "Function")])
             (if (object-readable? o) label (haml (:span.database-closed ([title "You may not read it"]) label)))
             (if (or (%rows? o) (database/connecting:routine? o)) (ui:draw-actions view (list structure-action)) '())
             (let ([n (length (database/waiting:table-changes (cons (%part row 1) (%part row 2)) (object-schema o) (object-name o)))])
               (if (fx> n 0) (%note (plural n "change") 'waiting #f) '()))
             (cond [(%view? o) (%note "view")] [(object-estimate o) (%note (database/connecting:estimate-text (object-estimate o)) #f "Rows, estimated")] [(object-arguments o) (%note (string-append "(" (object-arguments o) ")"))]
                   [(%rows? o) '()] [else (%note (database/connecting:object-kind-text o))])))]
    [(column)
     (let* ([v (ui:tree-row-value row)] [f (car v)])
       (list (cond [(cadr v) (%icon 'key "Key")] [(caddr v) (%icon 'arrow-small-right (string-append "References " (caddr v)))] [else (haml (:span.database-tree-icon))])
             label (%note (field-short-type f) #f (field-type f))))]
    [else (list label)]))

;;; Commands

(define (%row-here) (ui:chosen-tree-row))

(define (%user-view!) (let ([v (layout:users-view (lambda (v) (not (eq? (views:buffer v) (buffer)))))]) (when v (layout:select! v))))

(commands:define-command (open-row [row (%row-here)])
  "Shows the rows of the table or view, at the column on a column's row, the definition of a function; opens or closes any other row."
  (case (%what row)
    [(object) (database/connecting:show-object! (%subject-of row) (ui:tree-row-value row))]
    [(column)
     (let* ([g (database/going:open-table! (%part row 1) (%part row 2) (%part row 3) (%part row 4))] [view (layout:selected-view)])
       (database/going:read-now! g)
       (database/going:go-to-column! g view (relation-column-index (database/grid:relation g) (%part row 5))))]
    [(none) (commands:run add-connection)]
    [else (commands:run ui:tree-toggle)]))

(define (%connection-here)
  (let* ([row (%row-here)] [d (and (not (eq? 'none (%what row))) (database/definitions:named (%part row 1)))])
    (or d (error 'database/tree "No connection is here"))))

(commands:define-command (add-connection)
  "Shows the form of a new connection."
  (%user-view!)
  (database/form:show! #f))

(commands:define-command (edit-connection [d (%connection-here)])
  "Shows the form of a connection, to change it."
  (%user-view!)
  (database/form:show! d))

(define (remove-connection! d)
  (let ([name (database/definitions:name d)])
    (when (and (ask:yes-or-no? (format "Remove the connection ~a? The database itself is not touched. " name)) (database/connecting:may-leave-all? name "Remove the connection" #t))
      (for-each (lambda (c) (when (string=? name (database/definitions:name (database/connections:definition c))) (database/connections:close! c))) (database/connections:all))
      (database/structure:forget-connection! name)
      (database/definitions:remove! d)
      (database/history:forget! name)
      (ask:message (format "Removed ~a" name)))))

(commands:define-command (remove-connection [d (%connection-here)])
  "Takes a connection out of the tree, after asking. The database itself is not touched."
  (remove-connection! d))

(commands:define-command (show-structure [row (%row-here)])
  "Shows the structure of the table, view or function at point."
  (let ([o (ui:tree-row-value row)])
    (cond
      [(eq? 'column (%what row)) (database/structure:show! (%part row 1) (%part row 2) (%part row 3) (%part row 4) #f (%part row 4))]
      [(not (eq? 'object (%what row))) (error 'database/tree:show-structure "No table is here")]
      [(%rows? o) (database/structure:show! (%part row 1) (%part row 2) (object-schema o) (object-name o) #f (object-name o))]
      [else (database/connecting:show-object! (%subject-of row) o)])))

(commands:define-command (refresh)
  "Reads every open branch again, connecting again where a connection was lost."
  (for-each (lambda (c) (when (eq? 'lost (database/connections:state c)) (database/connections:reopen! c))) (database/connections:all))
  (database/names:reload!)
  (ui:refresh-tree! (buffer)))

(define (%subject view)
  (and (eq? (views:buffer view) (buffers:find " *Databases*"))
       (let ([row (ui:tree-row-at view)]) (and row (not (eq? 'none (%what row))) (%subject-of row)))))

(define (%refresh-top) (let ([b (buffers:find " *Databases*")]) (when b (ui:refresh-tree! b))))

(ui:define-action add-action (title "New connection") (icon 'add "+") (command add-connection))
(ui:define-action refresh-action (title "Refresh") (icon 'refresh "↻") (command refresh))
(ui:define-action collapse-action (title "Collapse all") (icon 'collapse-all "-") (command ui:tree-collapse-all))
(ui:define-action structure-action (title "Structure") (icon 'info "i") (command show-structure))

(hooks:add! buffers:killed %forget-killed)
(hooks:add! database/connecting:subjects %subject)
(hooks:add! database/definitions:changed %refresh-top)
(hooks:add! database/waiting:changed %follow-waiting!)
(tables:set! mode-icons:icons mode '(interface database))
(advice-add! batch-ended %mark-shown!)
