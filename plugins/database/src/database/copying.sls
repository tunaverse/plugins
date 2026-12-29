#!tuna
(plugin (database copying))
(import (commands) (ask) (buffers) (hooks) (views) (kill-ring) (transient) (files) (paths)
        (database shown) (database formats) (database rows) (database statement) (database driver) (database catalogue) (database pages)
        (database connections) (database session) (database waiting) (database table) (database grid) (database going) (database arranging)
        (database editor) (database runs) (database results))

(define (%row-here who)
  (let ([g (database/grid:here who)])
    (unless (database/grid:some-row? g) (error who (format "~a has no row here" (database/table:name (database/grid:grid-table g)))))
    g))

(define (%dialect t) (if (eq? 'sqlite (database/table:dialect t)) sqlite-dialect postgres-dialect))

;;; What is taken

(define (%taken g)
  (let* ([t (database/grid:grid-table g)] [r (database/grid:rectangle g (views:current))] [marks (database/table:marks t)] [every (iota (database/grid:column-count g))])
    (cond
      [(fx> (hashtable-size marks) 0)
       (let ([rows (list-sort fx< (filter values (map (lambda (key) (database/table:row-index t key)) (vector->list (hashtable-keys marks)))))])
         (values rows every (fx- (hashtable-size marks) (length rows))))]
      [r (values (database/arranging:rows-meant g) (filter (lambda (k) (fx<= (vector-ref r 2) k (vector-ref r 3))) every) 0)]
      [else (let-values ([(i k) (database/grid:point-cell g (views:current))]) (values (list i) (list k) 0))])))

(define (%taken-or-raise who g)
  (let-values ([(rows ks left) (%taken g)])
    (when (null? rows) (error who (string-append (plural left "marked row") " not read, so nothing was copied")))
    (values rows ks left)))

(define (copy-text)
  (let ([g (database/grid:in (views:current))])
    (if (or (not g) (not (database/grid:some-row? g)))
        "Copy the cell"
        (let-values ([(rows ks left) (%taken g)])
          (cond
            [(fx> (hashtable-size (database/table:marks (database/grid:grid-table g))) 0) (string-append "Copy " (plural (length rows) "marked row"))]
            [(and (null? (cdr rows)) (null? (cdr ks))) "Copy the cell"]
            [else (format "Copy ~a × ~a cells" (length rows) (length ks))])))))

;; A value that was cut is read whole first: never is a part copied as if
;; it were all.
(define (%whole-rows t rows indexes)
  (define (cut? i) (exists (lambda (index) (database/table:cut t i index)) indexes))
  (define (shown i) (map (lambda (index) (database/table:value t i index)) indexes))
  (if (not (exists cut? rows))
      (map shown rows)
      (let ([places (map (lambda (i)
                           (and (cut? i)
                                (let-values ([(page row) (database/table:held-place t i)])
                                  (vector page row (map (lambda (index) (and (database/table:cut t i index) (field-name (relation-column (database/table:relation t) index)))) indexes)))))
                      rows)])
        (database/going:needs-connection! t)
        (let ([whole (database/session:call (database/connections:lookups (database/table:connection t)) #f
                       (lambda (link tell)
                         (map (lambda (place)
                                (and place
                                     (map (lambda (name) (and name (car (whole-values link (vector-ref place 0) (vector-ref place 1) (list name))))) (vector-ref place 2))))
                           places)))])
          (map (lambda (i read)
                 (if read
                     (map (lambda (v r index) (if (database/table:cut t i index) r v)) (shown i) read indexes)
                     (shown i)))
            rows whole)))))

;;; Statements

(define (%output-column f dialect) (make-output-column (field-name f) (field-kind dialect f) (field-bind-type f)))

(define (%made-by-database? f) (and (memq (field-generated f) '(stored virtual)) #t))

(define (%written-table dialect schema name)
  (if (and (eq? dialect sqlite-dialect) (string=? "main" schema))
      (written-name dialect name)
      (string-append (written-name dialect schema) "." (written-name dialect name))))

(define unknown-table "table_name")

;; Only a table whose whole key the result holds: a part of a key may be
;; another table's rows by the same names.
(define (%source-table t indexes)
  (let* ([origins (database/table:origins t)]
         [chosen (if (null? origins) '() (map (lambda (i) (list-ref origins i)) indexes))])
    (and (pair? chosen) (for-all values chosen)
         (for-all (lambda (o) (eqv? (car o) (caar chosen))) chosen)
         (let distinct? ([numbers (map cdr chosen)]) (or (null? numbers) (and (not (memv (car numbers) (cdr numbers))) (distinct? (cdr numbers)))))
         (let ([table (caar chosen)])
           (database/going:needs-connection! t)
           (database/session:call (database/connections:lookups (database/table:connection t)) #f
             (lambda (link tell)
               (let ([found (read-origins link (list table))])
                 (and (pair? found)
                      (let-values ([(number schema name key columns) (apply values (car found))])
                        (and (for-all (lambda (part) (member (cons table (car part)) origins)) key)
                             (cons (read-relation link schema name)
                               (map (lambda (o) (car (find (lambda (c) (eqv? (cdr c) (cdr o))) columns))) chosen))))))))))))

(define (%insert-target who t relation indexes)
  (define dialect (%dialect t))
  (define (field i) (relation-column relation i))
  (define (target name fields columns)
    (let ([kept (filter (lambda (p) (not (and (car p) (%made-by-database? (car p))))) (map cons fields (iota (length fields))))])
      (when (null? kept) (error who "Only columns that the database makes are chosen, so there is nothing to insert"))
      (values name
        (map (lambda (p) (list-ref columns (cdr p))) kept)
        (map cdr kept)
        (and (eq? dialect postgres-dialect) (exists (lambda (p) (and (car p) (eq? 'always (field-generated (car p))))) kept)))))
  (cond
    [(not (database/table:result? t))
     (target (%written-table dialect (relation-schema relation) (relation-name relation)) (map field indexes) (map (lambda (i) (%output-column (field i) (database/table:dialect t))) indexes))]
    [(%source-table t indexes)
     => (lambda (source)
          (let* ([table (car source)] [names (cdr source)]
                 [fields (map (lambda (name) (relation-column table (relation-column-index table name))) names)])
            (target (%written-table dialect (relation-schema table) (relation-name table)) fields
              (map (lambda (f) (%output-column f (database/table:dialect t))) fields))))]
    [else (target unknown-table (map (lambda (i) #f) indexes) (map (lambda (i) (%output-column (field i) (database/table:dialect t))) indexes))]))

(define (%update-target who t indexes)
  (define relation (database/table:relation t))
  (define key (relation-key relation))
  (unless key (error who (format "~a has no key, so UPDATE cannot name a row" (database/table:name t))))
  (let ([kept (filter (lambda (p)
                        (let ([f (relation-column relation (car p))])
                          (not (or (%made-by-database? f) (eq? 'always (field-generated f))
                                   (exists (lambda (part) (eqv? (car p) (key-part-index part))) key)))))
                (map cons indexes (iota (length indexes))))])
    (when (null? kept) (error who "Only the key and columns that the database writes are chosen, so UPDATE would set nothing"))
    (values (%written-table (%dialect t) (relation-schema relation) (relation-name relation))
      (map (lambda (p) (%output-column (relation-column relation (car p)) (database/table:dialect t))) kept)
      (map cdr kept))))

(define (%row-key who t i)
  (when (database/table:new-row t i) (error who "A new row is not in the table yet, so UPDATE cannot name it"))
  (map (lambda (part v) (list (key-part-name part) v (key-part-type part))) (relation-key (database/table:relation t)) (database/table:row-key t i)))

;;; Text of the taken rows

(define (%taken-bytes who style g rows indexes row-values)
  (let ([t (database/grid:grid-table g)])
    (define (written port columns table places key-of overriding?)
      (let-values ([(row! end!) (make-row-writer who style port columns (%dialect t) table #f overriding?)])
        (for-each (lambda (i v) (row! (map (lambda (p) (list-ref v p)) places) (key-of i))) rows row-values)
        (end!)))
    (let-values ([(port got) (open-bytevector-output-port)])
      (define relation (database/table:relation t))
      (define (every) (map (lambda (i) (%output-column (relation-column relation i) (database/table:dialect t))) indexes))
      (define (no-key i) #f)
      (case style
        [(insert)
         (let-values ([(table columns places overriding?) (%insert-target who t relation indexes)])
           (let ([notes (written port columns table places no-key overriding?)]) (values (got) table notes)))]
        [(update)
         (let-values ([(table columns places) (%update-target who t indexes)])
           (let ([notes (written port columns table places (lambda (i) (%row-key who t i)) #f)]) (values (got) table notes)))]
        [else
         (let ([notes (written port (every) #f (iota (length indexes)) no-key #f)]) (values (got) #f notes))]))))

;; utf8->string takes a leading U+FEFF for a byte order mark and drops it,
;; where it begins the first value.
(define (%decoded bytes)
  (let ([s (utf8->string bytes)])
    (if (and (fx>= (bytevector-length bytes) 3) (fx= #xEF (bytevector-u8-ref bytes 0)) (fx= #xBB (bytevector-u8-ref bytes 1)) (fx= #xBF (bytevector-u8-ref bytes 2)))
        (string-append "\xFEFF;" s)
        s)))

(define (%holds-waiting? t rows indexes)
  (exists (lambda (i) (or (database/table:new-row t i) (exists (lambda (index) (database/table:changed? t i index)) indexes))) rows))

(define (%sentences notes) (apply string-append (map (lambda (note) (string-append ". " note)) notes)))

(define (%format-name style) (case style [(tsv) "tab-separated text"] [(csv) "CSV"] [(markdown) "Markdown"] [(json) "JSON"] [(insert) "INSERT"] [(update) "UPDATE"]))

(define (%copy! who style)
  (let* ([g (%row-here who)] [view (views:current)] [t (database/grid:grid-table g)])
    (let-values ([(rows ks left) (%taken-or-raise who g)])
      (let* ([indexes (map (lambda (k) (database/grid:column-index g k)) ks)]
             [values-taken (%whole-rows t rows indexes)]
             [one? (and (null? (cdr rows)) (null? (cdr ks)))]
             [v (caar values-taken)])
        (let-values ([(text table notes)
                      (if (and one? (eq? style 'tsv))
                          (values (value-alone who (%output-column (relation-column (database/table:relation t) (car indexes)) (database/table:dialect t)) v) #f '())
                          (let-values ([(bytes table notes) (%taken-bytes who style g rows indexes values-taken)])
                            (values (%decoded bytes) table notes)))])
          (let ([end (string-append
                       (if (equal? table unknown-table) (format ". Put the table’s name in place of ~a" unknown-table) "")
                       (%sentences
                         (append notes
                           (if (and (not (memq style '(insert update))) (exists (lambda (row) (exists damaged? row)) values-taken))
                               '("Text that is not UTF-8 is copied with replacement letters")
                               '())
                           (if (%holds-waiting? t rows indexes) '("Waiting changes are in it") '())))
                       (if (fx= left 0) "" (format ". ~a not read ~a left" (plural left "marked row") (if (fx= left 1) "was" "were"))))])
            (kill-ring:push! (list text))
            (views:set-mark! view #f)
            (ask:message
              (string-append
                (cond
                  [(memq style '(insert update)) (string-append "Copied " (plural (length rows) (string-append (%format-name style) " statement")))]
                  [(not (eq? style 'tsv)) (format "Copied ~a of ~a as ~a" (plural (length rows) "row") (plural (length ks) "column") (%format-name style))]
                  [(not one?) (string-append "Copied " (plural (length rows) "row") " of " (plural (length ks) "column"))]
                  [(not v) "Copied NULL"]
                  [(bytevector? v) (string-append "Copied as hexadecimal, " (size-text (bytevector-length v)))]
                  [(string=? text "") "Copied an empty string"]
                  [(database/table:cut t (car rows) (car indexes)) (string-append "Read and copied the whole value, " (size-text (bytevector-length (string->utf8 text))))]
                  [else (string-append "Copied " (let ([line (cell-text #f text #f)]) (if (fx> (string-length line) 80) (string-append (substring line 0 80) "…") line)))])
                end))))))))

(commands:define-command (copy)
  "Copies the cell at point, the region's cells or the marked rows, whole, as text with tabs between the values."
  (%copy! 'database/copying:copy 'tsv))
(commands:define-command (copy-csv) "Copies the cell, the region or the marked rows as CSV." (%copy! 'database/copying:copy-csv 'csv))
(commands:define-command (copy-markdown) "Copies the cell, the region or the marked rows as a Markdown table." (%copy! 'database/copying:copy-markdown 'markdown))
(commands:define-command (copy-json) "Copies the cell, the region or the marked rows as JSON." (%copy! 'database/copying:copy-json 'json))
(commands:define-command (copy-insert) "Copies INSERT statements for the cell, the region or the marked rows." (%copy! 'database/copying:copy-insert 'insert))
(commands:define-command (copy-update) "Copies UPDATE statements that set the cell, the region or the marked rows." (%copy! 'database/copying:copy-update 'update))

;;; Export

(define (%ask-file who t style)
  (let* ([default (string-append (if (database/table:result? t) "results" (%file-name (database/table:name t))) "." (format-extension style))]
         [path (files:expanded-path (ask:new-file-name "Export to: " (files:directory) default))]
         [path (if (%ends-in-slash? path) (string-append path default) path)])
    (when (paths:computer-name path) (error who "Export writes only on the computer Tuna runs on"))
    (values (path-parent path) (path-last path))))

(define (%ends-in-slash? path) (let ([n (string-length path)]) (and (fx> n 0) (char=? #\/ (string-ref path (fx- n 1))))))
(define (%file-name name) (list->string (map (lambda (c) (if (char=? c #\/) #\- c)) (string->list name))))

(define %nothing (bytevector))

(define (%delete-if-there! path) (when (file-exists? path) (delete-file path)))

;; The rows go to a partial file, so that no half file ever stands under
;; the name asked for.
(define (%stream-to-file! t session on folder name read-rows)
  (let ([part (files:write-new! folder (string-append name ".part") %nothing)] [task (current-task)] [kept? #f] [count 0])
    (dynamic-wind
      void
      (lambda ()
        (let-values ([(bytes notes)
                      (database/table:while-waiting t (lambda () (format "Exporting, ~a" (plural count "row")))
                        (lambda ()
                          (database/session:call session #f
                            (lambda (link tell)
                              (let* ([notes '()]
                                     [bytes (call-with-export-port part (lambda (port) (set! notes (read-rows link port (lambda (n) (set! count n))))))])
                                (values bytes notes)))
                            on)))])
          (let ([final (files:write-new! folder name %nothing)])
            (guard (x [#t (%delete-if-there! final) (raise x)])
              (files:rename-file part final (file-options no-fail)))
            (set! kept? #t)
            (values final count bytes notes))))
      (lambda ()
        (unless (or kept? (memq (task-state task) '(paused woken)))
          (%delete-if-there! part))))))

(define (%row-lists rows)
  (map (lambda (i) (vector->list (rows-row rows i))) (iota (rows-count rows))))

(define (%writing who style dialect columns table overriding? of-rows)
  (lambda (link port note!)
    (let-values ([(row! end!) (make-row-writer who style port columns dialect table #t overriding?)])
      (define written 0)
      (of-rows link
        (lambda (rows)
          (for-each (lambda (v) (row! v #f)) (%row-lists rows))
          (set! written (fx+ written (rows-count rows)))
          (note! written)
          #t))
      (end!))))

(define (%export-columns who t relation style indexes)
  (if (eq? style 'insert)
      (%insert-target who t relation indexes)
      (values #f (map (lambda (i) (%output-column (relation-column relation i) (database/table:dialect t))) indexes) (iota (length indexes)) #f)))

(define (%readable-indexes relation)
  (filter (lambda (i) (field-readable? (relation-column relation i))) (iota (vector-length (relation-columns relation)))))

(define (%export-table! who style g)
  (let ([t (database/grid:grid-table g)])
    (database/going:needs-connection! t)
    (let-values ([(folder name) (%ask-file who t style)])
      (let* ([c (database/table:connect! t)] [session (database/connections:add-counting-session! c)] [task (current-task)]
             [schema (database/table:schema t)] [table-name (database/table:name t)])
        (dynamic-wind
          void
          (lambda ()
            ;; Read again, since a column added since the table was opened
            ;; is a part of every row too; on the export's own session, which
            ;; waits for a lock as long as the rows would.
            (let ([relation (database/table:while-waiting t "Exporting"
                              (lambda () (database/session:call session #f (lambda (link tell) (read-relation link schema table-name)))))])
              (let-values ([(table columns places overriding?) (%export-columns who t relation style (%readable-indexes relation))])
                (let ([selection (make-selection relation (database/table:order t) (database/table:terms t))])
                  (let-values ([(final count bytes notes)
                                (%stream-to-file! t session #f folder name
                                  (%writing who style (%dialect t) columns table overriding?
                                    (lambda (link take)
                                      (read-whole link selection (lambda (rows) (take (rows-select rows 0 (rows-count rows) places)))))))])
                    (%say-exported final name count bytes table
                      (if (null? (database/waiting:table-changes (database/table:subject t) schema table-name))
                          notes
                          (append notes '("The changes that wait are not in it")))))))))
          (lambda ()
            (unless (memq (task-state task) '(paused woken))
              (database/connections:close-session! c session))))))))

(define (%export-result! who style g)
  (let* ([t (database/grid:grid-table g)] [results (database/results:in (views:current))] [entry (database/results:entry results)] [e (database/results:editor results)])
    (unless (fx> (vector-length (relation-columns (database/table:relation t))) 0) (error who "This statement gave no rows to export"))
    (when (database/runs:working? e) (error who "Statements of this buffer are running; export when they end"))
    (unless (eq? 'done (database/runs:entry-state entry)) (error who "This statement did not end, so its rows are not all there"))
    (let ([whole? (not (or (database/runs:entry-more? entry) (database/runs:entry-let-go? entry)))])
      (let-values ([(folder name) (%ask-file who t style)])
        (let*-values ([(relation) (values (database/table:relation t))]
                      [(table columns places overriding?) (%export-columns who t relation style (%readable-indexes relation))])
          (cond
            [whole?
             (let-values ([(port got) (open-bytevector-output-port)])
               (let-values ([(row! end!) (make-row-writer who style port columns (%dialect t) table #t overriding?)])
                 (do ([i 0 (fx+ i 1)]) ((fx= i (database/table:count t)))
                   (row! (map (lambda (p) (database/table:value t i p)) places) #f))
                 (let* ([notes (end!)] [bytes (got)] [final (files:write-new! folder name bytes)])
                   (%say-exported final name (database/table:count t) (bytevector-length bytes) table notes))))]
            [else
             (when (database/results:left-behind? results) (error who "The buffer is on another connection by now, so this statement cannot be run again"))
             (cond [(database/editor:why-not e (database/editor:era e)) => (lambda (why) (error who why))])
             (when (or (database/runs:reads-only? entry) (ask:yes-or-no? (format "Run “~a” again to export every row? " (database/runs:entry-summary entry))))
               (let-values ([(final count bytes notes)
                             (%stream-to-file! t (database/editor:session! e (database/editor:era e)) (database/editor:link e) folder name
                               (%writing who style (%dialect t) columns table overriding?
                                 (lambda (link take)
                                   (link-run-read-only link (database/runs:entry-parts entry) (lambda (rows) (take (rows-select rows 0 (rows-count rows) places)))))))])
                 (%say-exported final name count bytes table notes)))]))))))

(define (%say-exported final name count bytes table notes)
  (ask:message
    (string-append "Exported " (plural count "row") ", " (size-text bytes) ", to " (files:abbreviated-path final)
      (if (string=? name (path-last final)) "" (format "; ~a was there already and was left alone" name))
      (if (equal? table unknown-table) (format ". Put the table’s name in place of ~a" unknown-table) "")
      (%sentences notes))))

(define %exports '())

(define (%export! who style)
  (let ([g (database/grid:here who)])
    (unless (database/grid:relation g) (error who "The rows are not here yet"))
    (let ([export (cons (database/grid:grid-buffer g) (current-task))])
      (dynamic-wind
        (lambda () (unless (memq export %exports) (set! %exports (cons export %exports))))
        (lambda ()
          (if (database/table:result? (database/grid:grid-table g))
              (%export-result! who style g)
              (%export-table! who style g)))
        (lambda ()
          (unless (memq (task-state (cdr export)) '(paused woken))
            (set! %exports (remq export %exports))))))))

;; A killed buffer leaves nowhere to stop its export from.
(define (%stop-exports-of! b)
  (for-each (lambda (export) (when (eq? b (car export)) (cancel-task (cdr export) 'quit))) %exports))

(commands:define-command (export-csv) "Writes every row of the table or result to a CSV file." (%export! 'database/copying:export-csv 'csv))
(commands:define-command (export-tsv) "Writes every row of the table or result to a file of tab-separated text." (%export! 'database/copying:export-tsv 'tsv))
(commands:define-command (export-json) "Writes every row of the table or result to a JSON file." (%export! 'database/copying:export-json 'json))
(commands:define-command (export-markdown) "Writes every row of the table or result to a Markdown file." (%export! 'database/copying:export-markdown 'markdown))
(commands:define-command (export-insert) "Writes INSERT statements for every row of the table or result to a file." (%export! 'database/copying:export-insert 'insert))

;;; Menus

(transient:define-menu copy-menu "Formats the cell, the region or the marked rows are copied in." (title (lambda () (string-append (copy-text) " as"))))
(transient:define-menu export-menu "Formats every row of a table or result is written to a file in."
  (title (lambda ()
           (let ([g (database/grid:in (views:current))])
             (cond
               [(not g) "Export"]
               [(database/table:result? (database/grid:grid-table g)) "Export the whole result"]
               [(pair? (database/table:terms (database/grid:grid-table g))) "Export every row the filter keeps"]
               [else (format "Export every row of ~a" (database/table:name (database/grid:grid-table g)))])))))

(define (%at-cell! who menu)
  (let* ([g (database/grid:here who)] [view (views:current)])
    (let-values ([(i k) (database/grid:point-cell g view)])
      (transient:call-at view (if (database/grid:some-row? g) (car (database/grid:cell-range g i k)) (views:point view)) (lambda () (transient:show! menu))))))

(commands:define-command (copy-as)
  "Copies the cell, the region or the marked rows in a format chosen from a menu; over a statement with no rows, copies its message."
  (let ([g (database/grid:here 'database/copying:copy-as)])
    (if (and (database/table:result? (database/grid:grid-table g)) (not (database/grid:some-row? g)))
        (commands:run database/results:copy-message)
        (begin
          (%row-here 'database/copying:copy-as)
          (%at-cell! 'database/copying:copy-as copy-menu)))))

(commands:define-command (export)
  "Writes every row of the table, as filtered and sorted, or of the whole result, to a file in a format chosen from a menu."
  (%at-cell! 'database/copying:export export-menu))

(commands:define-command (stop)
  "Stops an export that is under way, or else the statement that is running."
  (let* ([g (database/grid:in (views:current))] [t (and g (database/grid:grid-table g))])
    (if (and t (database/table:waiting t))
        (commands:run database/arranging:stop)
        (commands:run database/results:stop))))

(define (%can-update?)
  (let ([g (database/grid:in (views:current))])
    (and g (not (database/table:result? (database/grid:grid-table g))) (database/grid:relation g) (relation-key (database/grid:relation g)) #t)))

(define (%shown-if predicate key text command) (transient:shown-if predicate (transient:command key text command)))

(transient:add! copy-menu "For people"
  (transient:command "t" "Tab-separated: NULL as NULL, empty as nothing" copy)
  (transient:command "m" "Markdown: NULL as NULL, empty as nothing" copy-markdown))
(transient:add! copy-menu "For programs"
  (transient:command "j" "JSON: NULL as null, empty as \"\"" copy-json)
  (transient:command "i" "INSERT: NULL as NULL, empty as ''" copy-insert)
  (%shown-if %can-update? "u" "UPDATE: NULL as NULL, empty as ''" copy-update))
(transient:add! copy-menu "CSV: a cell starting = is not changed, and a spreadsheet would run it"
  (transient:command "c" "CSV: NULL as nothing, empty as \"\"" copy-csv))
(transient:add! copy-menu "Statement"
  (%shown-if (lambda () (and (database/results:message-here) #t)) "W" "Copy the message" database/results:copy-message))

(transient:add! export-menu "For people"
  (transient:command "t" "Tab-separated: NULL as NULL, empty as nothing" export-tsv)
  (transient:command "m" "Markdown: NULL as NULL, empty as nothing" export-markdown))
(transient:add! export-menu "For programs"
  (transient:command "j" "JSON: NULL as null, empty as \"\"" export-json)
  (transient:command "i" "INSERT: NULL as NULL, empty as ''" export-insert))
(transient:add! export-menu "CSV: a cell starting = is not changed, and a spreadsheet would run it"
  (transient:command "c" "CSV: NULL as nothing, empty as \"\"" export-csv))

(hooks:add! buffers:killed %stop-exports-of!)
