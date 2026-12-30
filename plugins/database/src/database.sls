#!tuna
(plugin database)
(import (buffers) (document) (views) (layout) (layout-split) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (transient) (isearch) (kill-ring) (editing) (clipboard) (files) (ask)
        (icons) (ui) (header-line) (haml) (jump-history) (undo)
        (database shown) (database driver) (database catalogue) (database definitions) (database connections) (database session)
        (only (database terms) term-operator term-value) (only (database transaction) transaction-count)
        (database table) (database grid) (database look) (database going) (database moving) (database arranging) (database row) (database value)
        (database structure) (database connecting) (database form) (database tree)
        (sql) (database editor) (database runs) (database results) (database running) (database plan) (database history) (database names)
        (database changes) (database waiting) (database editing) (database review) (database saving) (database copying))

(define %self (current-owner))

;;; First use, and SQLite files

(tables:define-table keymap "Keys in *databases*.")
(hooks:define-hook mode-hook "Called in *databases* when its mode is set.")
(modes:define-major-mode mode (parent modes:special) (lighter "Databases") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define (%draw-welcome node view)
  (let ([n (length (database/definitions:all))])
    (haml
      (:div.database-form
        (:h1 "Databases")
        (:p.database-muted
          (if (fx= n 0) "No connection yet. Tuna opens SQLite files and PostgreSQL servers." (string-append (plural n "connection") ". The sidebar shows what each holds.")))
        (database/look:buttons (database/look:button database/tree:add-connection "New connection…" "+" "New connection  +")
          (database/look:button open-file "Open a SQLite file…" "o" "Open a SQLite file  o"))))))

(buffers:define-kind %welcome (content atom) (stops none) (draw %draw-welcome))
(buffers:define-kind %page (content nodes))

(define (%welcome-buffer)
  (or (buffers:find "*databases*")
      (call-as-owner %self
        (lambda ()
          (let ([b (buffers:make "*databases*" (%page '() (%welcome '())))])
            (buffers:set-silent! b #t)
            (modes:set-major-mode mode b)
            (buffers:with-buffer b (options:set-local! files:offer-save? #f views:cursor-visible #f undo:limit 0))
            (buffers:set-read-only! b #t)
            b)))))

(commands:define-command (database)
  "Shows the databases: the tree of connections, and with none yet how to add one."
  (when (null? (database/definitions:all)) (layout:switch-to-buffer (%welcome-buffer)))
  (layout:select! (layout:display-buffer (database/tree:buffer))))

(commands:define-command (show-tree)
  "Shows the tree of databases and selects it."
  (layout:select! (layout:display-buffer (database/tree:buffer))))

(commands:define-command (add-connection)
  "Shows the form of a new connection."
  (database/form:show! #f))

(define %sqlite-start (string->utf8 "SQLite format 3\x0;"))

(define (%sqlite? bytes)
  (let ([n (bytevector-length %sqlite-start)])
    (and (fx>= (bytevector-length bytes) n)
         (let loop ([i 0]) (or (fx= i n) (and (fx= (bytevector-u8-ref bytes i) (bytevector-u8-ref %sqlite-start i)) (loop (fx+ i 1))))))))

(define (%known-file path)
  (find (lambda (d) (and (eq? 'sqlite (database/definitions:kind d)) (string=? path (database/definitions:setting d "path")))) (database/definitions:all)))

(define (%file-definition path)
  (or (%known-file path)
      (let* ([name (path-last path)] [names (append (list name (format "~a in ~a" name (path-last (path-parent path)))) (map (lambda (n) (format "~a ~a" name n)) (map (lambda (n) (fx+ n 2)) (iota 1000))))]
             [free (find (lambda (n) (and (not (database/definitions:named n)) (not (database/definitions:name-problem n)))) names)]
             [d (database/definitions:make (or free (error 'database "The file's name cannot name a connection")) 'sqlite (list (cons "path" path)) 'direct #f 'ask)])
        (database/definitions:put! d)
        d)))

(define (%file-page d) (database/structure:page-buffer (database/definitions:name d) #f "main" #f #f #f))

(define (%opens? path)
  (let ([c (database/connections:open-apart (database/definitions:make "a file being opened" 'sqlite (list (cons "path" path)) 'direct 'production 'ask) #f)])
    (define (close!) (database/connections:close-apart! c))
    (guard (x [(and (cancelled? x) (not (failure? (cancelled-reason x)))) (close!) (raise x)]
              [#t (close!)
                  (ask:message (format "~a does not open as a database: ~a" (path-last path) (database/look:failure-text (if (cancelled? x) (cancelled-reason x) x))))
                  #f])
      (database/session:call (database/connections:lookups c) #f (lambda (link tell) (read-every-object link)))
      (close!)
      #t)))

(define (%visit-content path start) (and (%sqlite? start) (or (%known-file path) (%opens? path)) (%file-page (%file-definition path))))

(commands:define-command (open-file [path (ask:file-name "Open a SQLite file: " (files:directory))])
  "Shows what a SQLite file holds, and keeps it among the connections."
  (let ([path (files:expanded-path path)])
    (unless (file-regular? path) (error 'database:open-file (format "There is no file ~a" path)))
    (layout:switch-to-buffer (files:visit path))))

(define (%show-saved d)
  (layout:switch-to-buffer (database/structure:page-buffer (database/definitions:name d) #f (if (eq? 'sqlite (database/definitions:kind d)) "main" "public") #f #f #f)))

;;; The bar over each buffer

(define (%connection-of t) (let ([c (database/table:connection t)]) (and c (memq c (database/connections:all)) c)))

(commands:define-command (show-connection-menu)
  "Shows what can be done with the connection."
  (transient:show! connection-menu))

(define (%definition-or-none name) (database/definitions:named name))

(define (%waiting-part t)
  (let* ([subject (database/table:subject t)] [all (length (database/waiting:changes subject))]
         [here (length (database/waiting:table-changes subject (database/table:schema t) (database/table:name t)))]
         [connection (database/connecting:subject-text subject)])
    (if (fx= all 0)
        '()
        (haml (:span.database-pending
                (:span (cond [(fx= here 0) (string-append (plural all "change") " in " connection)]
                             [(fx> all here) (format "~a, ~a in ~a" (plural here "change") all connection)]
                             [else (plural here "change")]))
                (database/look:button database/review:show "Review" "x" (format "Review the changes waiting in ~a  x" connection))
                (when (fx> here 0) (database/look:button database/editing:discard "Discard" "X" (format "Discard the changes to ~a  X" (database/table:name t))))))))) 

(define (%grid-bar g view)
  (let* ([t (database/grid:grid-table g)] [d (%definition-or-none (database/table:definition-name t))] [ready? (and (database/table:held t) #t)] [marks (and ready? (database/arranging:marks-text g))]
         [back (database/going:step-back-text g)] [hidden (length (database/grid:hidden g))] [row? (database/row:shown? g)])
    (database/look:bar d (database/table:connection-name t)
      (if back (database/look:icon-button database/going:go-back 'arrow-left back "M-,") '())
      (if d (database/look:connection-mark show-connection-menu d (database/table:connection-name t)) '())
      (database/look:title (database/going:object-text (database/table:schema t) (database/table:name t)))
      (if marks (database/look:text-button database/arranging:unmark-all marks "Unmark all  U") '())
      (cond
        [(database/editing:bar-part view) => database/look:bar-end]
        [(not ready?) '()]
        [(%waiting-on t) => values]
        [(database/table:changed-at t)
         => (lambda (at)
              (haml (:span.database-pending (:span (format "read before ~a at ~a" (database/table:changed-by t) (database/look:clock-text at))) (database/look:button database/arranging:refresh "Refresh" "g" "Read the rows again  g"))))]
        [else (database/look:about (database/look:text-button database/arranging:count-every-row (database/arranging:count-text g) "Count the rows  #"))])
      (if (and ready? (not (database/editing:editing? view)))
          (database/look:bar-end
            (%waiting-part t)
            (if (fx> hidden 0) (database/look:text-button database/arranging:show-columns-menu (format "~a hidden" hidden) "Columns  c") '())
            (database/look:actions
              (database/look:icon-button database/arranging:show-filter-menu (if (null? (database/table:terms t)) 'filter 'filter-filled) "Filter" "f")
              (haml (:span.database-minor
                      (database/look:icon-button database/arranging:show-columns-menu 'split-horizontal "Columns" "c")
                      (database/look:icon-button database/structure:show 'info "Structure" "i")))
              (database/look:icon-button database/row:toggle (if row? 'layout-sidebar-right 'layout-sidebar-right-off) (if row? "Hide the row view" "Show the row view") "V")
              (database/look:icon-button show-menu 'menu "Menu" "?")))
          '()))))

(define (%row-bar r view)
  (let* ([g (database/row:row-grid r)] [t (database/grid:grid-table g)] [d (%definition-or-none (database/table:definition-name t))])
    (database/look:bar d (database/table:connection-name t)
      (if (and d (eq? 'production (database/definitions:environment d))) (database/look:environment-tag d (database/table:connection-name t)) '())
      (database/look:title (database/row:title-text r))
      (database/look:bar-end
        (or (database/editing:bar-part view)
            (database/look:actions
              (database/look:icon-button previous-row-here 'chevron-up "Previous row" "p")
              (database/look:icon-button next-row-here 'chevron-down "Next row" "n")
              (database/look:icon-button show-row-menu 'menu "Menu" "?")
              (database/look:icon-button database/row:leave 'close "Back to the rows" "q")))))))

(define (%value-bar v view)
  (let* ([t (database/grid:grid-table (database/value:value-grid v))] [d (%definition-or-none (database/table:definition-name t))])
    (database/look:bar d (database/table:connection-name t)
      (if d (database/look:connection-mark show-connection-menu d (database/table:connection-name t)) '())
      (database/look:title (database/value:value-column v))
      (database/look:about (database/value:about-text v))
      (database/look:bar-end
        (if (database/value:editing? v)
            (list (database/look:button database/value:keep "Keep" "C-c C-c" "Keep it as a change that waits  C-c C-c" "database-primary")
                  (database/look:button database/value:leave-edit "Cancel" "C-c C-k" "Leave the value as it was  C-c C-k"))
            (database/look:button database/value:close "Close" "q" "Close  q"))))))

(define (%changes-bar p view)
  (let* ([subject (database/review:page-subject p)] [d (%definition-or-none (car subject))] [name (database/connecting:subject-text subject)])
    (database/look:bar d name
      (if d (database/look:connection-mark show-connection-menu d name) '())
      (database/look:title "Changes")
      (database/look:about (database/review:about-text p))
      (database/look:bar-end
        (database/review:apply-button p)
        (database/look:button database/review:leave "Go back" "q" "Go back  q")
        (database/look:actions (database/look:icon-button show-changes-menu 'menu "Menu" "?"))))))

(define (%structure-bar p view)
  (let ([d (%definition-or-none (database/structure:page-definition-name p))] [table? (and (database/structure:page-name p) (not (database/structure:page-object p)))])
    (database/look:bar d (database/structure:connection-name p)
      (if d (database/look:connection-mark show-connection-menu d (database/structure:connection-name p)) '())
      (if (database/structure:page-name p) (database/look:title (database/going:object-text (database/structure:page-schema p) (database/structure:page-name p))) '())
      (database/look:about (if (database/structure:page-name p) (database/structure:about-text p) (if d (database/look:host-text d) "")))
      (database/look:bar-end
        (database/look:actions
          (if table? (database/look:icon-button database/structure:show-rows 'table "Rows" "RET") '())
          (if (database/structure:page-name p) (database/look:icon-button database/structure:copy-definition 'copy "Copy the definition" "w") '())
          (database/look:icon-button database/structure:refresh 'refresh "Refresh" "g")
          (database/look:icon-button show-structure-menu 'menu "Menu" "?"))))))

(define (%transaction-state e buttons?)
  (let ([state (database/editor:transaction e)] [left (database/editor:seconds-left e)])
    (cond
      [(and (not state) (database/editor:loss e))
       => (lambda (l)
            (haml (:span.database-pending ([data-state "failed"])
                    (:span (cond [(database/editor:unsettled? l) "Not known yet whether it was committed"] [(database/editor:connected? e) "Connected anew"] [else "Not connected"])))))]
      [(not state) '()]
      [else
       (let ([count (string-append ", " (plural (transaction-count (database/editor:open-transaction e)) "statement"))] [ending? (and left (<= left database/editor:last-seconds) (not (database/runs:running e)))])
         (haml (:span.database-pending ([data-state (and (or ending? (eq? state 'failed)) "failed")])
                 (:span (if (eq? state 'failed) "Transaction failed" (string-append "In transaction" count))
                   (when ending? ". The server ends it in " (:b (format "~a:~2,'0d" (exact (floor (/ left 60))) (exact (floor (mod left 60)))))))
                 (when buttons? (database/results:transaction-buttons e)))))])))

(define (%editor-bar e)
  (let* ([d (database/editor:definition e)] [entry (database/runs:running e)])
    (database/look:bar d (database/editor:name e)
      (if d (database/look:connection-mark show-connection-menu d (database/editor:name e)) '())
      (%transaction-state e #t)
      (database/look:bar-end
        (cond
          [(not entry) (database/look:button database/running:run-statement "Run" "C-c C-c" "Run the statement at point or the region  C-c C-c")]
          [(database/runs:entry-stopping entry) (database/look:button database/results:stop "Stopping…" #f "The database was asked to stop. Again gives up the connection  C-c C-k")]
          [else (database/look:button database/results:stop "Stop" "C-c C-k" "Stop  C-c C-k")])
        (database/look:actions
          (database/look:icon-button database/plan:show 'list-tree "Plan" "C-c C-p")
          (database/look:icon-button database/history:insert 'history "History" "C-c M-p")
          (database/look:icon-button show-sql-menu 'menu "Menu" "C-c ?"))))))

(define (%plan-bar p)
  (let* ([subject (database/plan:subject p)] [d (database/definitions:named (car subject))] [name (database/connecting:subject-text subject)])
    (database/look:bar d name
      (if d (database/look:connection-mark show-connection-menu d name) '())
      (database/look:title "Plan")
      (haml (:span.database-pending (:span (database/plan:words p))))
      (database/look:about (database/plan:about-text p))
      (database/look:bar-end
        (if (database/plan:measured? p) (database/look:button database/plan:estimate "Estimate only" "e" "Estimate only  e") (database/look:button database/plan:measure "Run it and measure" "m" "Run it and measure  m"))
        (database/look:button database/plan:toggle-text (if (database/plan:text? p) "As steps" "As text") "t" "The database’s own text  t")
        (database/look:actions (database/look:icon-button show-plan-menu 'menu "Menu" "?"))))))

(define (%waiting-on t)
  (let ([w (database/table:waiting t)])
    (and w (database/look:waiting-long? (cdr w))
         (haml (:span.database-pending (:span (format "~a, ~a s" (car w) (exact (floor (database/look:seconds-since (cdr w))))))
                 (database/look:button database/arranging:stop "Stop" "C-c C-k" "Stop  C-c C-k"))))))

(define (%results-bar r view)
  (let* ([g (database/grid:in view)] [e (database/results:editor r)] [subject (database/results:subject r)] [d (database/definitions:named (car subject))] [name (database/connecting:subject-text subject)] [entry (database/runs:running e)])
    (database/look:bar d name
      (if d (database/look:connection-mark show-connection-menu d name) '())
      (database/look:title "Results")
      (if (or (database/results:kept? r) (database/results:left-behind? r)) '() (%transaction-state e #f))
      (or (and g (%waiting-on (database/grid:grid-table g))) '())
      (database/look:about (database/results:about-text r))
      (database/look:bar-end
        (if (and entry (not (database/results:kept? r)) (not (database/runs:entry-stopping entry))) (database/look:button database/results:stop "Stop" "C-c C-k" "Stop  C-c C-k") '())
        (database/look:actions
          (database/look:icon-button database/arranging:show-columns-menu 'split-horizontal "Columns" "c")
          (if (database/results:kept? r) '() (database/look:icon-button database/results:keep 'pin "Keep this result: the next run opens another" "l"))
          (database/look:icon-button show-results-menu 'menu "Menu" "?"))))))

(define (%untied-bar view)
  (and (memq sql:mode (modes:ancestry (modes:major-mode (views:buffer view))))
       (database/look:bar #f ""
         (database/look:text-button database/editor:choose-connection "Choose a connection…" "Choose a connection  C-c C-i")
         (database/look:bar-end (database/look:button database/running:run-statement "Run" "C-c C-c" "Run the statement at point or the region  C-c C-c")))))

(define (show-bar view)
  (cond
    [(database/results:in view) => (lambda (r) (%results-bar r view))]
    [(database/editor:in view) => %editor-bar]
    [(database/plan:in view) => %plan-bar]
    [(database/review:in view) => (lambda (p) (%changes-bar p view))]
    [(database/grid:in view) => (lambda (g) (%grid-bar g view))]
    [(database/row:in view) => (lambda (r) (%row-bar r view))]
    [(database/value:in view) => (lambda (v) (%value-bar v view))]
    [(database/structure:in view) => (lambda (p) (%structure-bar p view))]
    [else (%untied-bar view)]))

;;; What stands in the way, or lasts

(define (%read-only-text t)
  (let ([name (database/table:name t)])
    (case (relation-read-only (database/table:relation t))
      [(no-key) (list "Not editable." (format "~a has no primary key and no unique column that is never NULL, so a row cannot be told from its twin." name))]
      [(children) (list "Not editable." (format "Other tables inherit from ~a, and some of these rows are theirs." name))]
      [else #f])))

(define (%grid-strip g)
  (let* ([t (database/grid:grid-table g)] [c (%connection-of t)] [lost (and c (database/look:lost-session c))] [again (database/table:again-at t)])
    (cond
      [(not (database/table:held t)) #f]
      [(database/review:table-strip (database/table:subject t) (cons (database/table:schema t) (database/table:name t)) lost) => values]
      [(or lost (not c))
       (database/look:strip (if lost (format "Connection lost at ~a." (database/look:clock-text (database/session:since lost))) "Not connected.") (and lost 'failed)
         (haml (:span (format "These rows are as they were read at ~a." (database/look:clock-text (database/table:read-at t)))))
         (database/look:button database/arranging:refresh "Connect again" "g" "Connect again  g"))]
      [(and (eq? 'connecting (database/connections:state c)) (not again)) (database/look:strip "Connecting again…" #f)]
      [(database/going:filter-lost? g) (database/look:strip "The filter was not kept." #f)]
      [again (database/look:strip (format "Connected again at ~a." (database/look:clock-text again)) #f (haml (:span "These rows were read again.")))]
      [(%read-only-text t) => (lambda (text) (database/look:strip (car text) #f (haml (:span (cadr text)))))]
      [else #f])))

(define (show-strip view)
  (cond
    [(database/results:in view) #f]
    [(database/review:in view) (database/review:show-strip view)]
    [(database/grid:in view) => %grid-strip]
    [(database/editor:in view) => %editor-strip]
    [else #f]))

;; Nothing runs until the user goes on, since what was set may have said
;; which table a name means.
(define (%editor-strip e)
  (let ([l (database/editor:loss e)])
    (and l (not (database/editor:loss-transaction l))
         (database/look:strip (database/editor:loss-text e l) 'failed (database/look:button database/editor:choose-connection "Go on" "C-c C-i" "Go on without it  C-c C-i")))))

(define (%term-label t term)
  (if (and (eq? 'anywhere (term-operator term)) (eq? 'sqlite (database/table:dialect t)))
      (format "any column contains ~s" (term-value term))
      (database/going:terms-text t (list term))))

(define (show-terms view) (or (database/results:show-runs view) (%show-filter view)))

(define (%show-filter view)
  (let* ([g (database/grid:in view)] [t (and g (database/grid:grid-table g))] [terms (if t (database/table:terms t) '())])
    (and (pair? terms) (database/table:relation t)
         (haml
           (:span.database-terms
             (:span "where")
             (let loop ([terms terms] [i 0] [shown '()])
               (if (null? terms)
                   (reverse shown)
                   (loop (cdr terms) (fx+ i 1)
                     (cons
                       (haml
                         (when (fx> i 0) (:span "and"))
                         (:span.database-term
                           (:button ([type "button"] [tabindex "-1"] [title "Edit the condition  /"] [data-tuna-at (views:keymap-mark term-keymap (number->string i))])
                             (cell-text #f (%term-label t (car terms)) #f))
                           (:button ([type "button"] [tabindex "-1"] [aria-label "Remove this term"] [title "Remove this term. f k removes a column’s"] [data-tuna-at (views:keymap-mark remove-term-keymap (number->string i))])
                             (icons:icon 'close "×"))))
                       shown)))))))))

(tables:define-table term-keymap "Clicks on a term of a filter.")
(tables:define-table remove-term-keymap "Clicks on the cross of a filter's term.")

(ui:define-segment bar (show show-bar))
(ui:define-segment strip (show show-strip))
(ui:define-segment terms (show show-terms))
(ui:define-segment notices (show database/results:show-notices))

;;; Under the rows

(define (%foot g view) (and (not (database/table:result? (database/grid:grid-table g))) (%table-foot g)))

(define (%table-foot g)
  (let* ([t (database/grid:grid-table g)] [name (database/table:name t)])
    (define (failed first c)
      (apply database/look:notice first 'failed
        (append (if c (cons (database/look:paragraph (database/look:failure-text c)) (map database/look:paragraph (database/look:failure-lines c))) '())
          (list (database/look:buttons (database/look:button database/arranging:refresh "Try again" "g" "Try again  g") (database/look:button edit-connection "Edit the connection…" "@ e" "Edit the connection  @ e"))))))
    (cond
      [(memq (database/table:stage t) '(unread reading))
       (let ([seconds (database/look:seconds-since (database/table:since t))] [d (%definition-or-none (database/table:definition-name t))] [c (%connection-of t)])
         (and d (eq? 'reading (database/table:stage t)) (database/look:waiting-long? (database/table:since t))
              (database/look:notice (format "~a, ~a s" (if (and c (eq? 'connecting (database/connections:state c))) (string-append "Connecting to " (database/look:host-text d)) (string-append "Reading " name)) (exact (floor seconds))) #f
                (database/look:buttons (database/look:button database/arranging:stop "Stop" "C-c C-k" "Stop  C-c C-k")))))]
      [(eq? 'failed (database/table:stage t))
       (let ([c (database/table:problem t)])
         (if c
             (failed (if (and (failure? c) (memq (failure-kind c) '(lost password pooled))) (format "Not connected to ~a." (database/table:connection-name t)) (format "~a could not be read." name)) c)
             (database/look:notice "Stopped." #f (database/look:buttons (database/look:button database/arranging:refresh "Read the rows" "g" "Read the rows  g")))))]
      [(and (fx= 0 (database/table:count t)) (pair? (database/table:terms t)))
       (database/look:notice "No row matches." #f
         (haml (:p name " has " (let ([n (relation-estimate (database/table:relation t))]) (if n (about-rows n) "other rows")) ". The filter is " (:span.database-code (database/going:terms-text t (database/table:terms t)))))
         (database/look:buttons (database/look:button database/arranging:clear-filter "Clear the filter" "f K" "Clear the filter  f K") (database/look:button database/arranging:edit-condition "Edit it" "/" "Edit the condition  /")))]
      [(fx= 0 (database/table:count t)) (database/look:notice "No rows." #f (haml (:p name " is empty.")))]
      [(database/table:all-read? t) #f]
      [(database/table:full? t)
       (haml (:div.database-foot (plural (database/table:held-rows t) "row") " are held, so reading stops here. " (database/look:button database/arranging:read-on "Read on" "L" "Read on  L")))]
      [(database/table:more-after? t) (haml (:div.database-foot "More rows are read as you go down."))]
      [else #f])))

;;; Commands that need more than one part

(commands:define-command (next-row-here) "Shows the next row here." (commands:run database/row:act-on-rows "n"))
(commands:define-command (previous-row-here) "Shows the row before here." (commands:run database/row:act-on-rows "p"))
(commands:define-command (show-row-menu) "Shows what can be done with the row shown here." (commands:run database/row:act-on-rows "?"))

(commands:define-command (leave)
  "Leaves the rows and closes the view of the row."
  (let ([g (database/grid:here 'database:leave)])
    (database/row:hide! g)
    (layout:quit-view)))

(commands:define-command (copy-here [keys (keys:command-keys)])
  "Copies the region's text; with no region, copies as in the rows."
  (if (pair? (views:region-bounds (views:current)))
      (commands:run editing:kill-ring-save)
      (commands:run database/row:act-on-rows "w")))

;;; Menus

(transient:define-menu menu "What can be done with a table's rows." (title (lambda () (let ([g (database/grid:in (views:current))]) (if g (database/table:name (database/grid:grid-table g)) "Rows")))))
(transient:define-menu connection-menu "What can be done with a connection."
  (title (lambda ()
           (let* ([s (database/connecting:subject)] [d (and s (database/definitions:named (car s)))])
             (if d (format "~a, ~a" (database/connecting:subject-text s) (database/look:host-text d)) "Connection")))))
(transient:define-menu structure-menu "What can be done with the page about a table's structure." (title "Structure"))
(transient:define-menu tree-menu "What can be done in the tree of databases." (title "Databases"))
(transient:define-menu changes-menu "What can be done with the changes that wait." (title "Changes"))

(transient:define-menu transaction-menu "What can be done with the transaction of a SQL buffer." (title "Transaction"))
(transient:define-menu sql-menu "What can be done with SQL." (title "SQL"))
(transient:define-menu plan-menu "What can be done with the plan of a statement." (title "Plan"))
(transient:define-menu results-menu "What can be done with the results of SQL." (title "Results"))

(define (%here) (database/grid:in (views:current)))
(define (%row?) (let ([g (%here)]) (and g (database/grid:some-row? g))))
(define (%read?) (let ([g (%here)]) (and g (database/grid:relation g) #t)))
(define (%reference)
  (let ([g (%here)])
    (and g (database/grid:some-row? g)
         (let-values ([(i k) (database/grid:point-cell g (views:current))]) (database/table:foreign-key-of (database/grid:grid-table g) (database/grid:column-index g k))))))
(define (%back?) (let ([g (%here)]) (and g (database/going:step-back-text g) #t)))
(define (%more?) (let ([g (%here)]) (and g (database/grid:relation g) (not (database/table:all-read? (database/grid:grid-table g))))))
(define (%lost?) (let* ([g (%here)] [c (and g (%connection-of (database/grid:grid-table g)))]) (or (not c) (and (database/look:lost-session c) #t))))
(define (%marked?) (let ([g (%here)]) (and g (fx> (hashtable-size (database/table:marks (database/grid:grid-table g))) 0))))
(define (%shown-if predicate key text command) (transient:shown-if predicate (transient:command key text command)))
(define (%connection-text) (let ([s (database/connecting:subject)]) (if s (string-append (database/connecting:subject-text s) "…") "Connection…")))

(define (%subject-open?) (let ([s (database/connecting:subject)]) (and s (database/connecting:open-of s) #t)))
(define (%postgres?) (let* ([s (database/connecting:subject)] [d (and s (database/definitions:named (car s)))]) (and d (eq? 'postgres (database/definitions:kind d)))))

(define (%editor-here) (or (database/editor:in (views:current)) (let ([r (database/results:in (views:current))]) (and r (database/results:editor r)))))
(define (%transaction) (let ([e (%editor-here)]) (and e (database/editor:transaction e))))
(define (%no-transaction?) (not (%transaction)))
(define (%open?) (eq? 'open (%transaction)))
(define (%undoable?) (let ([e (%editor-here)]) (and e (database/editor:transaction e) (database/editor:undoable? e))))
(define (%savepoint?) (let ([e (%editor-here)]) (and e (pair? (database/editor:savepoints e)))))
(define (%running?) (let ([e (%editor-here)]) (and e (database/runs:running e) #t)))
(define (%several?) (let ([r (database/results:in (views:current))]) (and r (fx> (length (database/runs:run-entries (database/results:run r))) 1))))
(define (%message?) (and (database/results:message-here) #t))

(define (%connect-text) (if (%subject-open?) "Reconnect" "Connect"))
(commands:define-command (edit-connection)
  "Shows the form of the connection the current buffer is about."
  (let* ([s (or (database/connecting:subject) (error 'database:edit-connection "No connection is here"))])
    (commands:run database/tree:edit-connection (or (database/definitions:named (car s)) (error 'database:edit-connection "The connection is gone")))))
(commands:define-command (remove-connection)
  "Takes the connection the current buffer is about away, after asking."
  (let* ([s (or (database/connecting:subject) (error 'database:remove-connection "No connection is here"))])
    (database/tree:remove-connection! (database/definitions:named (car s)))))

(define (%table-page?) (let ([p (database/structure:in (views:current))]) (and p (database/structure:page-name p) (not (database/structure:page-object p)))))

(define (%tree-row) (let ([v (views:current)]) (and v (eq? (views:buffer v) (database/tree:buffer)) (ui:tree-row-at v))))
(define (%on? . kinds) (lambda () (let ([row (%tree-row)]) (and row (memq (car (ui:tree-row-key row)) kinds) #t))))
(define %on-object? (%on? 'object 'column))
(define %on-connection? (%on? 'connection))

(commands:define-command (show-menu)
  "Shows what can be done with the rows."
  (transient:show! menu))
(commands:define-command (show-structure-menu) "Shows what can be done with the page." (transient:show! structure-menu))
(commands:define-command (show-changes-menu) "Shows what can be done with the changes that wait." (transient:show! changes-menu))
(commands:define-command (changes-menu-clicked [event (keys:command-event)])
  "Shows the changes' menu where the button was pressed."
  (%menu-at (database/look:turn-to! (keys:event-start event)) changes-menu))

;; Writing to production

;; Those whose buffers database/connecting:subject knows the connection of.
(define %connection-modes
  (list sql:mode database/grid:mode database/results:mode database/plan:mode database/row:mode database/value:mode
        database/structure:mode database/review:mode database/tree:mode))

(define (%subject-connection) (let ([s (database/connecting:subject)]) (and s (database/connecting:open-of s))))
(define (%subject-production?) (let* ([s (database/connecting:subject)] [d (and s (database/definitions:named (car s)))]) (and d (eq? 'production (database/definitions:environment d)))))
(define (%writes-on?) (let ([s (database/connecting:subject)]) (and s (database/look:writes-on? (database/definitions:named (car s)) (database/connecting:subject-text s)))))
(define (%writes-text) (if (%writes-on?) "Turn writes off" "Turn writes on…"))

;; Its sessions are made anew, which ends what is open on them.
(commands:define-command (toggle-writes)
  "Lets statements and changes write to the production connection the current buffer is about, after asking, or stops them from it."
  (let* ([s (or (database/connecting:subject) (error 'database:toggle-writes "No connection is here"))] [name (database/connecting:subject-text s)])
    (unless (%subject-production?) (error 'database:toggle-writes (format "~a is not production, and may be written to" name)))
    (cond
      [(%writes-on?)
       (when (database/connecting:may-leave? s "Turn writes off" #f)
         (database/connections:set-read-only! (%subject-connection) #t)
         (ask:message (format "~a is read-only again" name)))]
      [(ask:yes-or-no? (format "~a is production. Let statements and changes write to it? " name))
       (when (database/connecting:may-leave? s "Turn writes on" #f)
         (database/connections:set-read-only! (database/connecting:connect! s) #f)
         (ask:message (format "~a may be written to. Each write asks first" name)))])))
(commands:define-command (show-tree-menu) "Shows what can be done in the tree." (transient:show! tree-menu))

(commands:define-command (show-transaction-menu) "Shows what can be done with the transaction." (transient:show! transaction-menu))
(commands:define-command (show-sql-menu) "Shows what can be done with SQL." (transient:show! sql-menu))
(commands:define-command (show-plan-menu) "Shows what can be done with the plan." (transient:show! plan-menu))
(commands:define-command (show-results-menu) "Shows what can be done with the results." (transient:show! results-menu))
(commands:define-command (results-menu-clicked [event (keys:command-event)])
  "Shows what can be done with the results, at the cell where the button was pressed."
  (let ([view (database/moving:turn-to-cell! event)]) (%menu-at view results-menu)))

(define (%menu-at view menu) (views:with-view view (transient:call-at view (views:point view) (lambda () (transient:show! menu)))))

(commands:define-command (menu-clicked [event (keys:command-event)])
  "Shows what can be done with the cell, the region or the marked rows where the button was pressed."
  (let ([view (database/moving:turn-to-cell! event)]) (%menu-at view menu)))
(commands:define-command (structure-menu-clicked [event (keys:command-event)])
  "Shows the page's menu where the button was pressed."
  (%menu-at (database/look:turn-to! (keys:event-start event)) structure-menu))
(commands:define-command (tree-menu-clicked [event (keys:command-event)])
  "Shows the menu of the row of the tree where the button was pressed."
  (%menu-at (database/look:turn-to! (keys:event-start event)) tree-menu))

(define (%note-changed session)
  (for-each
    (lambda (g)
      (let* ([t (database/grid:grid-table g)] [c (%connection-of t)])
        (when (and c (eq? c (database/connections:of session))) (database/table:note-changed! t "the file changed"))))
    (database/grid:all)))

(define (%bind-keys! keymap . keys+command)
  (let ([command (car (last-pair keys+command))]) (for-each (lambda (key) (keys:bind! keymap key command)) (list-head keys+command (fx- (length keys+command) 1)))))
(define (%note-written e words)
  (for-each
    (lambda (g) (let ([t (database/grid:grid-table g)]) (when (equal? (database/editor:editor-subject e) (cons (database/table:definition-name t) (database/table:database t))) (database/table:note-changed! t (string-append "your " words)))))
    (database/grid:all)))

(define-syntax %bind!
  (syntax-rules () [(_ keymap (key-or-command ...) ...) (begin (%bind-keys! keymap key-or-command ...) ...)]))

(define (%mouse-key? key) (let ([n (string-length key)]) (and (fx> n 3) (char=? #\> (string-ref key (fx- n 1))) (char-numeric? (string-ref key (fx- n 2))))))
(define %own-in-row '("<down>" "<up>" "RET" "M-." "v" "q" "M-," "#" "e"))

(define (%editable?)
  (let ([g (%here)]) (and g (database/grid:relation g) (not (database/editing:table-refusal (database/grid:grid-table g))))))
(define (%editable-row?) (and (%editable?) (%row?)))
(define (%value-here ok?)
  (and (%editable-row?)
       (let ([g (%here)])
         (let-values ([(i k) (database/grid:point-cell g (views:current))])
           (ok? (database/grid:grid-table g) i (database/grid:column-index g k))))))
(define (%here-waiting)
  (let ([g (%here)]) (if g (length (database/waiting:changes (database/table:subject (database/grid:grid-table g)))) 0)))
(define (%change-here?)
  (let ([g (%here)])
    (and g (database/grid:some-row? g)
         (let-values ([(i k) (database/grid:point-cell g (views:current))]) (and (database/table:change-at (database/grid:grid-table g) i) #t)))))

(define (%page-here) (database/review:in (views:current)))
(define (%question-here?)
  (let* ([p (%page-here)] [c (and p (database/connecting:open-of (database/review:page-subject p)))])
    (and c (database/saving:open-question c) #t)))
(define (%changes-here?) (let ([p (%page-here)]) (and p (pair? (database/waiting:changes (database/review:page-subject p))))))
(transient:add! menu "Go"
  (%shown-if %row? "RET" "Row view" database/row:enter)
  (%shown-if %row? "v" "Whole value" database/value:show)
  (%shown-if %reference "M-." (lambda () (let ([k (%reference)]) (string-append "Referenced row in " (if k (foreign-key-other-table k) "")))) database/going:follow)
  (%shown-if %row? "r" "Rows that reference this one…" database/going:list-references)
  (%shown-if %back? "M-," (lambda () (or (let ([g (%here)]) (and g (database/going:step-back-text g))) "Back")) database/going:go-back)
  (transient:command "j" "Column…" database/arranging:go-to-column)
  (transient:command "J" "Table…" database/connecting:go-to-table)
  (transient:command "i" "Structure" database/structure:show)
  (transient:command "z" "SQL buffer" database/editor:show-buffer)
  (transient:command "q" "Leave" leave))
(transient:add! menu "View"
  (transient:command "s" "Sort by this column" database/arranging:sort)
  (transient:command "S" "Sort by it too" database/arranging:sort-too)
  (transient:command "f" "Filter…" database/arranging:show-filter-menu)
  (transient:command "/" "Condition as SQL" database/arranging:edit-condition)
  (transient:command "C-s" "Search the rows read" isearch:forward)
  (transient:command "c" "Columns…" database/arranging:show-columns-menu)
  (transient:command "V" (lambda () (let ([g (%here)]) (if (and g (database/row:shown? g)) "Hide the row view" "Show the row view"))) database/row:toggle)
  (transient:command "#" "Count the rows" database/arranging:count-every-row)
  (%shown-if %more? "L" "Read on" database/arranging:read-on)
  (transient:command "g" (lambda () (if (%lost?) "Connect again" "Refresh")) database/arranging:refresh))
(transient:add! menu "Edit"
  (%shown-if (lambda () (%value-here database/editing:value-editable?)) "e" "Edit the value" database/editing:edit)
  (%shown-if (lambda () (%value-here database/editing:null-settable?)) "N" "Set NULL" database/editing:set-null)
  (%shown-if %editable? "+" "New row" database/editing:new-row)
  (%shown-if %editable-row? "C" "Duplicate the row" database/editing:duplicate)
  (%shown-if %editable-row? "d" (lambda () (let* ([g (%here)] [n (if g (hashtable-size (database/table:marks (database/grid:grid-table g))) 0)] [r (and g (database/grid:rectangle g (views:current)))])
                                             (cond [(fx> n 0) (format "Flag ~a for deletion" (plural n "row"))] [r (format "Flag ~a for deletion" (plural (fx+ 1 (fx- (vector-ref r 1) (vector-ref r 0))) "row"))] [else "Flag the row for deletion"])))
    database/editing:flag)
  (%shown-if %change-here? "u" "Put it back" database/editing:unmark-or-put-back)
  (%shown-if (lambda () (fx> (%here-waiting) 0)) "C-/" "Undo the last change" database/editing:undo-change)
  (%shown-if (lambda () (fx> (%here-waiting) 0)) "x" (lambda () (format "Review ~a…" (plural (%here-waiting) "change"))) database/review:show)
  (%shown-if (lambda () (let ([g (%here)]) (and g (let ([t (database/grid:grid-table g)]) (pair? (database/waiting:table-changes (database/table:subject t) (database/table:schema t) (database/table:name t)))))))
             "X" "Discard this table’s changes…" database/editing:discard))
(transient:add! menu "Marks"
  (%shown-if %row? "m" "Mark" database/arranging:mark)
  (%shown-if %marked? "u" "Unmark" database/arranging:unmark)
  (%shown-if %marked? "U" "Unmark all" database/arranging:unmark-all)
  (%shown-if %row? "t" "Mark the others instead" database/arranging:mark-others))
(transient:add! menu "Copy"
  (%shown-if %row? "w" database/copying:copy-text database/copying:copy)
  (%shown-if %row? "W" "Copy as…" database/copying:copy-as)
  (%shown-if %read? "E" "Export…" database/copying:export))
(transient:add! menu "Connection" (transient:command "@" %connection-text show-connection-menu))

(transient:add! connection-menu "Connection"
  (transient:command "r" %connect-text database/connecting:reconnect)
  (%shown-if %subject-open? "d" "Disconnect" database/connecting:disconnect)
  (%shown-if %subject-production? "w" %writes-text toggle-writes)
  (transient:command "e" "Edit…" edit-connection)
  (transient:command "D" "Remove…" remove-connection)
  (transient:command "H" "Clear its history of SQL…" database/history:clear))
(transient:add! connection-menu "Go"
  (transient:command "j" "Table…" database/connecting:go-to-table)
  (%shown-if %postgres? "l" "Other database…" database/connecting:open-database)
  (transient:command "+" "New connection…" database/tree:add-connection))
(transient:add! connection-menu "Connection"
  (%shown-if %subject-production? "w" %writes-text toggle-writes))
(transient:add! connection-menu "Go"
  (transient:command "z" "SQL buffer" database/editor:show-buffer))
(transient:add! transaction-menu "Transaction"
  (%shown-if %no-transaction? "b" "Begin" database/results:begin-transaction)
  (%shown-if %open? "c" "Commit" database/results:commit)
  (%shown-if %transaction "k" "Roll back" database/results:roll-back))
(transient:add! transaction-menu "Savepoint"
  (%shown-if %open? "s" "Set one" database/results:set-savepoint)
  (%shown-if %savepoint? "r" "Back to one" database/results:return-to-savepoint)
  (%shown-if %undoable? "z" "Undo this statement only" database/results:undo-statement))
(transient:add! sql-menu "Run"
  (transient:command "C-c" "Statement or region" database/running:run-statement)
  (transient:command "C-b" "Whole buffer" database/running:run-buffer)
  (%shown-if %running? "C-k" "Stop" database/results:stop))
(transient:add! sql-menu "Run" (transient:command "C-p" "Plan, not run" database/plan:show))
(transient:add! sql-menu "Go"
  (transient:command "C-z" "Results" database/running:show-results)
  (transient:command "M-p" "History…" database/history:insert)
  (transient:command "M-." "Table or function named here" database/names:go-to-name)
  (transient:command "C-l t" "Structure of what is named here" database/names:show-structure)
  (transient:command "C-l a" "Tree of databases" show-tree))
(transient:add! sql-menu "Connection"
  (transient:command "C-i" "Choose or connect again…" database/editor:choose-connection)
  (transient:command "C-t" "Transaction…" show-transaction-menu)
  (transient:command "@" %connection-text show-connection-menu))
(transient:add! plan-menu "Plan"
  (transient:command "m" "Run it and measure" database/plan:measure)
  (transient:command "e" "Estimate only" database/plan:estimate)
  (transient:command "t" (lambda () (let ([p (database/plan:in (views:current))]) (if (and p (database/plan:text? p)) "As steps" "As text"))) database/plan:toggle-text)
  (transient:command "TAB" "Hide or show the steps under it" database/plan:toggle-step)
  (transient:command "w" "Copy as text" database/plan:copy))
(transient:add! plan-menu "Go"
  (transient:command "C-z" "The SQL" database/running:show-results)
  (transient:command "q" "Leave" layout:quit-view))
(transient:add! results-menu "Statements"
  (%shown-if %several? "M-n" "Next statement" database/results:next-entry)
  (%shown-if %several? "M-p" "Statement before" database/results:previous-entry)
  (transient:command "g" "Run it again" database/results:run-again)
  (%shown-if %running? "C-k" "Stop" database/results:stop)
  (transient:command "l" "Keep this result" database/results:keep))
(transient:add! results-menu "Go"
  (%shown-if %reference "M-." (lambda () (let ([k (%reference)]) (string-append "This row in " (if k (foreign-key-other-table k) "")))) database/going:follow)
  (%shown-if %row? "v" "Whole value" database/value:show)
  (transient:command "C-z" "The SQL" database/running:show-results)
  (transient:command "q" "Leave" layout:quit-view))
(transient:add! results-menu "View"
  (%shown-if %row? "c" "Columns…" database/arranging:show-columns-menu)
  (%shown-if %row? "C-s" "Search the rows" isearch:forward))
(transient:add! results-menu "Copy"
  (%shown-if %row? "w" database/copying:copy-text database/copying:copy)
  (%shown-if %row? "W" "Copy as…" database/copying:copy-as)
  (%shown-if (lambda () (and (not (%row?)) (%message?))) "W" "Copy the message" database/results:copy-message)
  (%shown-if %row? "E" "Export…" database/copying:export))
(transient:add! results-menu "Connection"
  (transient:command "C-t" "Transaction…" show-transaction-menu)
  (transient:command "@" %connection-text show-connection-menu))
(transient:add! changes-menu "Change"
  (%shown-if %changes-here? "RET" "Go to the row" database/review:go-to-row)
  (%shown-if %changes-here? "k" "Drop" database/review:drop)
  (%shown-if %changes-here? "M-p" "Run it earlier" database/review:run-earlier)
  (%shown-if %changes-here? "M-n" "Run it later" database/review:run-later))
(transient:add! changes-menu "All"
  (%shown-if %changes-here? "C-c C-c" "Apply" database/review:apply-changes)
  (transient:command "C-/" "Undo" database/review:undo-act)
  (%shown-if %changes-here? "X" "Discard all…" database/review:discard-all)
  (transient:command "q" "Go back" database/review:leave))
(transient:add! changes-menu "Not known"
  (%shown-if %question-here? "g" "Ask again" database/review:ask-again)
  (%shown-if %question-here? "o" "Go on without knowing" database/review:go-on))
(transient:add! changes-menu "Connection" (transient:command "@" %connection-text show-connection-menu))
(transient:add! structure-menu "Go"
  (transient:command "RET" "Rows" database/structure:open-here)
  (transient:command "i" "Structure of the table named here" database/structure:show-table-here)
  (transient:command "j" "Table…" database/connecting:go-to-table)
  (transient:command "q" "Leave" layout:quit-view))
(transient:add! structure-menu "View"
  (transient:command "TAB" "Show or hide the section" ui:section-toggle)
  (transient:command "w" "Copy the definition" database/structure:copy-definition)
  (transient:command "g" "Refresh" database/structure:refresh))
(transient:add! structure-menu "Connection" (transient:command "@" %connection-text show-connection-menu))
(transient:add! tree-menu "Go"
  (transient:command "RET" "Open" database/tree:open-row)
  (%shown-if %on-object? "i" "Structure" database/tree:show-structure)
  (transient:command "j" "Table…" database/connecting:go-to-table))
(transient:add! tree-menu "Tree"
  (transient:command "TAB" "Open or close the branch" ui:tree-toggle)
  (transient:command "S-TAB" "Close all, or open all" ui:tree-cycle-all)
  (transient:command "g" "Refresh" database/tree:refresh))
(transient:add! tree-menu "Connection"
  (transient:command "+" "New…" database/tree:add-connection)
  (%shown-if %on-connection? "e" "Edit…" database/tree:edit-connection)
  (%shown-if %on-connection? "D" "Remove…" database/tree:remove-connection)
  (transient:command "@" "Reconnect, other database…" show-connection-menu))

(tables:set! header-line:segments bar (header-line:staying 50 database/look:bar-line))
(tables:set! header-line:segments strip (header-line:staying 50 database/look:strip-line))
(tables:set! header-line:segments terms (header-line:staying 50 database/look:terms-line))
(tables:set! header-line:segments notices (header-line:staying 50 database/look:notices-line))
(tables:set! mode-icons:icons mode '(interface database))
(hooks:add! database/grid:feet %foot)
(hooks:add! database/connecting:subjects (lambda (view) (let ([p (database/review:in view)]) (and p (database/review:page-subject p)))))
(hooks:add! database/form:saved %show-saved)
(hooks:add! database/form:renamed database/editor:rename!)
(hooks:add! database/form:renamed database/history:rename!)
(hooks:add! database/session:data-changed %note-changed)
(hooks:add! database/runs:written %note-written)
(hooks:add! database/runs:defined database/names:note-defined!)
(hooks:add! files:content-visitors %visit-content)
(hooks:add! database/structure:connection-editors (lambda (d) (commands:run database/tree:edit-connection d)))

(%bind! database/grid:keymap
  ("C-n" "<down>" "n" "SPC" database/moving:next-row) ("C-p" "<up>" "p" "S-SPC" database/moving:previous-row)
  ("C-f" "<right>" database/moving:next-cell) ("C-b" "<left>" database/moving:previous-cell)
  ("TAB" database/moving:tab-forward) ("S-TAB" database/moving:tab-backward)
  ("C-a" "<home>" database/moving:first-cell) ("C-e" "<end>" database/moving:last-cell)
  ("C-v" "<next>" database/moving:page-down) ("M-v" "<prior>" database/moving:page-up)
  ("M-<" "<" database/moving:first-row) ("M->" ">" database/moving:last-row)
  ("RET" database/row:enter) ("V" database/row:toggle) ("v" database/value:show)
  ("M-." database/going:follow) ("M-," database/going:go-back) ("r" database/going:list-references)
  ("j" database/arranging:go-to-column) ("J" database/connecting:go-to-table) ("i" database/structure:show)
  ("s" database/arranging:sort) ("S" database/arranging:sort-too)
  ("f" database/arranging:show-filter-menu) ("/" database/arranging:edit-condition) ("M-s f" database/arranging:filter-by-search)
  ("c" database/arranging:show-columns-menu) ("{" database/arranging:narrow) ("}" database/arranging:widen)
  ("#" database/arranging:count-every-row) ("L" database/arranging:read-on) ("g" database/arranging:refresh)
  ("m" database/arranging:mark) ("t" database/arranging:mark-others) ("u" database/editing:unmark-or-put-back) ("U" database/arranging:unmark-all)
  ("e" database/editing:edit) ("N" database/editing:set-null) ("+" database/editing:new-row) ("C" database/editing:duplicate) ("d" database/editing:flag)
  ("X" database/editing:discard) ("C-/" database/editing:undo-change) ("x" database/review:show)
  ("w" database/copying:copy) ("W" database/copying:copy-as) ("E" database/copying:export) ("z" database/editor:show-buffer) ("@" show-connection-menu) ("?" "h" show-menu) ("q" leave) ("C-c C-k" database/arranging:stop)
  ("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" database/moving:select-cell)
  ("<mouse-1>" "<triple-mouse-1>" keys:ignore) ("<double-mouse-1>" database/editing:edit-clicked) ("<drag-mouse-1>" database/moving:select-cells)
  ("<down-mouse-3>" keys:ignore) ("<mouse-3>" menu-clicked))
(keys:remap! database/grid:keymap editing:kill-ring-save database/copying:copy)
(keys:remap! database/grid:keymap undo:undo database/editing:undo-change)
(%bind! database/grid:reference-keymap ("<mouse-1>" "<double-mouse-1>" database/going:follow-clicked))
(%bind! database/row:edit-keymap ("<mouse-1>" "<double-mouse-1>" database/editing:edit-clicked))
(database/look:ignore-presses! database/row:edit-keymap)
(%bind! term-keymap ("<mouse-1>" database/arranging:edit-condition-clicked))
(%bind! remove-term-keymap ("<mouse-1>" database/arranging:remove-term-clicked))
(for-each database/look:ignore-presses! (list term-keymap remove-term-keymap))
(for-each
  (lambda (binding)
    (let ([key (car binding)])
      (unless (or (member key %own-in-row) (tables:table? (cdr binding)) (%mouse-key? key))
        (keys:bind! database/row:keymap key database/row:act-on-rows))))
  (keys:bindings database/grid:keymap))
(%bind! database/row:keymap
  ("<down>" "C-n" database/row:next-field) ("<up>" "C-p" database/row:previous-field) ("M-." database/row:follow) ("v" database/row:read-value)
  ("RET" database/editing:edit-or-list) ("e" database/editing:edit) ("<double-mouse-1>" database/editing:edit-clicked)
  ("M-," "M-s f" database/row:act-on-rows) ("#" database/row:count-here) ("q" database/row:leave) ("w" copy-here)
  ("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" database/row:select-field) ("<mouse-3>" keys:ignore))
(%bind! database/review:keymap ("o" database/review:go-on) ("?" "h" show-changes-menu) ("<mouse-3>" changes-menu-clicked) ("<down-mouse-3>" keys:ignore) ("@" show-connection-menu))
(%bind! database/value:keymap ("q" database/value:close) ("w" database/value:copy) ("@" show-connection-menu))
(%bind! database/structure:keymap
  ("RET" database/structure:open-here) ("n" database/structure:next-line) ("p" database/structure:previous-line) ("i" database/structure:show-table-here) ("w" database/structure:copy-definition) ("j" "J" database/connecting:go-to-table) ("@" show-connection-menu)
  ("?" "h" show-structure-menu) ("<mouse-3>" structure-menu-clicked) ("<down-mouse-3>" keys:ignore) ("g" database/structure:refresh))
(%bind! database/tree:keymap
  ("RET" database/tree:open-row) ("j" "J" database/connecting:go-to-table) ("+" database/tree:add-connection) ("e" database/tree:edit-connection) ("D" database/tree:remove-connection)
  ("i" database/tree:show-structure) ("z" database/editor:show-buffer) ("g" database/tree:refresh) ("@" show-connection-menu) ("?" "h" show-tree-menu))
(%bind! database/tree:object-keymap ("<mouse-3>" tree-menu-clicked) ("<down-mouse-3>" keys:ignore) ("RET" "<mouse-1>" "<double-mouse-1>" database/tree:open-row))
(%bind! database/tree:row-keymap ("<mouse-3>" tree-menu-clicked) ("<down-mouse-3>" keys:ignore))
(%bind! database/form:keymap
  ("TAB" "RET" "<down>" "C-n" database/form:next-field) ("S-TAB" "<up>" "C-p" database/form:previous-field)
  ("<right>" database/form:choose-next) ("<left>" database/form:choose-previous) ("SPC" database/form:choose-or-type)
  ("C-c C-c" database/form:save) ("C-c C-t" database/form:test) ("C-c C-k" database/form:cancel) ("<down-mouse-1>" database/form:select-place))
(for-each
  (lambda (key) (keys:bind! database/results:keymap key (cdr (assoc key (keys:bindings database/grid:keymap)))))
  '("C-n" "<down>" "n" "SPC" "C-p" "<up>" "p" "S-SPC" "C-f" "<right>" "C-b" "<left>" "TAB" "S-TAB" "C-a" "<home>" "C-e" "<end>" "C-v" "<next>" "M-v" "<prior>" "M-<" "<" "M->" ">"
    "M-." "M-," "v" "c" "{" "}" "w" "@" "<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" "<mouse-1>" "<double-mouse-1>" "<triple-mouse-1>" "<drag-mouse-1>" "<down-mouse-3>"))
(keys:remap! database/results:keymap editing:kill-ring-save database/copying:copy)
(%bind! database/results:keymap
  ("RET" database/results:open-row) ("M-n" database/results:next-entry) ("M-p" database/results:previous-entry) ("l" database/results:keep) ("g" database/results:run-again) ("W" database/copying:copy-as) ("E" database/copying:export) ("?" "h" show-results-menu)
  ("C-c C-t" show-transaction-menu) ("C-c C-k" database/copying:stop) ("C-c C-z" database/running:show-results) ("C-c C-i" database/results:choose-connection) ("<mouse-3>" results-menu-clicked))
(%bind! database/plan:keymap
  ("m" database/plan:measure) ("e" database/plan:estimate) ("t" database/plan:toggle-text) ("TAB" "RET" database/plan:toggle-step) ("w" database/plan:copy) ("C-c C-k" database/plan:stop) ("C-c C-z" database/running:show-results)
  ("n" editing:next-logical-line) ("p" editing:previous-logical-line) ("@" show-connection-menu) ("?" "h" show-plan-menu))
(keys:remap! database/plan:keymap editing:next-line editing:next-logical-line)
(keys:remap! database/plan:keymap editing:previous-line editing:previous-logical-line)
(%bind! sql:keymap
  ("C-c C-p" database/plan:show)
  ("C-c C-c" database/running:run-statement) ("C-c C-b" database/running:run-buffer) ("C-c C-k" database/results:stop) ("C-c C-t" show-transaction-menu) ("C-c C-z" database/running:show-results)
  ("C-c C-l a" show-tree) ("C-c C-l t" database/names:show-structure) ("C-c M-p" database/history:insert) ("C-c C-i" database/editor:choose-connection) ("C-c ?" show-sql-menu))
(for-each (lambda (key) (keys:bind! database/grid:result-head-keymap key database/arranging:columns-menu-clicked)) '("<mouse-1>" "<mouse-3>"))
(%bind! keymap ("+" database/tree:add-connection) ("o" open-file) ("RET" show-tree))
;; Facts lie in columns, among which a page cannot tell what is under a
;; place in the text.
(keys:remap! database/structure:keymap editing:next-line editing:next-logical-line)
(keys:remap! database/structure:keymap editing:previous-line editing:previous-logical-line)
(keys:remap! database/form:keymap editing:move-beginning-of-line database/form:beginning-of-field)
(keys:remap! database/form:keymap editing:move-end-of-line database/form:end-of-field)
(keys:remap! database/tree:keymap buffers:revert-buffer database/tree:refresh)

(for-each (lambda (command) (tables:set! commands:command-modes command (list database/grid:mode database/results:mode)))
  (list database/arranging:choose-columns database/arranging:fit-width database/arranging:freeze-columns
        database/arranging:hide-column database/arranging:show-all-columns database/copying:copy-csv
        database/copying:copy-insert database/copying:copy-json database/copying:copy-markdown
        database/copying:copy-update database/copying:export-csv database/copying:export-insert
        database/copying:export-json database/copying:export-markdown database/copying:export-tsv))
(for-each (lambda (command) (tables:set! commands:command-modes command (list database/grid:mode)))
  (list database/arranging:clear-filter database/arranging:filter-by-value database/arranging:filter-contains
        database/arranging:filter-equal database/arranging:filter-less database/arranging:filter-more
        database/arranging:filter-not-null database/arranging:filter-null database/arranging:filter-one-of
        database/arranging:filter-other database/arranging:filter-same database/arranging:remove-column-terms
        database/arranging:unmark))
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list database/arranging:columns-menu-clicked database/arranging:edit-condition-clicked
        database/arranging:finish-choosing database/arranging:leave-choosing database/arranging:mark-clicked
        database/arranging:next-choice database/arranging:previous-choice database/arranging:remove-term-clicked
        database/arranging:sort-clicked database/arranging:sort-clicked-too database/arranging:toggle-choice
        database/arranging:turn-all-on database/form:choose-clicked database/going:follow-clicked
        database/look:press database/moving:drag-cells database/plan:toggle-clicked
        database/results:choose-clicked database/running:run-clicked tree-menu-clicked))
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list database/connecting:disconnect database/connecting:open-database database/connecting:reconnect
        database/history:clear add-connection database))
(for-each (lambda (command) (tables:set! commands:command-modes command (list sql:mode database/results:mode)))
  (list database/results:begin-transaction database/results:commit database/results:return-to-savepoint
        database/results:roll-back database/results:set-savepoint database/results:undo-statement))
(for-each (lambda (command) (tables:set! commands:command-modes command (list database/results:mode)))
  (list database/results:copy-message database/results:go-to-error))
(tables:set! commands:command-modes database/review:apply-alone (list database/review:mode))
(for-each (lambda (command) (tables:set! commands:command-modes command %connection-modes))
  (list database/review:ask-here database/review:go-on-here database/review:stop-here edit-connection
        remove-connection toggle-writes))
(for-each (lambda (command) (tables:set! commands:command-modes command (list database/row:mode)))
  (list database/row:list-here next-row-here previous-row-here show-row-menu))
(for-each (lambda (command) (tables:set! commands:command-modes command (list database/structure:mode)))
  (list database/structure:edit-connection database/structure:go-to-table database/structure:show-rows))
