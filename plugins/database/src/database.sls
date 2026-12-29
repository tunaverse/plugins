#!tuna
(plugin database)
(import (buffers) (document) (views) (layout) (layout-split) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (transient) (isearch) (kill-ring) (editing) (clipboard) (files) (ask)
        (icons) (ui) (header-line) (haml) (jump-history) (undo)
        (database shown) (database driver) (database catalogue) (database definitions) (database connections) (database session)
        (only (database terms) term-operator term-value)
        (database table) (database grid) (database look) (database going) (database moving) (database arranging) (database row) (database value)
        (database structure) (database connecting) (database form) (database tree))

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

(define (%grid-bar g view)
  (let* ([t (database/grid:grid-table g)] [d (%definition-or-none (database/table:definition-name t))] [ready? (and (database/table:held t) #t)] [marks (and ready? (database/arranging:marks-text g))]
         [back (database/going:step-back-text g)] [hidden (length (database/grid:hidden g))] [row? (database/row:shown? g)])
    (database/look:bar d
      (if back (database/look:icon-button database/going:go-back 'arrow-left back "M-,") '())
      (if d (database/look:connection-mark show-connection-menu d (database/table:connection-name t)) '())
      (database/look:title (database/going:object-text (database/table:schema t) (database/table:name t)))
      (if marks (database/look:text-button database/arranging:unmark-all marks "Unmark all  U") '())
      (cond
        [(not ready?) '()]
        [(let ([w (database/table:waiting t)]) (and w (database/look:waiting-long? (cdr w)) w))
         => (lambda (w)
              (haml (:span.database-pending (:span (format "~a, ~a s" (car w) (exact (floor (database/look:seconds-since (cdr w)))))) (database/look:button database/arranging:stop "Stop" "C-c C-k" "Stop  C-c C-k"))))]
        [(database/table:changed-at t)
         => (lambda (at)
              (haml (:span.database-pending (:span "read before the file changed at " (database/look:clock-text at)) (database/look:button database/arranging:refresh "Refresh" "g" "Read the rows again  g"))))]
        [else (database/look:about (database/look:text-button database/arranging:count-every-row (database/arranging:count-text g) "Count the rows  #"))])
      (if ready?
          (database/look:bar-end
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
  (let* ([g (database/row:row-grid r)] [d (%definition-or-none (database/table:definition-name (database/grid:grid-table g)))])
    (database/look:bar d
      (if (and d (eq? 'production (database/definitions:environment d))) (database/look:environment-tag d #t) '())
      (database/look:title (database/row:title-text r))
      (database/look:bar-end
        (database/look:actions
          (database/look:icon-button previous-row-here 'chevron-up "Previous row" "p")
          (database/look:icon-button next-row-here 'chevron-down "Next row" "n")
          (database/look:icon-button database/row:leave 'close "Back to the rows" "q"))))))

(define (%value-bar v view)
  (let* ([t (database/grid:grid-table (database/value:value-grid v))] [d (%definition-or-none (database/table:definition-name t))])
    (database/look:bar d
      (if d (database/look:connection-mark show-connection-menu d (database/table:connection-name t)) '())
      (database/look:title (database/value:value-column v))
      (database/look:about (database/value:about-text v))
      (database/look:bar-end (database/look:button database/value:close "Close" "q" "Close  q")))))

(define (%structure-bar p view)
  (let ([d (%definition-or-none (database/structure:page-definition-name p))] [table? (and (database/structure:page-name p) (not (database/structure:page-object p)))])
    (database/look:bar d
      (if d (database/look:connection-mark show-connection-menu d (database/structure:connection-name p)) '())
      (if (database/structure:page-name p) (database/look:title (database/going:object-text (database/structure:page-schema p) (database/structure:page-name p))) '())
      (database/look:about (if (database/structure:page-name p) (database/structure:about-text p) (if d (database/look:host-text d) "")))
      (database/look:bar-end
        (database/look:actions
          (if table? (database/look:icon-button database/structure:show-rows 'table "Rows" "RET") '())
          (if (database/structure:page-name p) (database/look:icon-button database/structure:copy-definition 'copy "Copy the definition" "w") '())
          (database/look:icon-button database/structure:refresh 'refresh "Refresh" "g")
          (database/look:icon-button show-structure-menu 'menu "Menu" "?"))))))

(define (show-bar view)
  (cond
    [(database/grid:in view) => (lambda (g) (%grid-bar g view))]
    [(database/row:in view) => (lambda (r) (%row-bar r view))]
    [(database/value:in view) => (lambda (v) (%value-bar v view))]
    [(database/structure:in view) => (lambda (p) (%structure-bar p view))]
    [else #f]))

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
      [(or lost (not c))
       (database/look:strip (if lost (format "Connection lost at ~a." (database/look:clock-text (database/session:since lost))) "Not connected.") (and lost 'failed)
         (haml (:span (format "These rows are as they were read at ~a." (database/look:clock-text (database/table:read-at t)))))
         (database/look:button database/arranging:refresh "Connect again" "g" "Connect again  g"))]
      [(and (eq? 'connecting (database/connections:state c)) (not again)) (database/look:strip "Connecting again…" #f)]
      [(database/going:filter-lost? g) (database/look:strip "The filter was not kept." #f)]
      [again (database/look:strip (format "Connected again at ~a." (database/look:clock-text again)) #f (haml (:span "These rows were read again.")))]
      [(%read-only-text t) => (lambda (text) (database/look:strip (car text) #f (haml (:span (cadr text)))))]
      [else #f])))

(define (show-strip view) (let ([g (database/grid:in view)]) (and g (%grid-strip g))))

(define (%term-label t term)
  (if (and (eq? 'anywhere (term-operator term)) (eq? 'sqlite (database/table:dialect t)))
      (format "any column contains ~s" (term-value term))
      (database/going:terms-text t (list term))))

(define (show-terms view)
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

;;; Under the rows

(define (%foot g view)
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
       (haml (:div.database-foot (plural (database/table:count t) "row") " are held, so reading stops here. " (database/look:button database/arranging:read-on "Read on" "L" "Read on  L")))]
      [(database/table:more-after? t) (haml (:div.database-foot "More rows are read as you go down."))]
      [else #f])))

;;; Commands that need more than one part

(commands:define-command (next-row-here) "Shows the next row here." (commands:run database/row:act-on-rows "n"))
(commands:define-command (previous-row-here) "Shows the row before here." (commands:run database/row:act-on-rows "p"))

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

(define (%here) (database/grid:in (views:current)))
(define (%row?) (let ([g (%here)]) (and g (database/grid:some-row? g))))
(define (%reference)
  (let ([g (%here)])
    (and g (database/grid:some-row? g)
         (let-values ([(i k) (database/grid:point-cell g (views:current))]) (database/table:foreign-key-of (database/grid:grid-table g) (database/grid:column-index g k))))))
(define (%back?) (let ([g (%here)]) (and g (database/going:step-back g) #t)))
(define (%more?) (let ([g (%here)]) (and g (database/grid:relation g) (not (database/table:all-read? (database/grid:grid-table g))))))
(define (%lost?) (let* ([g (%here)] [c (and g (%connection-of (database/grid:grid-table g)))]) (or (not c) (and (database/look:lost-session c) #t))))
(define (%marked?) (let ([g (%here)]) (and g (fx> (hashtable-size (database/table:marks (database/grid:grid-table g))) 0))))
(define (%shown-if predicate key text command) (transient:shown-if predicate (transient:command key text command)))
(define (%connection-text) (let ([s (database/connecting:subject)]) (if s (string-append (database/connecting:subject-text s) "…") "Connection…")))

(define (%subject-open?) (let ([s (database/connecting:subject)]) (and s (database/connecting:open-of s) #t)))
(define (%postgres?) (let* ([s (database/connecting:subject)] [d (and s (database/definitions:named (car s)))]) (and d (eq? 'postgres (database/definitions:kind d)))))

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
(commands:define-command (show-tree-menu) "Shows what can be done in the tree." (transient:show! tree-menu))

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
        (when (and c (eq? c (database/connections:of session))) (database/table:note-changed! t))))
    (database/grid:all)))

(define (%bind-keys! keymap . keys+command)
  (let ([command (car (last-pair keys+command))]) (for-each (lambda (key) (keys:bind! keymap key command)) (list-head keys+command (fx- (length keys+command) 1)))))
(define-syntax %bind!
  (syntax-rules () [(_ keymap (key-or-command ...) ...) (begin (%bind-keys! keymap key-or-command ...) ...)]))

(define (%mouse-key? key) (let ([n (string-length key)]) (and (fx> n 3) (char=? #\> (string-ref key (fx- n 1))) (char-numeric? (string-ref key (fx- n 2))))))
(define %own-in-row '("<down>" "<up>" "RET" "M-." "v" "q" "M-," "#"))

(transient:add! menu "Go"
  (%shown-if %row? "RET" "Row view" database/row:enter)
  (%shown-if %row? "v" "Whole value" database/value:show)
  (%shown-if %reference "M-." (lambda () (let ([k (%reference)]) (string-append "Referenced row in " (if k (foreign-key-other-table k) "")))) database/going:follow)
  (%shown-if %row? "r" "Rows that reference this one…" database/going:list-references)
  (%shown-if %back? "M-," (lambda () (or (let ([g (%here)]) (and g (database/going:step-back-text g))) "Back")) database/going:go-back)
  (transient:command "j" "Column…" database/arranging:go-to-column)
  (transient:command "J" "Table…" database/connecting:go-to-table)
  (transient:command "i" "Structure" database/structure:show)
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
(transient:add! menu "Marks"
  (%shown-if %row? "m" "Mark" database/arranging:mark)
  (%shown-if %row? "u" "Unmark" database/arranging:unmark)
  (%shown-if %marked? "U" "Unmark all" database/arranging:unmark-all)
  (%shown-if %row? "t" "Mark the others instead" database/arranging:mark-others))
(transient:add! menu "Copy" (%shown-if %row? "w" database/arranging:copy-text database/arranging:copy))
(transient:add! menu "Connection" (transient:command "@" %connection-text show-connection-menu))

(transient:add! connection-menu "Connection"
  (transient:command "r" %connect-text database/connecting:reconnect)
  (%shown-if %subject-open? "d" "Disconnect" database/connecting:disconnect)
  (transient:command "e" "Edit…" edit-connection)
  (transient:command "D" "Remove…" remove-connection))
(transient:add! connection-menu "Go"
  (transient:command "j" "Table…" database/connecting:go-to-table)
  (%shown-if %postgres? "l" "Other database…" database/connecting:open-database)
  (transient:command "+" "New connection…" database/tree:add-connection))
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
(tables:set! mode-icons:icons mode '(interface database))
(hooks:add! database/grid:feet %foot)
(hooks:add! database/form:saved %show-saved)
(hooks:add! database/session:data-changed %note-changed)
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
  ("m" database/arranging:mark) ("t" database/arranging:mark-others) ("u" database/arranging:unmark) ("U" database/arranging:unmark-all)
  ("w" database/arranging:copy) ("@" show-connection-menu) ("?" "h" show-menu) ("q" leave) ("C-c C-k" database/arranging:stop)
  ("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" database/moving:select-cell)
  ("<mouse-1>" "<double-mouse-1>" "<triple-mouse-1>" keys:ignore) ("<drag-mouse-1>" database/moving:select-cells)
  ("<down-mouse-3>" keys:ignore) ("<mouse-3>" menu-clicked))
(keys:remap! database/grid:keymap editing:kill-ring-save database/arranging:copy)
(%bind! database/grid:reference-keymap ("<mouse-1>" "<double-mouse-1>" database/going:follow-clicked))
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
  ("<down>" "C-n" database/row:next-field) ("<up>" "C-p" database/row:previous-field) ("RET" "M-." database/row:follow) ("v" database/row:read-value)
  ("M-," "M-s f" database/row:act-on-rows) ("#" database/row:count-here) ("q" database/row:leave) ("w" copy-here)
  ("<down-mouse-1>" database/row:select-field) ("<mouse-3>" keys:ignore))
(%bind! database/value:keymap ("q" database/value:close) ("w" database/value:copy) ("@" show-connection-menu))
(%bind! database/structure:keymap
  ("RET" database/structure:open-here) ("n" database/structure:next-line) ("p" database/structure:previous-line) ("i" database/structure:show-table-here) ("w" database/structure:copy-definition) ("j" "J" database/connecting:go-to-table) ("@" show-connection-menu)
  ("?" "h" show-structure-menu) ("<mouse-3>" structure-menu-clicked) ("<down-mouse-3>" keys:ignore) ("g" database/structure:refresh))
(%bind! database/tree:keymap
  ("RET" database/tree:open-row) ("j" "J" database/connecting:go-to-table) ("+" database/tree:add-connection) ("e" database/tree:edit-connection) ("D" database/tree:remove-connection)
  ("i" database/tree:show-structure) ("g" database/tree:refresh) ("@" show-connection-menu) ("?" "h" show-tree-menu))
(%bind! database/tree:object-keymap ("<mouse-3>" tree-menu-clicked) ("<down-mouse-3>" keys:ignore) ("RET" "<mouse-1>" "<double-mouse-1>" database/tree:open-row))
(%bind! database/tree:row-keymap ("<mouse-3>" tree-menu-clicked) ("<down-mouse-3>" keys:ignore))
(%bind! database/form:keymap
  ("TAB" "RET" "<down>" "C-n" database/form:next-field) ("S-TAB" "<up>" "C-p" database/form:previous-field)
  ("<right>" database/form:choose-next) ("<left>" database/form:choose-previous) ("SPC" database/form:choose-or-type)
  ("C-c C-c" database/form:save) ("C-c C-t" database/form:test) ("C-c C-k" database/form:cancel) ("<down-mouse-1>" database/form:select-place))
(%bind! keymap ("+" database/tree:add-connection) ("o" open-file) ("RET" show-tree))
;; Facts lie in columns, among which a page cannot tell what is under a
;; place in the text.
(keys:remap! database/structure:keymap editing:next-line editing:next-logical-line)
(keys:remap! database/structure:keymap editing:previous-line editing:previous-logical-line)
(keys:remap! database/form:keymap editing:move-beginning-of-line database/form:beginning-of-field)
(keys:remap! database/form:keymap editing:move-end-of-line database/form:end-of-field)
(keys:remap! database/tree:keymap buffers:revert-buffer database/tree:refresh)
