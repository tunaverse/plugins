#!tuna
(plugin (database going))
(import (buffers) (document) (views) (layout) (ask) (commands) (keys) (jump-history) (hooks) (saved)
        (database shown) (database driver) (database catalogue) (database terms) (database statement) (database definitions) (database connections) (database session)
        (database pages) (database table) (database grid) (database look))

(define %self (current-owner))

;;; The buffer of each table

;; What names an open table and whether its rows were filtered, kept so
;; that its buffer is there again after a restart; nothing is read until a
;; view draws it. A filter holds values of the database, so it is not kept.
(saved:define-saved open-tables '()
  (lambda (v)
    (and (list? v)
         (for-all (lambda (t) (and (list? t) (= (length t) 5) (string? (car t)) (or (not (cadr t)) (string? (cadr t))) (string? (caddr t)) (string? (cadddr t)) (boolean? (list-ref t 4)))) v))))

;; The grids that had a filter before a restart, each with whether rows
;; have been read for it since.
(define %filters-lost (make-weak-eq-hashtable))

(define (filter-lost? g) (eq-hashtable-contains? %filters-lost g))

(define (%filtered? g)
  (or (pair? (database/table:terms (database/grid:grid-table g))) (eq? 'unread (eq-hashtable-ref %filters-lost g #f))))

(define (%name-of g)
  (let ([t (database/grid:grid-table g)]) (list (database/table:definition-name t) (database/table:database t) (database/table:schema t) (database/table:name t))))

(define (%keep-open!)
  (let ([now (map (lambda (g) (append (%name-of g) (list (%filtered? g)))) (database/grid:all))])
    (unless (equal? now (open-tables)) (saved:set! open-tables now))))

(define (%note-filter t what)
  (when (eq? what 'replaced)
    (let ([g (find (lambda (g) (eq? t (database/grid:grid-table g))) (database/grid:all))])
      (when g
        (if (and (eq? 'unread (eq-hashtable-ref %filters-lost g #f)) (null? (database/table:terms t)))
            (eq-hashtable-set! %filters-lost g 'read)
            (eq-hashtable-delete! %filters-lost g))
        (%keep-open!)))))

;; The buffers of one row and of Changes are not made again, so a view that
;; showed one would be blank after a restart unless another stood in under
;; its name.
(saved:define-saved open-panes '()
  (lambda (v)
    (define (text-or-none? x) (or (not x) (string? x)))
    (and (list? v)
         (for-all (lambda (p) (and (list? p) (= (length p) 5) (string? (car p)) (string? (cadr p)) (for-all text-or-none? (cddr p)))) v))))

(define (note-pane! b definition-name database schema name)
  (let ([pane (list (buffers:name b) definition-name database schema name)])
    (unless (member pane (open-panes))
      (saved:set! open-panes (cons pane (remp (lambda (p) (string=? (car p) (car pane))) (open-panes)))))))

(define %stand-ins (make-weak-eq-hashtable))

(define (%forget-pane! name)
  (let ([others (remp (lambda (p) (string=? (car p) name)) (open-panes))])
    (unless (= (length others) (length (open-panes))) (saved:set! open-panes others))))

(define (%grid-for pane)
  (let-values ([(name definition database schema table) (apply values pane)])
    (cond
      [(not (database/definitions:named definition)) #f]
      [table (table-grid definition database schema table)]
      [else (find (lambda (g) (equal? (list definition database) (list-head (%name-of g) 2))) (database/grid:all))])))

(define (%replace-pane! view b)
  (let* ([g (%grid-for (eq-hashtable-ref %stand-ins b #f))] [rows (and g (database/grid:grid-buffer g))]
         [elsewhere? (and rows (exists (lambda (other) (not (eq? other view))) (views:showing rows)))]
         [node (and (or elsewhere? (not rows)) (layout:view-node view))])
    (cond
      [(and node (not (layout:deletion-refusal node))) (layout:delete-part! node)]
      [rows (views:set-buffer! view rows)]
      [else (views:with-view view (layout:quit-view))])
    ;; views:showing still counts the view of a part that was just deleted.
    (unless (exists (lambda (other) (and (memq other (layout:views)) (eq? b (views:buffer other)))) (views:showing b))
      (buffers:kill! b))))

(define (%replace-when-drawn view b)
  (when (and (eq-hashtable-ref %stand-ins b #f) (memq view (views:showing b)))
    (call-as-owner %self
      (lambda ()
        (spawn-task
          (lambda (restore)
            (when (and (buffers:live? b) (memq view (layout:views)) (eq? b (views:buffer view)))
              (%replace-pane! view b))))))))

(define (%stand-in! pane)
  (call-as-owner %self
    (lambda ()
      (unless (buffers:find (car pane))
        (let ([b (buffers:make (car pane) "")])
          (buffers:set-silent! b #t)
          (eq-hashtable-set! %stand-ins b pane))))))

;; A stand-in that the layout does not show would stay empty among the
;; buffers.
(define %stand-ins-checked? #f)

(define (%drop-unshown ended)
  (unless %stand-ins-checked?
    (set! %stand-ins-checked? #t)
    (vector-for-each (lambda (b) (when (and (buffers:live? b) (null? (views:showing b))) (buffers:kill! b))) (hashtable-keys %stand-ins)))
  (ended))

(define (main-schema? schema) (and (member schema '("public" "main")) #t))
(define (object-text schema name) (if (main-schema? schema) name (string-append schema "." name)))

(define (%find-grid name) (find (lambda (g) (equal? name (%name-of g))) (database/grid:all)))

(define (table-grid definition-name database schema name)
  (let ([key (list definition-name database schema name)])
    (or (%find-grid key)
        (call-as-owner %self
          (lambda ()
            (let* ([t (database/table:make definition-name database schema name)]
                   [text (string-append (database/table:connection-name t) ":" (object-text schema name))]
                   [g (database/grid:make-buffer (buffers:free-name text) t)])
              (%keep-open!)
              g))))))

(define (%forget-killed b)
  (%forget-pane! (buffers:name b))
  (when (database/grid:of b) (%keep-open!)))

(define (forget-tables! definition-name)
  (for-each
    (lambda (g) (when (string=? definition-name (database/table:definition-name (database/grid:grid-table g))) (buffers:kill! (database/grid:grid-buffer g))))
    (database/grid:all)))

;; The failure is said where the rows would stand.
(define (%read-when-drawn view b)
  (let ([g (database/grid:of b)])
    (when (and g (eq? 'unread (database/table:stage (database/grid:grid-table g))) (memq view (views:showing b)))
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (restore (lambda () (%first-read! g))))))))))

(define (%first-read! g)
  (let ([t (database/grid:grid-table g)])
    (when (eq? 'unread (database/table:stage t))
      (guard (c [#t (void)])
        (database/table:read! t 'first (database/grid:remembered-order t) '())))))

(define (%tick-while-reading t what)
  (define (waited-for?) (or (eq? 'reading (database/table:stage t)) (and (database/table:waiting t) #t)))
  (when (and (eq? what 'about) (waited-for?)) (database/look:tick-while! waited-for?)))

;; Whether a view still shows the rows a command began in. The user goes on
;; working while a server is slow, and an answer that comes then is for the
;; table alone: his point, his place and the echo area are about something
;; else by then.
(define (shows? view g) (and (memq view (layout:views)) (eq? (views:buffer view) (database/grid:grid-buffer g))))

(define (read-now! g)
  (let ([t (database/grid:grid-table g)])
    (when (memq (database/table:stage t) '(unread failed))
      (database/table:read! t 'first (database/grid:remembered-order t) '()))))

(define (needs-connection! t)
  (let ([c (database/table:connection t)])
    (when (or (not c) (not (memq c (database/connections:all))) (database/look:lost-session c))
      (error 'database (format "Not connected to ~a. g connects again" (database/table:connection-name t))))))

;;; Rows and what they are called

(define (key-text t key)
  (let ([relation (database/table:relation t)])
    (if (and (database/table:named-row? key) (relation-key relation))
        (let loop ([parts (relation-key relation)] [key key] [text ""])
          (if (null? parts)
              text
              (loop (cdr parts) (cdr key)
                (string-append text (if (string=? text "") "" ", ") (key-part-name (car parts)) " " (whole-text #f (car key))))))
        #f)))

(define (row-text g i)
  (or (and (database/grid:some-row? g) (key-text (database/grid:grid-table g) (database/table:row-key (database/grid:grid-table g) i))) "the row"))

(define (dialect-of t) (if (eq? 'sqlite (database/table:dialect t)) sqlite-dialect postgres-dialect))

(define (term-texts t terms) (database/table:texts-of (dialect-of t) (database/table:relation t) terms))
(define (terms-text t terms) (database/table:terms-text (dialect-of t) (database/table:relation t) terms))

;;; The way back

(define-record-type %place (sealed #t) (fields grid key column order terms))

(define (%place-at g position)
  (let ([t (database/grid:grid-table g)] [row? (database/grid:some-row? g)])
    (let-values ([(i k) (database/grid:cell-at g position)])
      (make-%place g (and row? (database/table:row-key t i)) (and row? (field-name (database/grid:field g k))) (database/table:order t) (database/table:terms t)))))

;; from is where the step began, to the place the other table was at
;; before it, or #f, and depth how many places jump-history held once it
;; had this one: the two records are one way back, and an entry whose
;; place jump-history has dropped goes too.
(define-record-type %step (sealed #t) (fields from to depth sorted?))

(define %steps '())

(define (%depth) (length (jump-history:places)))

;; Another result may have taken a result's place in its buffer.
(define (%still-there? g) (and (buffers:live? (database/grid:grid-buffer g)) (eq? g (database/grid:of (database/grid:grid-buffer g)))))

(define (%live-steps)
  (let ([n (%depth)])
    (set! %steps
      (or (memp (lambda (s) (and (fx<= (%step-depth s) n) (%still-there? (%place-grid (%step-from s))))) %steps) '()))
    %steps))

(define (step-back g)
  (let ([steps (%live-steps)])
    (and (pair? steps) (fx= (%step-depth (car steps)) (%depth))
         (eq? g (%place-grid (or (%step-to (car steps)) (%step-from (car steps)))))
         (car steps))))

;; How many places jump-history held once the user had come to a table from
;; a buffer that is no table, which M-, leads back to while it holds as
;; many.
(define %arrivals (make-weak-eq-hashtable))
(define (note-arrival! g) (eq-hashtable-set! %arrivals g (%depth)))

(define (%came-from g)
  (let ([places (jump-history:places)]) (and (pair? places) (eqv? (length places) (eq-hashtable-ref %arrivals g #f)) (caar places))))

(define (step-back-text g)
  (cond
    [(step-back g)
     => (lambda (s)
          (let ([from (%step-from s)])
            (if (%step-sorted? s)
                (string-append "Back to " (or (key-text (database/grid:grid-table g) (%place-key from)) "the row"))
                (string-append "Back to " (database/table:name (database/grid:grid-table (%place-grid from)))))))]
    [(%came-from g) => (lambda (b) (string-append "Back to " (buffers:name b)))]
    [else #f]))

(define (place-of g view) (%place-at g (views:point view)))

;; After the rows were sorted: the row left is worth going back to, but
;; for the first one, and for one that only an earlier sort had come to.
(define (note-sorting! g view left first?)
  (let ([last (step-back g)])
    (unless (or first? (not (%place-key left)) (and last (%step-sorted? last)))
      (jump-history:push! (views:buffer view) (views:point view) view)
      (set! %steps (cons (make-%step left left (%depth) #t) (%live-steps))))))

(define (%same-arrangement? t p) (and (equal? (%place-order p) (database/table:order t)) (equal? (%place-terms p) (database/table:terms t))))

(define (%column-place g name)
  (let ([index (and name (relation-column-index (database/grid:relation g) name))]) (or (and index (database/grid:place-of-column g index)) 0)))

(define (%restore! p view)
  (let* ([g (%place-grid p)] [t (database/grid:grid-table g)] [key (%place-key p)])
    (unless (and (%same-arrangement? t p) (or (not key) (database/table:row-index t key)))
      (database/table:read! t (if (database/table:named-row? key) (list key) 'first) (%place-order p) (%place-terms p)))
    (let ([i (or (and key (database/table:row-index t key)) 0)] [k (%column-place g (%place-column p))])
      (cond
        [(not view) (database/grid:leave-at! g i k)]
        [(shows? view g) (database/grid:go! g view i k)]))))

(commands:define-command (go-back)
  "Goes back to where the last key was followed or the rows were sorted, in the order and with the filter they had; else to a place left in these rows, if any."
  (let* ([g (database/grid:in (views:current))] [s (and g (step-back g))] [places (jump-history:places)])
    ;; Another buffer would take the letters meant as commands here.
    (when (and g (not s) (not (%came-from g)) (not (and (pair? places) (eq? (caar places) (database/grid:grid-buffer g)))))
      (error 'database/going:go-back "Nothing to go back to"))
    (jump-history:go-back)
    (when s
      (set! %steps (cdr %steps))
      (when (and (%step-to s) (not (%step-sorted? s))) (%put-back-elsewhere! (%step-to s)))
      (let ([view (layout:selected-view)])
        (%restore! (%step-from s) view)
        (when (shows? view (%place-grid (%step-from s))) (%centre! view))))))

;; The other table goes back to how it was, unseen, so what its server
;; says of it is no part of going back.
(define (%put-back-elsewhere! p)
  (unless (%same-arrangement? (database/grid:grid-table (%place-grid p)) p)
    (call-as-owner %self
      (lambda ()
        (spawn-task
          (lambda (restore)
            (guard (c [#t (void)]) (%restore! p #f))))))))

;;; Going to a table

(define (show-grid! g)
  (layout:switch-to-buffer (database/grid:grid-buffer g))
  (layout:selected-view))

(define (open-table! definition-name database schema name)
  (let ([g (table-grid definition-name database schema name)])
    (show-grid! g)
    g))

(define (visit-table! definition-name database schema name)
  (let* ([view (views:current)] [from (database/grid:in view)] [g (table-grid definition-name database schema name)])
    (if (and from (not (eq? from g)) (eq? 'ready (database/table:stage (database/grid:grid-table from))))
        (let ([place (%place-at from (views:point view))] [to (%place-left g)])
          (show-grid! g)
          (set! %steps (cons (make-%step place to (%depth) #f) (%live-steps))))
        (show-grid! g))
    g))

(define (go-to-column! g view index)
  (let ([k (database/grid:place-of-column g index)])
    (unless k
      (let ([name (field-name (relation-column (database/grid:relation g) index))])
        (database/grid:hide! g (remove name (database/grid:hidden g)))))
    (let-values ([(i old) (database/grid:point-cell g view)])
      (database/grid:go! g view i (or (database/grid:place-of-column g index) 0)))))

(define (%place-left g)
  (if (eq? 'ready (database/table:stage (database/grid:grid-table g)))
      (let ([v (find values (views:showing (database/grid:grid-buffer g)))])
        (%place-at g (if v (views:point v) (views:last-point (database/grid:grid-buffer g)))))
      (make-%place g #f #f (database/grid:remembered-order (database/grid:grid-table g)) '())))

;; The other table is read before the user leaves where he is: should that
;; fail, he is there still. read gets its grid and reads what is to be seen;
;; arrive gets the grid too, and returns the row and the column to stand at
;; and what to say. For a user who has gone elsewhere meanwhile the table
;; waits there unshown.
(define (%step-to! who schema name read arrive)
  (let* ([view (views:current)] [g (database/grid:here who)] [t (database/grid:grid-table g)] [from (%place-at g (views:point view))])
    (needs-connection! t)
    (let* ([other (table-grid (database/table:definition-name t) (database/table:database t) schema name)] [to (%place-left other)])
      (database/table:while-waiting t (string-append "Looking in " name) (lambda () (read other)))
      (let-values ([(i k centre? text) (arrive other)])
        (cond
          [(and (shows? view g) (eq? view (layout:selected-view)))
           (when (eq? g other) (jump-history:push! (views:buffer view) (views:point view) view))
           (show-grid! other)
           (set! %steps (cons (make-%step from to (%depth) #f) (%live-steps)))
           (let ([view (layout:selected-view)])
             (database/grid:go! other view i k)
             (when centre? (%centre! view)))
           (ask:message (string-append text ". M-, goes back"))]
          [else
           (database/grid:leave-at! other i k)
           (ask:message (string-append text ", in " (buffers:name (database/grid:grid-buffer other))))])))))

(define (%centre! view) (views:place! view (views:point view) (views:edge center)))

(define (%key-values t names i)
  (map (lambda (name) (database/table:value t i (relation-column-index (database/table:relation t) name))) names))

(define (%stored-values t names i)
  (map (lambda (name) (database/table:stored t i (relation-column-index (database/table:relation t) name))) names))

(define (%need-row g who)
  (unless (database/grid:some-row? g) (error who (format "~a has no row here" (database/table:name (database/grid:grid-table g))))))

;; index counts the table's columns.
(define (follow-key! who index)
  (let* ([g (database/grid:here who)] [t (database/grid:grid-table g)] [key (database/table:foreign-key-of t index)]
         [name (field-name (relation-column (database/grid:relation g) index))])
    (unless key (error who (format "~a references no other table" name)))
    (%need-row g who)
    (let*-values ([(i k) (database/grid:point-cell g (views:current))]
                  [(given) (values (database/table:given-at t i index))]
                  [(found-values) (values (%key-values t (foreign-key-columns key) i))]
                  [(terms) (values (and (not given) (for-all real-value? found-values) (reference-terms key found-values)))])
      (cond
        [given (%step-to-new! who key given)]
        [(not terms)
         (error who (format "~a is ~a here" name (let ([v (database/table:value t i index)]) (cond [(not v) "NULL"] [(symbol? v) (symbol->string v)] [else "not known"]))))]
        [else
      (let ([found #f] [off ""])
        (%step-to! who (foreign-key-other-schema key) (foreign-key-other-table key)
                        (lambda (other)
                          (let ([ot (database/grid:grid-table other)])
                            (set! found (database/table:find-key ot terms))
                            (unless (database/table:row-index ot found)
                              (let ([order (if (database/table:held ot) (database/table:order ot) (database/grid:remembered-order ot))])
                                (unless (or (database/table:read! ot (list found) order (database/table:terms ot)) (null? (database/table:terms ot)))
                                  (database/table:read! ot (list found) order '())
                                  (set! off ". Its filter hid the row and is off until you go back"))))))
          (lambda (other)
            (values (or (database/table:row-index (database/grid:grid-table other) found) 0) (%column-place other (car (foreign-key-other-columns key))) #t
              (format "~a: ~a~a" (foreign-key-other-table key) (terms-text (database/grid:grid-table other) terms) off)))))]))))

(define (%step-to-new! who key id)
  (%step-to! who (foreign-key-other-schema key) (foreign-key-other-table key)
    (lambda (other)
      (let ([ot (database/grid:grid-table other)])
        (unless (database/table:row-index ot (list 'new id))
          (database/table:read! ot 'first (database/grid:remembered-order ot) '()))))
    (lambda (other)
      (values (or (database/table:row-index (database/grid:grid-table other) (list 'new id)) 0) (%column-place other (car (foreign-key-other-columns key))) #t
        (format "The new row of ~a" (foreign-key-other-table key))))))

(define (list-referrers! who key)
  (let* ([g (database/grid:here who)] [t (database/grid:grid-table g)])
    (%need-row g who)
    (let*-values ([(i k) (database/grid:point-cell g (views:current))]
                  [(terms) (values (and (not (database/table:new-row t i)) (referrer-terms key (%stored-values t (foreign-key-other-columns key) i))))])
      (unless terms
        (error who (if (database/table:new-row t i) "This row is not in the table yet, so no row references it"
                       (format "~a is NULL here, so no row references this one" (car (foreign-key-other-columns key))))))
      (%step-to! who (foreign-key-schema key) (foreign-key-table key)
                      (lambda (other)
                        (let ([ot (database/grid:grid-table other)]) (database/table:read! ot 'first (database/grid:remembered-order ot) terms)))
        (lambda (other)
          (values 0 (%column-place other (car (foreign-key-columns key))) #f
            (format "Rows of ~a where ~a" (foreign-key-table key) (terms-text (database/grid:grid-table other) terms))))))))

(define %referrers (make-weak-eq-hashtable))

(define (referrers-known t) (eq-hashtable-ref %referrers (database/table:relation t) #f))

(define (referrers t)
  (let ([relation (database/table:relation t)])
    (or (referrers-known t)
        (let ([found (database/session:call (database/connections:lookups (database/table:connection t)) #f
                       (lambda (link tell) (read-referrers link (database/table:schema t) (database/table:name t))))])
          (eq-hashtable-set! %referrers relation found)
          found))))

(define (count-referrers key values)
  (lambda (link tell)
    (let ([relation (read-relation link (foreign-key-schema key) (foreign-key-table key))])
      (count-rows link (make-selection relation '() (referrer-terms key values))))))

(define (stored-values t names i) (%stored-values t names i))

(commands:define-command (list-references)
  "Lists the rows of another table that reference the row at point."
  (let* ([g (database/grid:here 'database/going:list-references)] [t (database/grid:grid-table g)])
    (%need-row g 'database/going:list-references)
    (needs-connection! t)
    (let ([keys (referrers t)])
      (cond
        [(null? keys) (error 'database/going:list-references (format "No table references ~a" (database/table:name t)))]
        [(null? (cdr keys)) (list-referrers! 'database/going:list-references (car keys))]
        [else
         (let-values ([(i k) (database/grid:point-cell g (views:current))])
           (list-referrers! 'database/going:list-references
             (ask:choice (format "Rows that reference ~a of ~a: " (row-text g i) (database/table:name t))
               (map (lambda (key) (vector (object-text (foreign-key-schema key) (foreign-key-table key)) key (join-names (foreign-key-columns key)))) keys))))]))))

(define (join-names names) (fold-left (lambda (text name) (string-append text ", " name)) (car names) (cdr names)))

(commands:define-command (follow)
  "Goes to the row that the foreign key at point references, in its own table."
  (let* ([g (database/grid:here 'database/going:follow)])
    (%need-row g 'database/going:follow)
    (let-values ([(i k) (database/grid:point-cell g (views:current))])
      (follow-key! 'database/going:follow (database/grid:column-index g k)))))

(commands:define-command (follow-clicked [event (keys:command-event)])
  "Goes to the row that the foreign key whose arrow was clicked references."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)])
    (layout:select! view)
    (views:set-point! view (views:posn-point posn))
    (views:with-view view (follow))))

(hooks:add! views:drawn-ranges-changed %read-when-drawn)
(hooks:add! views:drawn-ranges-changed %replace-when-drawn)
(hooks:add! database/table:changed %tick-while-reading)
(hooks:add! database/table:changed %note-filter)
(hooks:add! buffers:killed %forget-killed)

(for-each
  (lambda (kept)
    (when (database/definitions:named (car kept))
      (let ([g (apply table-grid (list-head kept 4))])
        (when (list-ref kept 4) (eq-hashtable-set! %filters-lost g 'unread)))))
  (open-tables))
(%keep-open!)
(for-each %stand-in! (open-panes))
(advice-add! batch-ended %drop-unshown)
