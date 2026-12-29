#!tuna
(plugin (database review))
(import (buffers) (document) (views) (layout) (layout-split) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (undo) (files) (ask) (ui) (haml) (icons) (jump-history) (faces) (ending)
        (only (sql scanner) scan-tokens token-type token-start token-end token-word)
        (database shown) (database driver) (database statement) (database catalogue) (database definitions) (database connections) (database session)
        (database pages) (database changes) (database reached) (database writing) (database measured) (database waiting) (database saving)
        (database table) (database grid) (database look) (database going) (database row) (database connecting) (database arranging) (database editing))

(define %self (current-owner))

(tables:define-table keymap "Keys in the page of the changes that wait.")
(hooks:define-hook mode-hook "Called in the page of the changes that wait when its mode is set.")
(modes:define-major-mode mode (parent ui:section-mode) (lighter "Changes") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define-record-type (%outcome %make-outcome %outcome?)
  (sealed #t)
  (fields kind detail tables))

;; The page outlives its buffer.
(define-record-type (%page %make-page %page?)
  (sealed #t)
  (fields (mutable buffer) subject (mutable outcome) (mutable reached) (mutable alone) (mutable measured) (mutable counting?) (mutable shown) (mutable tables) (mutable doubted?)))

(define %pages (make-hashtable equal-hash equal?))

(define (%page-of subject)
  (or (hashtable-ref %pages subject #f)
      (let ([p (%make-page #f subject #f #f #f #f #f #f '() #f)])
        (hashtable-set! %pages subject p)
        p)))

(define (%buffer-page b) (find (lambda (p) (eq? b (%page-buffer p))) (vector->list (hashtable-values %pages))))
(define (in view) (and view (%buffer-page (views:buffer view))))
(define (page-subject p) (%page-subject p))
(define (outcome subject) (%page-outcome (%page-of subject)))

(define (%kind p) (let ([o (%page-outcome p)]) (and o (%outcome-kind o))))

(define (%here who) (or (in (views:current)) (error who "Not in the changes that wait")))

(define (%name p) (database/connecting:subject-text (%page-subject p)))
(define (%definition p) (database/definitions:named (car (%page-subject p))))
(define (%changes p) (database/waiting:changes (%page-subject p)))

(define (%dialect p)
  (let ([d (%definition p)]) (if (and d (eq? 'sqlite (database/definitions:kind d))) sqlite-dialect postgres-dialect)))

(define (%dialect-symbol p) (if (eq? (%dialect p) sqlite-dialect) 'sqlite 'postgres))

(define (%connection p) (database/connecting:open-of (%page-subject p)))

(define (writes? p)
  (let ([c (%connection p)] [d (%definition p)])
    (if c
        (not (database/connections:read-only? c))
        (not (and d (eq? 'production (database/definitions:environment d)))))))

(define (production? p) (let ([d (%definition p)]) (and d (eq? 'production (database/definitions:environment d)) #t)))

(define (%set-outcome! p kind detail)
  (%page-outcome-set! p (and kind (%make-outcome kind detail (%page-tables p))))
  (%page-shown-set! p #f))

(define (%forget-outcome! p) (%set-outcome! p #f #f))

(define (%key-text c)
  (let ([relation (change-relation c)] [key (change-key c)])
    (if (and key (relation-key relation))
        (apply string-append
          (cdr (apply append (map (lambda (part v) (list " and " (string-append (key-part-name part) " = " (%plain v)))) (relation-key relation) key))))
        "")))

(define (%plain v) (cond [(not v) "NULL"] [(bytevector? v) (string-append "binary, " (size-text (bytevector-length v)))] [(symbol? v) (symbol->string v)] [(given? v) "a new row’s key"] [else (whole-text #f v)]))

(define (%table-text c) (let ([r (change-relation c)]) (database/going:object-text (relation-schema r) (relation-name r))))

(define (%title p c)
  (case (change-kind c)
    [(add) (string-append "Add to " (%table-text c))]
    [(delete) (string-append "Delete from " (%table-text c) ", " (%key-text c))]
    [else
     (let ([columns (map car (change-wanted c))])
       (string-append "Change " (if (null? (cdr columns)) (car columns) (plural (length columns) "column")) " in " (%table-text c) ", " (%key-text c)))]))

(define (%letter c) (case (change-kind c) [(add) "A"] [(edit) "M"] [else "D"]))

(define (%said v cut)
  (cond
    [(not v) (cons "NULL" #t)]
    [(eq? v 'default) (cons "default" #t)]
    [(eq? v 'unreadable) (cons "not yours to read" #t)]
    [(equal? v "") (cons "empty" #t)]
    [(bytevector? v) (cons (string-append "binary, " (size-text (or cut (bytevector-length v)))) #t)]
    [(given? v) (cons "a new row’s key" #t)]
    [cut (cons (string-append (cell-text 'text v cut) " " (size-text cut)) #f)]
    [else (cons (let ([s (if (number? v) (number->string v) (if (string? v) v (whole-text #f v)))]) (if (fx> (string-length s) 200) (string-append (substring s 0 200) "…") s)) #f)]))

(define (%seen c column)
  (let* ([seen (change-seen c)] [i (relation-column-index (change-relation c) column)])
    (%said (snapshot-value seen i) (snapshot-cut seen i))))

(define (%needs-counting? c) (memq (change-kind c) '(delete edit)))

;; What a change takes depends on it and on those that run before it.
(define (%same-up-to? then now c)
  (and (pair? then) (pair? now) (eq? (car then) (car now))
       (or (eq? c (car now)) (%same-up-to? (cdr then) (cdr now) c))))

(define (%counted p c)
  (let ([had (%page-reached p)])
    (and had (%same-up-to? (car had) (%changes p) c) (hashtable-ref (cdr had) (change-id c) #f))))

(define (%carried p)
  (let ([found (make-eq-hashtable)])
    (for-each (lambda (c) (let ([had (%counted p c)]) (when had (hashtable-set! found (change-id c) had)))) (%changes p))
    (cons (%changes p) found)))

(define (%tried? p)
  (let ([had (%page-reached p)]) (and had (equal? (car had) (%changes p)))))

;; A count that failed is not tried again until the changes are others.
(define (%count-done? p)
  (or (not (exists %needs-counting? (%changes p))) (and (%tried? p) (not (%page-counting? p)))))

(define (%count! p)
  (let ([c (%connection p)])
    (unless (or (%tried? p) (%page-counting? p) (not c) (database/look:lost-session c))
      (%page-reached-set! p (%carried p))
      (%count-rest! p))))

(define (%count-one! p c found changes change)
  (hashtable-set! found (change-id change)
    (guard (x [(failure? x) (database/look:failure-text x)]
              [(and (cancelled? x) (failure? (cancelled-reason x))) (database/look:failure-text (cancelled-reason x))])
      (database/session:call (database/connections:lookups c) #f
        (lambda (link tell) (read-reached link changes change))))))

(define (%count-rest! p)
  (let ([changes (%changes p)] [c (%connection p)] [had (%page-reached p)])
    (unless (or (%page-counting? p) (null? changes) (not had) (not c) (database/look:lost-session c))
      (%page-counting?-set! p #t)
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (define found (cdr had))
              ;; Not dynamic-wind, which would take the mark off each time the
              ;; task waits, and start another count.
              (guard (x [#t (%page-counting?-set! p #f) (raise x)])
                (guard (x [(failure? x) (ask:message (database/look:failure-text x))]
                          [(and (cancelled? x) (failure? (cancelled-reason x))) (ask:message (database/look:failure-text (cancelled-reason x)))])
                  (let ([alone (database/session:call (database/connections:lookups c) #f
                                 (lambda (link tell) (read-alone link changes #f)))])
                    (%page-alone-set! p (cons changes alone))
                    (when (pair? alone) (%redraw! p))))
                (for-each
                  (lambda (change)
                    (when (and (%needs-counting? change) (equal? changes (%changes p)) (not (hashtable-ref found (change-id change) #f)))
                      (%count-one! p c found changes change)
                      (%redraw! p)))
                  changes))
              (%page-counting?-set! p #f)
              ;; The changes may be others by now.
              (when (equal? changes (%changes p)) (%redraw! p)))))))))

(define (%alone-why p c)
  (let ([had (%page-alone p)])
    (cond
      [(%note-of p c 'alone) 'written]
      [(and had (equal? (car had) (%changes p)) (assq c (cdr had))) => cdr]
      [else #f])))

(define (%first-alone p)
  (and (pair? (%changes p)) (pair? (cdr (%changes p)))
       (find (lambda (c) (%alone-why p c)) (%changes p))))

(define (%reached-lines reached on)
  (define (rows n table) (string-append (plural n "row") " of " table))
  (map (lambda (r)
         (let* ([key (reached-foreign-key r)] [table (database/going:object-text (foreign-key-schema key) (foreign-key-table key))] [n (reached-count r)])
           (cond
             [(failure? n) (format "Rows of ~a are taken too; about how many is not counted: ~a" table (failure-message n))]
             [(equal? (reached-action r) "cascade") (format "Forecast: also ~a ~a (on ~a cascade)" (if (string=? on "delete") "deletes" "changes") (rows n table) on)]
             [(equal? (reached-action r) "set null") (format "Forecast: also sets NULL in ~a" (rows n table))]
             [(equal? (reached-action r) "set default") (format "Forecast: also sets the default in ~a" (rows n table))]
             [else (format "~a still ~a it, so the server will refuse" (rows n table) (if (eqv? n 1) "references" "reference"))])))
    reached))

(define (%draw-page node view) (haml (:div.database-page (views:draw-children view node))))
(define (%draw-mark node view)
  (haml (:span.database-letter ([class (document:node-attribute node 'class)]) (document:node-attribute node 'text))))
(define (%draw-tag node view) (haml (:span.database-tag (document:node-attribute node 'text))))

(define (%draw-actions node view)
  (let ([first? (document:node-attribute node 'first?)] [last? (document:node-attribute node 'last?)])
    (haml (:span.database-change-actions
            (when (not first?) (database/look:icon-button run-earlier 'arrow-up "Run it earlier" "M-p"))
            (when (not last?) (database/look:icon-button run-later 'arrow-down "Run it later" "M-n"))
            (database/look:button go-to-row "Go to row" "RET" "Go to the row  RET")
            (database/look:button drop "Drop" "k" "Drop this change  k")))))

(define (%draw-code node view) (haml (:div.database-code (views:draw-children view node))))
(define (%draw-muted node view) (haml (:div.database-muted (document:node-attribute node 'text))))
(define (%draw-warning node view) (haml (:div.database-warning (icons:icon 'warning "warning") (:span (document:node-attribute node 'text)))))
(define (%draw-refusal node view)
  (haml (:div.database-refusal (map (lambda (line) (haml (:p line))) (document:node-attribute node 'lines)))))

(define (%value-cell pair differs?)
  (haml (:span ([data-differs (and differs? "")]) (if (cdr pair) (database/look:word (car pair)) (car pair)))))

(define (%draw-compare node view)
  (let ([heads (document:node-attribute node 'heads)] [rows (document:node-attribute node 'rows)])
    (haml (:div.database-compare ([style (string-append "--database-compared:" (number->string (length heads)))])
            (:span.database-compare-head "Column")
            (map (lambda (h) (haml (:span.database-compare-head h))) heads)
            (map (lambda (row)
                   (haml (:b (car row)) (map (lambda (cell) (%value-cell (car cell) (cdr cell))) (cdr row))))
              rows)))))

(define (%draw-settle node view)
  (haml (:div.database-buttons
          (map (lambda (which)
                 (case which
                   [(mine) (database/look:button keep-mine-here "Keep mine" "m" "Read the row as it is now and keep your change  m")]
                   [(theirs) (database/look:button take-theirs "Take theirs" "t" "Drop your change and keep what is there  t")]
                   [(gone) (database/look:button take-theirs "Drop mine" "t" "Drop your change  t")]
                   [(stored) (database/look:button keep-mine-here "Write it as stored" "m" "Agree to what the database stores  m")]
                   [(drop) (database/look:button take-theirs "Drop it" "t" "Drop this change  t")]
                   [(agree) (database/look:button keep-mine-here "Write to this row" "m" "Agree to write to the row as it is  m")]
                   [(alone) (database/look:button apply-alone "Apply this one alone" #f "Write this change and no other")]
                   [else '()]))
            (document:node-attribute node 'which)))))

(define (%draw-foot node view)
  (let ([text (document:node-attribute node 'text)])
    (haml (:p.database-muted text))))

(buffers:define-kind %body (content nodes) (draw %draw-page))
(buffers:define-kind %mark (content atom) (inline) (stops none) (draw %draw-mark))
(buffers:define-kind %tag (content atom) (inline) (stops none) (draw %draw-tag))
(buffers:define-kind %actions (content atom) (inline) (stops none) (draw %draw-actions))
(buffers:define-kind %code (draw %draw-code))
(buffers:define-kind %muted (content atom) (draw %draw-muted))
(buffers:define-kind %warning (content atom) (draw %draw-warning))
(buffers:define-kind %refusal (content atom) (draw %draw-refusal))
(buffers:define-kind %compare (content atom) (draw %draw-compare))
(buffers:define-kind %settle (content atom) (draw %draw-settle))
(buffers:define-kind %foot (content atom) (draw %draw-foot))

(define (%muted-line text) (%muted (list (cons 'text text))))

(define (%note-of p c kind) (database/waiting:note (%page-subject p) (change-id c) kind))

(define (%tag-text p c)
  (cond
    [(%note-of p c 'conflict) "conflict"]
    [(%note-of p c 'refusal) "refused"]
    [(%note-of p c 'differences) "stored otherwise"]
    [(%note-of p c 'altered) "altered"]
    [(and (pair? (cdr (%changes p))) (%alone-why p c)) "saved alone"]
    [(%note-of p c 'locked) "held"]
    [else #f]))

(define (%conflict-block p c x)
  (case (conflict-reason x)
    [(gone) (list (%warning (list (cons 'text "Somebody has deleted this row."))) (%settle (list (cons 'which '(gone)))))]
    [(definition) (list (%warning (list (cons 'text "The table has other columns or another key than when you read it."))) (%settle (list (cons 'which '(mine theirs)))))]
    [else
     (let* ([there (conflict-there x)] [relation (change-relation c)]
            [columns (let ([mine (map car (change-wanted c))] [theirs (conflict-columns x)])
                       (append theirs (remp (lambda (n) (member n theirs)) mine)))])
       (define (there-said n)
         (let ([i (relation-column-index relation n)]) (%said (snapshot-value there i) (snapshot-cut there i))))
       (list (%compare
               (list (cons 'heads '("When you read it" "There now" "Yours"))
                     (cons 'rows
                       (map (lambda (n)
                              (let ([w (assoc n (change-wanted c))])
                                (list n (cons (%seen c n) #f) (cons (there-said n) (and (member n (conflict-columns x)) #t))
                                      (cons (cond [(eq? 'delete (change-kind c)) (cons "deleted" #t)] [w (%said (change-expected c n) #f)] [else (cons "not changed" #t)]) (and w #t)))))
                         columns))))
             (%settle (list (cons 'which '(mine theirs))))))]))

(define (%altered-block p c a)
  (let* ([before (alteration-before a)] [now (alteration-now a)] [relation (change-relation c)])
    (define (said s n) (let ([i (relation-column-index relation n)]) (%said (snapshot-value s i) (snapshot-cut s i))))
    (append
      (list (%warning (list (cons 'text "An earlier change of this save altered this row before it came to be written. Nothing can tell whether it is still the same row.")))
            (%compare
              (list (cons 'heads '("Before the save" "As found"))
                    (cons 'rows (map (lambda (n)
                                       (list n (cons (said before n) #f)
                                             (cons (let ([v (said now n)]) (if (member n (alteration-stamps a)) (cons (string-append (car v) " (the time of the save)") (cdr v)) v)) #t)))
                                  (alteration-columns a))))))
      (map (lambda (other) (%muted-line (string-append "It may be from “" (%title p other) "”"))) (alteration-by a))
      (if (pair? (alteration-restless a))
          (list (%warning (list (cons 'text (format "~a is other each time, so this change needs a save of its own" (database/going:join-names (alteration-restless a))))))
                (%settle (list (cons 'which '(alone drop)))))
          (list (%settle (list (cons 'which '(agree drop)))))))))

(define (%settle-blocks p c)
  (cond
    [(%note-of p c 'conflict) => (lambda (x) (%conflict-block p c x))]
    [(%note-of p c 'altered) => (lambda (a) (%altered-block p c a))]
    [(%note-of p c 'differences)
     => (lambda (found)
          (list (%warning (list (cons 'text "The database stores something else than shown here, as a trigger or a conversion made it.")))
                (%compare (list (cons 'heads '("Shown here" "Stored"))
                                (cons 'rows (map (lambda (d) (list (difference-column d) (cons (%said (difference-shown d) #f) #f) (cons (%said (difference-stored d) #f) #t))) found))))
                (%settle (list (cons 'which '(stored drop))))))]
    [else '()]))

(define (%waits? p c)
  (exists (lambda (now) (and (eq? (change-id c) (change-id now)) (equal? (change-wanted c) (change-wanted now)))) (%changes p)))

(define (%same-writes? a b)
  (and (= (length a) (length b))
       (for-all (lambda (a b) (and (eq? (change-id a) (change-id b)) (equal? (change-wanted a) (change-wanted b)))) a b)))

(define (%measured p)
  (let ([m (%page-measured p)])
    (and m (for-all (lambda (c) (%waits? p c)) (car m)) m)))

(define (%tally-line t allowed)
  (let* ([table (database/going:object-text (car (tally-table t)) (cdr (tally-table t)))] [n (tally-rows t)]
         [shown (cond [(find (lambda (a) (and (eq? (tally-action a) (tally-action t)) (equal? (tally-table a) (tally-table t)))) allowed) => tally-rows] [else 0])])
    (string-append
      (case (tally-action t)
        [(insert) (format "Inserts ~a into ~a" (plural n "row") table)]
        [(update) (format "Changes ~a of ~a" (plural n "row") table)]
        [else (format "Deletes ~a from ~a" (plural n "row") table)])
      (if (> n shown) (format ", ~a shown" (if (= shown 0) "none" shown)) ""))))

(define (%index-text indexes)
  (format "Writes to the search ~a ~a are not counted" (if (null? (cdr indexes)) "index" "indexes") (database/going:join-names indexes)))

(define (%measured-lines answer)
  (append
    (list (%warning (list (cons 'text "This save would write more rows than were shown. Applying again writes these, and no more:"))))
    (map (lambda (t) (%muted-line (%tally-line t (outgrown-allowed answer)))) (outgrown-measured answer))
    (let ([indexes (outgrown-indexes answer)])
      (if (null? indexes) '() (list (%muted-line (%index-text indexes)))))))

(define (%measured-block p c)
  (let ([m (%measured p)])
    (if (and m (%same-writes? (car m) (list c)) (pair? (cdr (%changes p))))
        (%measured-lines (cdr m))
        '())))

(define (%alone-block p c)
  (case (and (pair? (cdr (%changes p))) (%alone-why p c))
    [(key)
     (list (%warning (list (cons 'text (format "This change has to be saved by itself: it sets a key of ~a, and no count tells which row is then which" (%table-text c)))))
           (%settle (list (cons 'which '(alone drop)))))]
    [(written)
     (list (%warning (list (cons 'text (string-append "This change has to be saved by itself: " (%note-of p c 'alone)))))
           (%settle (list (cons 'which '(alone drop)))))]
    [(passed)
     (list (%warning (list (cons 'text (format "This new row has to be saved first, by itself: a trigger of ~a may change it once it is added, and a later change takes its values" (%table-text c)))))
           (%settle (list (cons 'which '(alone drop)))))]
    [else '()]))

(define (%refusal-block p c)
  (cond
    [(%note-of p c 'refusal)
     => (lambda (r)
          (let ([failure (car r)] [by (cdr r)])
            (list (%refusal (list (cons 'lines (append (list (failure-message failure)) (database/look:failure-lines failure)
                                                 (map (lambda (other) (format "“~a”, which runs before it, may be why" (%title p other))) by))))))))]
    [(%note-of p c 'locked)
     => (lambda (text) (list (%refusal (list (cons 'lines (list text))))))]
    [else '()]))

(define (%sql-block p c)
  (let-values ([(text givens) (change-text (%dialect p) (%changes p) c)])
    (cons (%code '() (string-append text ";") "\n")
      (map (lambda (g n)
             (let ([other (find (lambda (o) (eq? (given-change g) (change-id o))) (%changes p))])
               (%muted-line (format "$~a is the ~a that ~a, the new row of ~a, is given" n (given-column g)
                              (database/table:new-row-name (%page-subject p) (given-change g)) (if other (%table-text other) "its table")))))
        givens (map (lambda (i) (fx+ i 1)) (iota (length givens)))))))

(define (%required p c)
  (let ([needed (map car (or (%note-of p c 'needed) '()))])
    (append needed (remp (lambda (n) (member n needed)) (missing-columns c)))))

(define (%warnings p c)
  (append
    (map (lambda (n) (%warning (list (cons 'text (cdr n))))) (or (%note-of p c 'odd) '()))
    (map (lambda (n)
           (%warning (list (cons 'text (format "~a needs the ~a of the new row, which could not be told: set it before applying" (car n) (cdr n))))))
      (or (%note-of p c 'needed) '()))
    (let ([missing (remp (lambda (n) (assoc n (or (%note-of p c 'needed) '()))) (missing-columns c))])
      (if (null? missing)
          '()
          (list (%warning (list (cons 'text (format "~a ~a required: no default, and never NULL" (database/going:join-names missing) (if (null? (cdr missing)) "is" "are"))))))))
    (cond
      [(not (%needs-counting? c)) '()]
      [(%counted p c)
       => (lambda (reached)
            (if (string? reached)
                (list (%warning (list (cons 'text (string-append "What it takes with it was not counted: " reached)))))
                (map (lambda (line) (%warning (list (cons 'text line)))) (%reached-lines reached (if (eq? 'delete (change-kind c)) "delete" "update")))))]
      [(and (%connection p) (%count-done? p)) (list (%warning (list (cons 'text "What it takes with it was not counted"))))]
      [(%connection p) (list (%muted-line "Counting what it takes with it…"))]
      [else (list (%muted-line "What it takes with it is counted once connected."))])))

(define (%was-lines p c)
  (if (and (eq? 'edit (change-kind c)) (not (%note-of p c 'conflict)))
      (map (lambda (w) (%muted-line (let ([s (%seen c (car w))]) (string-append (car w) " was " (car s))))) (change-wanted c))
      '()))

(define (%unread-lines p c)
  (let ([unread (%note-of p c 'unread)])
    (if unread
        (list (%muted-line (string-append (database/going:join-names (map car unread)) ": as typed, since the database has not read it yet")))
        '())))

(define (%section p c i n)
  (let ([tag (%tag-text p c)])
    (apply ui:section (list (cons 'type 'database-change) (cons 'value (change-id c)))
      (append
        (list (%mark (list (cons 'text (%letter c)) (cons 'class (string-append "database-letter-" (symbol->string (change-kind c)))))))
        (list " " (%title p c))
        (if tag (list (%tag (list (cons 'text tag)))) '())
        (list (%actions (list (cons 'first? (fx= i 0)) (cons 'last? (fx= i (fx- n 1)))))))
      (append (%settle-blocks p c) (%alone-block p c) (%measured-block p c) (%sql-block p c) (%refusal-block p c) (%unread-lines p c) (%warnings p c) (%was-lines p c)))))

(define (%datums p)
  (let* ([changes (%changes p)] [n (length changes)])
    (append
      (let ([m (%measured p)])
        (if (and m (%same-writes? (car m) changes)) (%measured-lines (cdr m)) '()))
      (let loop ([rest changes] [i 0])
        (if (null? rest) '() (cons (%section p (car rest) i n) (loop (cdr rest) (fx+ i 1)))))
      (list (%foot (list (cons 'key 'foot)
                         (cons 'text (if (= n 0)
                                         "No change waits."
                                         "They run in this order. Each row is locked first and compared with what you saw; if one has changed since, nothing is written."))))))))

(define (%make-buffer! p)
  (call-as-owner %self
    (lambda ()
      (let ([b (buffers:make (buffers:free-name (string-append "*changes: " (%name p) "*")) (%body '()))])
        (modes:set-major-mode mode b)
        (buffers:set-silent! b #t)
        (buffers:with-buffer b (options:set-local! views:cursor-visible #f views:wrap-lines #t files:offer-save? #f undo:limit 0))
        (buffers:set-read-only! b #t)
        (database/going:note-pane! b (car (%page-subject p)) (cdr (%page-subject p)) #f #f)
        b))))

(define (%buffer p)
  (let ([b (%page-buffer p)])
    (if (and b (buffers:live? b))
        b
        (begin
          (%page-buffer-set! p (%make-buffer! p))
          (%page-shown-set! p #f)
          (%page-buffer p)))))

(define (%shown? p) (let ([b (%page-buffer p)]) (and b (buffers:live? b) (find layout:view-node (views:showing b)) #t)))

(define (%write! p)
  (let ([b (%page-buffer p)])
    (when (and b (buffers:live? b))
      (buffers:with-buffer b
        (buffers:with-silent-edits b
          (buffers:reconcile! b (document:token (buffers:document b) 0) (%datums p)))))))

;; Written again at the end of the batch, by which the change of the list
;; and of what is said of it are all made.
(define (%redraw! p) (%page-shown-set! p #f))

(define (%follow-pages ended)
  (vector-for-each
    (lambda (p)
      (guard (c [(not (cancelled? c)) (report c)])
        (let ([b (%page-buffer p)])
          (when (and b (buffers:live? b) (views:drawn? b))
            (let ([now (list (database/waiting:version (%page-subject p)) (%page-outcome p))])
              (unless (equal? now (%page-shown p))
                (call-as-owner %self (lambda () (%write! p)))
                (%page-shown-set! p now)
                (%count! p)))))))
    (hashtable-values %pages))
  (ended))

(define (%go-to-section! b view id)
  (let* ([doc (buffers:document b)])
    (let loop ([s (ui:top-sections b)])
      (when (pair? s)
        (if (eq? id (document:node-attribute (car s) 'value))
            (views:set-point! view (ui:section-heading-start (car s)))
            (loop (cdr s)))))))

(define (show-page! subject at)
  (let* ([p (%page-of subject)] [b (%buffer p)])
    (%page-shown-set! p #f)
    (%write! p)
    (let* ([view (views:current)]
           [mine (or (find layout:view-node (views:showing b))
                     (layout:display-buffer b (if (database/row:room-beside? view) layout-split:display-below layout:display-in-selected-view)))])
      (layout:select! mine)
      (when at (%go-to-section! b mine at))
      (%count! p))))

(commands:define-command (show)
  "Shows the changes that wait on the connection, as the SQL that will run."
  (let* ([view (views:current)] [g (database/grid:in view)]
         [subject (or (database/connecting:subject) (error 'database/review:show "No connection is here"))]
         [at (and g (database/grid:some-row? g)
                  (let-values ([(i k) (database/grid:point-cell g view)])
                    (let ([c (database/table:change-at (database/grid:grid-table g) i)]) (and c (change-id c)))))])
    (when (and (= 0 (length (database/waiting:changes subject))) (not (outcome subject)))
      (error 'database/review:show "No change waits"))
    (show-page! subject at)
    (ask:message "C-c C-c applies, k drops one, M-p and M-n move it, q goes back")))

(commands:define-command (leave)
  "Goes back from the changes."
  (layout:quit-view))

(define (%change-here who)
  (let* ([p (%here who)] [b (%page-buffer p)] [view (views:current)]
         [section (or (ui:section-at view) (let ([all (ui:top-sections b)]) (and (pair? all) (car all))))]
         [id (and section (document:node-attribute section 'value))]
         [c (find (lambda (c) (eq? id (change-id c))) (%changes p))])
    (unless c (error who "No change is here"))
    (values p c)))

(define (%can-act! who p)
  (let ([why (database/editing:saving-refusal (%page-subject p))]) (when why (error who why))))

(commands:define-command (drop)
  "Drops the change at point."
  (let-values ([(p c) (%change-here 'database/review:drop)])
    (%can-act! 'database/review:drop p)
    (let ([lost (database/editing:lost-values (%page-subject p) (list (change-id c)))])
      (database/waiting:drop! (%page-subject p) (change-id c))
      (%forget-outcome! p)
      (ask:message (string-append "Dropped. C-/ brings it back" lost)))))

(define (%move! who step)
  (let-values ([(p c) (%change-here who)])
    (%can-act! who p)
    (let ([view (views:current)] [why (database/waiting:move! (%page-subject p) (change-id c) step)])
      (case why
        [(first) (ask:message "It is the first")]
        [(last) (ask:message "It is the last")]
        [(needs-new-row) (ask:message "A change that takes a new row’s key runs after that row is added")]
        [(deleted) (ask:message "A row cannot be changed after it is deleted")]
        [(unknown-key) (ask:message "The database gives that row another key first")]
        [else (%write! p) (%go-to-section! (%page-buffer p) view (change-id c))]))))

(commands:define-command (run-earlier) "Runs the change at point earlier." (%move! 'database/review:run-earlier -1))
(commands:define-command (run-later) "Runs the change at point later." (%move! 'database/review:run-later 1))

(commands:define-command (go-to-row)
  "Goes to the row of the change at point, in its table."
  (let-values ([(p c) (%change-here 'database/review:go-to-row)])
    (let* ([subject (%page-subject p)] [relation (change-relation c)] [view (views:current)])
      (jump-history:push! (views:buffer view) (views:point view) view)
      (let* ([above (find (lambda (v) (and (database/grid:in v) (not (eq? v view)))) (layout:views))])
        (when above (layout:select! above))
        (database/going:open-table! (car subject) (cdr subject) (relation-schema relation) (relation-name relation)))
      (let* ([view (layout:selected-view)] [g (database/grid:in view)] [t (database/grid:grid-table g)]
             [key (if (change-key c) (change-key c) (list 'new (change-id c)))])
        (database/going:note-arrival! g)
        (database/going:read-now! g)
        (unless (database/table:row-index t key)
          (cond
            [(change-key c)
             (database/table:read! t (list key) (database/table:coming-order t) (database/table:coming-terms t))
             (unless (database/table:row-index t key)
               (database/table:read! t (list key) (database/table:coming-order t) '())
               (ask:message "Its filter hid the row and is off"))]
            [else (database/table:read! t 'first (database/table:coming-order t) (database/table:coming-terms t))]))
        (let ([i (database/table:row-index t key)])
          (if i
              (let ([column (if (null? (change-wanted c)) #f (relation-column-index relation (car (car (change-wanted c)))))])
                (database/grid:go! g view i (or (and column (database/grid:place-of-column g column)) 0)))
              (ask:message "The row is not there any more")))))))

(commands:define-command (discard-all)
  "Discards all the changes that wait on the connection, after asking."
  (let* ([p (%here 'database/review:discard-all)] [n (length (%changes p))])
    (when (= n 0) (error 'database/review:discard-all "No change waits"))
    (%can-act! 'database/review:discard-all p)
    (when (ask:yes-or-no? (format "Discard all ~a that wait on ~a? " (plural n "change") (%name p)))
      (database/waiting:clear! (%page-subject p))
      (%forget-outcome! p)
      (ask:message "Discarded"))))

(commands:define-command (undo-act)
  "Takes back the last drop, move or edit."
  (let ([p (%here 'database/review:undo-act)])
    (%can-act! 'database/review:undo-act p)
    (if (database/waiting:undo! (%page-subject p))
        (begin (%forget-outcome! p) (ask:message "Undone"))
        (ask:message "No change to take back"))))

(define (%reread! subject keys)
  (for-each
    (lambda (g)
      (let ([t (database/grid:grid-table g)])
        (when (and (equal? subject (database/table:subject t)) (database/table:held t))
          (call-as-owner %self
            (lambda () (spawn-task (lambda (restore) (%reread-grid! g keys))))))))
    (database/grid:all)))

(define (%reread-grid! g keys)
  (let* ([t (database/grid:grid-table g)]
         [places (if (database/grid:some-row? g)
                     (map (lambda (v)
                            (let-values ([(i k) (database/grid:point-cell g v)])
                              (let* ([key (database/table:row-key t i)]
                                     [key (if (and (pair? key) (eq? 'new (car key))) (cond [(assq (cadr key) keys) => cdr] [else #f]) key)])
                                (list v key (database/grid:column-index g k) i))))
                       (views:showing (database/grid:grid-buffer g)))
                     '())]
         [key (and (pair? places) (cadar places))])
    (guard (c [(or (failure? c) (cancelled? c))
               (let ([why (if (cancelled? c) (cancelled-reason c) c)])
                 (ask:message (format "~a could not be read again~a. Its rows are as they were; g reads them"
                                (database/table:name t) (if (condition? why) (string-append ": " (database/look:failure-text why)) ""))))])
      ;; A row among the first ones is in what is read from the start.
      (database/table:read! t (if (and key (database/table:named-row? key) (fx>= (cadddr (car places)) (database/table:rows-at-a-time))) (list key) 'first)
        (database/table:coming-order t) (database/table:coming-terms t))
      (for-each
        (lambda (place)
          (when (memq (car place) (layout:views))
            (database/grid:go! g (car place)
              (or (and (cadr place) (database/table:row-index t (cadr place))) (fxmin (cadddr place) (fx- (database/grid:rows g) 1)))
              (or (database/grid:place-of-column g (caddr place)) 0))))
        places))))

(commands:define-command (keep-mine-here)
  "Keeps your change of the row as the save found it."
  (let-values ([(p c) (%change-here 'database/review:keep-mine-here)])
    (let ([subject (%page-subject p)] [id (change-id c)])
      (%can-act! 'database/review:keep-mine-here p)
      (cond
        [(%note-of p c 'conflict)
         => (lambda (x)
              (let ([new (keep-mine x (map car (or (%note-of p c 'needed) '())))])
                (database/waiting:settle! subject id new)
                (ask:message (if new "Yours is kept, on the row as it is now" (if (eq? 'gone (conflict-reason x)) "The row is gone, and so is your change" "The row holds it already, so nothing is left to change")))
                (%reread! subject '())))]
        [(%note-of p c 'differences)
         => (lambda (found)
              (database/waiting:revise! subject
                (fold-left (lambda (c d) (if (assoc (difference-column d) (change-wanted c)) (change-accepting c (difference-column d) (difference-stored d)) c)) c found))
              (database/waiting:set-note! subject id 'differences #f)
              (ask:message "Agreed. It is written as the database stores it"))]
        [(%note-of p c 'altered)
         => (lambda (a)
              (when (pair? (alteration-restless a)) (error 'database/review:keep-mine-here "Apply this change on its own"))
              (database/waiting:revise! subject (change-agreeing c a))
              (database/waiting:set-note! subject id 'altered #f)
              (ask:message "Agreed to the row as it is"))]
        [else (error 'database/review:keep-mine-here "Nothing is to be settled here")])
      (%settled! p))))

(commands:define-command (take-theirs)
  "Drops your change, keeping what is there."
  (let-values ([(p c) (%change-here 'database/review:take-theirs)])
    (%can-act! 'database/review:take-theirs p)
    (unless (%tag-text p c) (error 'database/review:take-theirs "Nothing is to be settled here"))
    (database/waiting:settle! (%page-subject p) (change-id c) #f)
    (%reread! (%page-subject p) '())
    (ask:message "Dropped your change")
    (%settled! p)))

(define (%settled! p)
  (unless (exists (lambda (c) (database/waiting:problem? (%page-subject p) (change-id c))) (%changes p))
    (%forget-outcome! p)))

(define (%unsettled p)
  (find (lambda (c) (or (%note-of p c 'conflict) (%note-of p c 'differences))) (%changes p)))

(define (%restless p)
  (find (lambda (c) (let ([a (%note-of p c 'altered)]) (and a (pair? (alteration-restless a))))) (%changes p)))

(define (%go-to-missing! p c)
  (show-page! (%page-subject p) (change-id c))
  (commands:run go-to-row)
  (let* ([view (layout:selected-view)] [g (database/grid:in view)])
    (when g
      (let ([index (relation-column-index (change-relation c) (car (%required p c)))])
        (database/going:go-to-column! g view index)))))

;; What was typed with no connection is read before it is written.
(define (%read-unread! who p)
  (for-each
    (lambda (c)
      (let ([unread (%note-of p c 'unread)])
        (when unread
          (database/editing:read-waiting! who (%page-subject p) c (map car unread)))))
    (%changes p)))

(define (%problem-text why)
  (case why
    [(needs-new-row) "takes the key of a new row that runs after it; move it down"]
    [(deleted) "changes a row that an earlier change deletes"]
    [(unknown-key) "changes a row that an earlier change gives another key"]
    [else (symbol->string why)]))

(define (%table-of c) (let ([r (change-relation c)]) (cons (relation-schema r) (relation-name r))))

(define (%tables-of changes)
  (fold-left (lambda (all c) (let ([t (%table-of c)]) (if (member t all) all (append all (list t))))) '() changes))

(define (%taken p only)
  (if only
      (filter (lambda (c) (eq? (change-id c) (change-id only))) (%changes p))
      (%changes p)))

(define (%same? a b) (and (= (length a) (length b)) (for-all eq? a b)))

(define (%in-the-way who p changes only)
  (unless only
    (when (%unsettled p) (error who "Settle what is marked first: m keeps yours, t drops it"))
    (when (or (%restless p) (%first-alone p)) (error who "One change needs a save of its own")))
  (or (find (lambda (c) (pair? (%required p c))) changes)
      (let ([problem (changes-problem changes)])
        (when problem (error who (format "“~a” ~a" (%title p (car problem)) (%problem-text (cdr problem)))))
        #f)))

(define (%agreed p changes)
  (let ([m (%measured p)]) (and m (%same-writes? (car m) changes) (outgrown-measured (cdr m)))))

(define (%apply! p only)
  (define who 'database/review:apply)
  (let ([subject (%page-subject p)])
    (when (null? (%changes p)) (error who "No change waits"))
    (%can-act! who p)
    ;; A lost connection is made again by g, not by writing.
    (let ([open (%connection p)])
      (when (and open (database/look:lost-session open)) (error who (format "Not connected to ~a. g connects again" (%name p)))))
    (let ([c (database/connecting:connect! subject)] [shown (%taken p only)])
      (when (database/connections:read-only? c) (error who (format "~a is production and open read-only. @ w turns writes on" (%name p))))
      (let ([open (database/editing:settle! subject)])
        (when open (error who (string-append open ". Nothing was written"))))
      (%can-act! who p)
      (%read-unread! who p)
      ;; What is written has stood on the page.
      (unless (%same? shown (%taken p only))
        (%redraw! p)
        (error who "Changes shows what was still open. Look, then apply again"))
      (let ([changes (%taken p only)])
        (when (null? changes) (error who "No change waits"))
        (cond
          [(%in-the-way who p changes only)
           => (lambda (c) (%go-to-missing! p c) (ask:message (format "~a is required before it can be applied" (car (%required p c)))))]
          [else
           (unless (or only (%agreed p changes) (%count-done? p))
             (%count! p)
             (error who "Still counting what a change takes with it"))
           (when (or (not (production? p))
                     (ask:yes-or-no? (format "~a is production. Write ~a to ~a? " (%name p) (plural (length changes) "change")
                                       (database/going:join-names (map (lambda (t) (database/going:object-text (car t) (cdr t))) (%tables-of changes))))))
             (unless (eq? c (database/connecting:open-of subject))
               (error who "You connected again or disconnected since you were asked. Nothing was written; apply again"))
             ;; What is written is what was asked about, or nothing.
             (unless (%same? changes (%taken p only))
               (error who "The changes are not those you were asked about. Nothing was written"))
             (let ([open (database/editing:open-text subject)])
               (when open (error who (string-append open ". Nothing was written"))))
             (%can-act! who p)
             (when (%in-the-way who p changes only) (error who "A required value is missing. Nothing was written"))
             (%start! p c changes
               (map (lambda (change)
                      (let* ([change (cond [(%note-of p change 'altered) => (lambda (a) (change-agreeing change a))] [else change])]
                             [reached (and (%needs-counting? change) (%counted p change))])
                        (if (list? reached) (change-showing change reached) change)))
                 changes)
               (%agreed p changes)))])))))

(define (%written-tables written)
  (fold-left
    (lambda (all c)
      (fold-left (lambda (all t) (if (member t all) all (cons t all)))
        all (cons (%table-of c) (map tally-table (reached-tallies (or (change-reached c) '()))))))
    '() written))

(define (%start! p c taken written agreed)
  (let* ([subject (%page-subject p)] [start (current-time 'time-utc)]
         [request (database/saving:start! c written (lambda (answer) (%answer! p answer taken start)) agreed)])
    (database/waiting:clear-problems! subject)
    (%page-tables-set! p (%written-tables written))
    (%set-outcome! p 'writing request)
    (ask:message (format "Writing ~a to ~a…" (plural (length written) "change") (%name p)))))

(commands:define-command (apply-changes)
  "Writes all the changes that wait on the connection, in one transaction."
  (%apply! (%here 'database/review:apply-changes) #f))

(commands:define-command (apply-alone)
  "Writes the change at point and no other."
  (let-values ([(p c) (%change-here 'database/review:apply-alone)])
    (database/waiting:set-note! (%page-subject p) (change-id c) 'altered #f)
    (%apply! p c)))

(define (%stop! p)
  (unless (eq? 'writing (%kind p)) (error 'database/review:stop "Nothing is being written"))
  (database/session:cancel! (%outcome-detail (%page-outcome p)))
  (ask:message "Stopping…"))

(commands:define-command (stop)
  "Stops the save that is under way."
  (%stop! (%here 'database/review:stop)))

(define (%close-page! p)
  (let* ([b (%page-buffer p)] [view (and b (buffers:live? b) (layout:find-view b))] [selected (layout:selected-view)])
    (when view
      (layout:select! view)
      (layout:quit-view)
      (when (and (not (eq? selected view)) (memq selected (layout:views))) (layout:select! selected)))))

(define (%answer! p answer changes start)
  (let ([subject (%page-subject p)])
    (define (note! c kind value) (database/waiting:set-note! subject (change-id c) kind value))
    (define (nothing! kind detail)
      (%set-outcome! p kind detail)
      (ask:message "Nothing was written"))
    (cond
      [(saved? answer)
       (let ([fewer (%fewer-text (saved-fewer answer))]
             [unplaced (and (pair? (saved-unplaced answer)) "Where the row is by now is not known")])
         (database/waiting:written! subject changes (saved-added answer))
         (%page-measured-set! p #f)
         (cond [unplaced (%set-outcome! p 'unplaced unplaced)] [fewer (%set-outcome! p 'fewer fewer)] [else (%forget-outcome! p)])
         (%reread! subject (saved-keys answer))
         (when (null? (%changes p)) (%close-page! p))
         (ask:message (string-append
                        (format "Applied ~a to ~a in one transaction, ~a" (plural (length changes) "change")
                          (plural (length (%tables-of changes)) "table")
                          (database/look:milliseconds-text (database/look:seconds-since start)))
                        (if (null? (saved-indexes answer)) "" (string-append ". " (%index-text (saved-indexes answer))))
                        (if unplaced (string-append ". " unplaced) "")
                        (if fewer (string-append ". " fewer) "")
                        (if (exists (lambda (c) (%note-of p c 'needed)) (%changes p)) ". A change that takes a new row’s value needs it set" ""))))]
      [(conflicts? answer)
       (for-each (lambda (x) (note! (conflict-change x) 'conflict x)) (conflicts-found answer))
       (%reread! subject '())
       (nothing! 'conflicts (database/look:clock-text (current-time 'time-utc)))]
      [(refusal? answer)
       (let ([c (refusal-change answer)] [failure (refusal-failure answer)])
         (cond
           [(and c (eq? 'alone (failure-kind failure))) (note! c 'alone (failure-message failure)) (nothing! 'must-be-alone #f)]
           [c (note! c 'refusal (cons failure (refusal-by answer))) (nothing! 'refused #f)]
           [(eq? 'unmeasured (failure-kind failure)) (nothing! 'unmeasured failure)]
           [else (nothing! 'refused-all failure)]))]
      [(differences? answer)
       (for-each
         (lambda (c)
           (let ([mine (filter (lambda (d) (eq? (change-id c) (change-id (difference-change d)))) (differences-found answer))])
             (when (pair? mine) (note! c 'differences mine))))
         (%changes p))
       (%page-measured-set! p (and (differences-outgrown answer) (cons changes (differences-outgrown answer))))
       (nothing! 'differences #f)]
      [(altered? answer)
       (for-each (lambda (a) (note! (alteration-change a) 'altered a)) (altered-found answer))
       (%page-measured-set! p (and (altered-outgrown answer) (cons changes (altered-outgrown answer))))
       (nothing! 'altered #f)]
      [(outgrown? answer)
       (%page-measured-set! p (cons changes answer))
       (nothing! 'outgrown #f)]
      [(locked? answer)
       (let ([who (%holders-text (locked-holders answer))] [c (locked-change answer)])
         (when c (note! c 'locked (string-append who " holds this row")))
         (nothing! 'locked who))]
      [(database/saving:not-written? answer)
       (nothing! 'not-written (database/saving:not-written-why answer))]
      [(database/saving:unknown? answer)
       (%set-outcome! p 'unknown (length changes))
       (ask:message "The connection was lost while writing: it is not known yet whether the changes were written")]
      [(unsure? answer)
       (%set-outcome! p 'unknown (length changes))
       (%check! p)]
      [(misplaced? answer)
       (%set-outcome! p 'misplaced #f)
       (ask:message "Written to a file that is no longer at its path")]
      [else (assertion-violation 'database/review "not an answer of a save" answer)])))

(define (%fewer-text fewer)
  (and (pair? fewer)
       (string-append "Fewer rows were written than shown: "
         (database/going:join-names
           (map (lambda (f)
                  (format "~a of ~a ~a, of ~a shown" (fewer-went f) (database/going:object-text (car (fewer-table f)) (cdr (fewer-table f)))
                    (case (fewer-action f) [(insert) "inserted"] [(update) "changed"] [else "deleted"]) (fewer-shown f)))
             fewer)))))

(define (%holder-text h)
  (cond
    [(database/saving:holder-session h) => (lambda (s) (format "A transaction of your own in ~a" (database/session:name s)))]
    [(database/saving:holder-blocker h)
     => (lambda (b)
          (format "~a~a~a"
            (if (blocker-user b) (format "The user ~a" (blocker-user b)) "Another connection")
            (if (and (blocker-application b) (not (string=? "" (blocker-application b)))) (format " (~a)" (blocker-application b)) "")
            (if (blocker-since b) (format ", in a transaction for ~a s," (exact (floor (- (time-second (current-time 'time-utc)) (blocker-since b))))) "")))]
    [else "Another program"]))

(define (%holders-text holders)
  (if (null? holders)
      "Another program"
      (database/going:join-names (map %holder-text holders))))

(define (%question? p)
  (let ([c (%connection p)]) (and c (database/saving:open-question c))))

(define (%check! p)
  (let ([c (%connection p)])
    (when (and c (database/saving:open-question c) (not (eq? 'checking (%kind p))))
      (let ([n (let ([o (%page-outcome p)]) (if (and o (number? (%outcome-detail o))) (%outcome-detail o) (length (%changes p))))])
        (%set-outcome! p 'checking n)
        (call-as-owner %self
          (lambda ()
            (spawn-task
              (lambda (restore)
                (let ([answer (guard (x [(and (cancelled? x) (not (failure? (cancelled-reason x)))) (raise x)] [#t #f])
                                (database/saving:written c))])
                  (case answer
                    [(written)
                     (database/waiting:clear! (%page-subject p))
                     (%set-outcome! p 'written n)
                     (%reread! (%page-subject p) '())
                     (ask:message (if (= n 1) "Your change was written" "Your changes were written"))]
                    [(not-written)
                     (%set-outcome! p 'kept n)
                     (%reread! (%page-subject p) '())
                     (ask:message (if (= n 1) "Your change was not written; it is kept" "Your changes were not written; they are kept"))]
                    [(running) (%set-outcome! p 'running n)]
                    [(unclear) (%set-outcome! p 'unclear n)]
                    [else (%set-outcome! p 'unasked n)]))))))))))

(define (%ask-again! p)
  (let ([c (%connection p)])
    (when (and c (database/look:lost-session c)) (database/connections:reopen! c))
    (%check! p)))

(commands:define-command (ask-again)
  "Asks the server again whether the changes were written, connecting anew where the connection was lost."
  (%ask-again! (%here 'database/review:ask-again)))

(define (%go-on! p)
  (let ([c (%connection p)])
    (unless (and c (database/saving:open-question c)) (error 'database/review:go-on "Nothing is open"))
    (database/saving:go-on! c)
    (%page-doubted?-set! p #t)
    (%forget-outcome! p)
    (ask:message "Nobody knows whether the changes were written")))

(commands:define-command (go-on)
  "Goes on without knowing whether the changes were written."
  (%go-on! (%here 'database/review:go-on)))

(define (%follow-session! session)
  (let ([c (database/connections:of session)])
    (when c
      ;; What was said of the last save is not about a connection lost since.
      (when (database/look:lost-session c)
        (vector-for-each
          (lambda (p)
            (when (and (eq? c (%connection p)) (memq (%kind p) '(written kept)))
              (%forget-outcome! p)))
          (hashtable-values %pages)))
      (%read-when-back! c)
      (vector-for-each
        (lambda (p)
          (when (and (eq? c (%connection p)) (%question? p) (not (database/look:lost-session c)) (eq? 'unknown (%kind p)))
            (%check! p)))
        (hashtable-values %pages)))))

(define %reading-back (make-weak-eq-hashtable))

(define (%read-when-back! c)
  (when (and (not (database/look:lost-session c)) (not (eq-hashtable-ref %reading-back c #f)))
    (let* ([subject (find (lambda (s) (eq? c (database/connecting:open-of s))) (database/waiting:subjects))]
           [unread (if subject
                       (filter (lambda (change) (database/waiting:note subject (change-id change) 'unread)) (database/waiting:changes subject))
                       '())])
      (when (pair? unread)
        (eq-hashtable-set! %reading-back c #t)
        (call-as-owner %self
          (lambda ()
            (spawn-task
              (lambda (restore)
                (guard (x [(cancelled? x) (eq-hashtable-delete! %reading-back c)]
                          [(failure? x) (eq-hashtable-delete! %reading-back c)
                                        (ask:message (string-append "Not kept as read: " (database/look:failure-text x)))]
                          [#t (eq-hashtable-delete! %reading-back c) (raise x)])
                  (for-each
                    (lambda (change)
                      (database/editing:read-waiting! 'database/review:read subject change (map car (or (database/waiting:note subject (change-id change) 'unread) '()))))
                    unread)
                  (eq-hashtable-delete! %reading-back c))))))))))

(define (%strip-text p)
  (let* ([o (%page-outcome p)] [kind (%kind p)] [c (%connection p)] [lost (and c (database/look:lost-session c))] [n (length (%changes p))])
    (define (saved-count) (if (and o (number? (%outcome-detail o))) (%outcome-detail o) n))
    (define (one? ) (= (saved-count) 1))
    (define (nothing state . rest) (cons* "Nothing was written." state rest))
    (define (doubt)
      (list "Nobody knows whether the changes were written." 'failed "They are kept. Look at the rows before applying: a new row could be added twice."))
    (cond
      [(and (%question? p) lost (eq? kind 'unknown))
       (list (format "Connection lost at ~a, while your ~a being written." (database/look:clock-text (database/session:since lost)) (if (one?) "change was" "changes were")) 'failed
             (if (one?) "Once connected, Tuna asks the server whether it was." "Once connected, Tuna asks the server whether they were.") 'connect)]
      [(and (%page-doubted? p) (or (not o) lost)) (if lost (append (doubt) '(connect)) (doubt))]
      [(not o)
       (cond
         [lost (list (format "Connection lost at ~a." (database/look:clock-text (database/session:since lost))) 'failed "Your changes are kept: nothing was being written." 'connect)]
         [(not (writes? p)) (list "Read-only." #f (format "~a is production. @ w turns writes on." (%name p)))]
         [(exists (lambda (c) (%note-of p c 'conflict)) (%changes p)) (list "Not as you read it." 'failed "Keep yours or take theirs, then apply.")]
         [else #f])]
      [else
       (case kind
         [(writing) (list "Writing…" #f "The answer is on its way." 'stop)]
         [(conflicts) (nothing 'failed (format "A row has changed since you read it, seen at ~a. Keep yours or take theirs, then apply again." (%outcome-detail o)))]
         [(refused) (nothing 'failed "The server refused one change. All of them are still here.")]
         [(must-be-alone) (nothing 'failed "One change has to be saved by itself.")]
         [(refused-all) (nothing 'failed (string-append "The server refused them: " (failure-message (%outcome-detail o))))]
         [(differences) (nothing 'failed "The database stores something else than is shown. Agree to it or drop the change, then apply again.")]
         [(altered) (nothing 'failed (if (%restless p)
                                       "A row is another each time it is written. Apply its change alone, or drop it."
                                       "An earlier change altered a row before it could be written. Agree to each, or apply to write them as shown."))]
         [(outgrown) (nothing 'failed "It would write more rows than you were shown. Look at the numbers, then apply again.")]
         [(unmeasured) (nothing 'failed (string-append (failure-message (%outcome-detail o)) "."))]
         [(fewer unplaced) (list "Applied." #f (string-append (%outcome-detail o) "."))]
         [(locked) (nothing 'failed (format "~a holds a row that a change needs. End that, then apply again." (%outcome-detail o)))]
         [(not-written) (nothing 'failed (%not-written-text p (%outcome-detail o)))]
         [(unknown) (list "Not known yet." 'failed "Whether the changes were written is not known. They can be neither changed nor applied until it is." 'ask)]
         [(checking) (list (if (one?) "Checking whether your change was written…" "Checking whether your changes were written…") #f "Until that is known nothing can be changed or applied.")]
         [(running) (list "The server is still writing." #f "Ask again in a while." 'ask)]
         [(unclear) (list "It cannot be told whether the changes were written." 'failed "The rows were changed again since, or the server was replaced." 'ask 'go-on)]
         [(unasked) (list "The server could not be asked." 'failed "Whether the changes were written is not known." 'ask 'go-on)]
         [(written) (list (if (one?) "Your change was written." "Your changes were written.") #f "The rows were read again.")]
         [(kept) (list (if (one?) "Your change was not written; it is kept." "Your changes were not written; they are kept.") 'failed "Each row is compared with what you saw when you apply.")]
         [(misplaced) (list "Written to a file that has been moved or replaced." 'failed "The file now at its path does not have your changes. They are kept.")]
         [else #f])])))

(define (%not-written-text p why)
  (cond
    ;; A file has no server to lose, so its own words say what became of it.
    [(and (failure? why) (eq? 'lost (failure-kind why)) (eq? 'postgres (%dialect-symbol p)))
     (string-append "The connection was lost before the server was asked to commit: " (failure-message why))]
    [(condition? why) (database/look:failure-text why)]
    [else "The save was stopped."]))

(define (%strip found connect)
  (apply database/look:strip (car found) (cadr found)
    (haml (:span (caddr found)))
    (map (lambda (what)
           (case what
             [(connect) (database/look:button connect "Connect again" "g" "Connect again  g")]
             [(ask) (database/look:button ask-here "Ask again" #f "Ask the server again")]
             [(go-on) (database/look:button go-on-here "Go on without knowing" #f "Keep the changes, knowing they may be written already")]
             [(stop) (database/look:button stop-here "Stop" #f "Stop writing  C-c C-k")]
             [else '()]))
      (cdddr found))))

(define (show-strip view)
  (let ([p (in view)])
    (and p
         (let ([found (%strip-text p)])
           (and found (%strip found ask-again))))))

(define (apply-button p)
  (let* ([changes (%changes p)] [c (%connection p)] [o (%page-outcome p)]
         [missing (find (lambda (c) (pair? (%required p c))) changes)]
         [blocked (cond
                    [(null? changes) "No change waits"]
                    [(not (writes? p)) "Read-only"]
                    [(and c (database/look:lost-session c)) "Not connected"]
                    [(database/editing:saving-refusal (%page-subject p)) => values]
                    [(%unsettled p) "Settle what is marked first"]
                    [(or (%restless p) (%first-alone p)) "One change needs a save of its own"]
                    [else #f])])
    (cond
      [(and missing (not blocked))
       (database/look:button apply-changes (string-append "Go to " (car (%required p missing))) "C-c C-c" "A value the change needs is missing")]
      [else
       (haml (:button.ui-button.database-primary ([type "button"] [tabindex "-1"] [aria-disabled (and blocked "true")] [title (or blocked "Write all of it in one transaction")]
                                                  [data-tuna-at (database/look:press-mark apply-changes)])
               (cond
                 [(and (not blocked) (or (%agreed p changes) (exists (lambda (c) (%note-of p c 'altered)) changes))) "Apply, as shown"]
                 [(production? p) (string-append "Apply to " (%name p))]
                 [else "Apply"])
               (:kbd.database-key "C-c C-c")))])))

(define (about-text p) (string-append (plural (length (%changes p)) "statement") ", one transaction"))

(define (%check-rows! t)
  (let* ([subject (database/table:subject t)] [c (database/table:connection t)]
         [mine (filter change-key (database/waiting:table-changes subject (database/table:schema t) (database/table:name t)))])
    (when (and (pair? mine) c (not (database/saving:under-way? c)) (not (database/saving:open-question c)))
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (guard (x [(or (cancelled? x) (failure? x)) (void)])
                (let ([relation (database/table:relation t)])
                  (for-each
                    (lambda (change there)
                      (let ([found (find-conflict change there)])
                        (when (or found (database/waiting:note subject (change-id change) 'conflict))
                          (database/waiting:set-note! subject (change-id change) 'conflict found))))
                    mine
                    (database/session:call (database/connections:lookups c) #f
                      (lambda (link tell)
                        (map (lambda (change)
                               (let ([page (read-row link (make-selection relation '() '() (snapshot-cut-length (change-seen change))) (change-key change))])
                                 (and (= 1 (page-count page)) (take-snapshot page 0))))
                          mine)))))))))))))

(define (%note-rows-read t what)
  (when (eq? what 'replaced) (%check-rows! t)))

(define (%connections-with-changes)
  (database/going:join-names
    (map (lambda (s) (format "~a has ~a" (database/connecting:subject-text s) (plural (length (database/waiting:changes s)) "change")))
      (database/waiting:subjects))))

(define (%may-kill? b)
  (let ([g (database/grid:of b)])
    (or (not g)
        (let* ([t (database/grid:grid-table g)] [subject (database/table:subject t)]
               [n (length (database/waiting:table-changes subject (database/table:schema t) (database/table:name t)))])
          (cond
            [(= n 0) #t]
            [(database/editing:saving-refusal subject) => (lambda (why) (ask:message why) #f)]
            [(ask:yes-or-no? (format "~a has ~a not applied. Discard ~a and close it? " (buffers:name b) (plural n "change") (if (= n 1) "it" "them")))
             (let ([lost (database/editing:lost-values subject
                           (map change-id (database/waiting:table-changes subject (database/table:schema t) (database/table:name t))))])
               (database/waiting:drop-table! subject (database/table:schema t) (database/table:name t))
               (unless (string=? lost "") (ask:message (string-append "Discarded" lost))))
             #t]
            [else #f])))))

(define (%may-leave? subject doing discards?)
  (let ([n (length (database/waiting:changes subject))] [name (database/connecting:subject-text subject)])
    (cond
      [(database/editing:saving-refusal subject) => (lambda (why) (ask:message why) #f)]
      [(or (= n 0) (not discards?)) #t]
      [(ask:yes-or-no? (format "~a has ~a not applied. ~a and discard ~a? " name (plural n "change") doing (if (= n 1) "it" "them")))
       (database/waiting:clear! subject)
       #t]
      [else #f])))

(define (%under-way)
  (find (lambda (c) (database/saving:under-way? c)) (database/connections:all)))

(define (%ending-question verb)
  (let loop ()
    (let ([c (%under-way)])
      (when c
        (unless (ask:yes-or-no? (format "Changes are being written to ~a. Stop writing them? " (database/connections:name c)))
          (error 'database (format "Tuna stays while changes are written to ~a" (database/connections:name c))))
        (vector-for-each
          (lambda (p)
            (when (eq? 'writing (%kind p)) (database/session:cancel! (%outcome-detail (%page-outcome p)))))
          (hashtable-values %pages))
        (%wait-for-answer! c)
        (loop))))
  (cond
    [(find (lambda (c) (database/saving:open-question c)) (database/connections:all))
     => (lambda (c) (format "It is not known whether changes were written to ~a. ~a Tuna without finding out? " (database/connections:name c) (if (eq? verb 'exit) "Leave" "Restart")))]
    [else
     (let ([open (database/editing:open-text #f)] [leave (if (eq? verb 'exit) "Leave" "Restart")])
       (cond
         [(pair? (database/waiting:subjects))
          (format "~a not applied~a. ~a Tuna without ~a? " (%connections-with-changes) (if open (string-append ", and " open) "") leave
            (if (and (= 1 (database/waiting:change-count)) (not open)) "it" "them"))]
         [open (format "~a. ~a Tuna without it? " open leave)]
         [else #f]))]))

;; The session tells of every request that ends.
(define %answered-waiting '())

(define (%wait-for-answer! c)
  (suspend (lambda (resume) (set! %answered-waiting (cons (cons c resume) %answered-waiting)))))

(define (%wake-answered! session)
  (let-values ([(done waiting) (partition (lambda (w) (not (database/saving:under-way? (car w)))) %answered-waiting)])
    (set! %answered-waiting waiting)
    (for-each (lambda (w) ((cdr w) void)) done)))

(define (%code-spans view client start end)
  (let ([p (in view)])
    (if (not p)
        '()
        (let* ([b (views:buffer view)] [doc (buffers:document b)] [spans '()])
          (let walk ([node (document:token doc 0)])
            (document:for-each-child node (document:node-start node) (document:node-end node)
              (lambda (child at)
                (when (and (document:node? child) (not (document:atom? child)) (fx< (document:node-start child) end) (fx> (document:node-end child) start))
                  (if (eq? (document:node-kind child) %code-name)
                      (set! spans (append (%sql-spans p doc child) spans))
                      (walk child))))))
          (reverse spans)))))

(define %code-name (buffers:kind-name (buffers:constructor-kind %code)))

(define (%sql-spans p doc node)
  (let* ([from (fx+ (document:node-start node) 1)] [text (document:text doc from (fx- (document:node-end node) 1))]
         [dialect (%dialect-symbol p)])
    (fold-left
      (lambda (spans t)
        (let ([face (case (token-type t)
                      [(string) faces:string]
                      [(number) faces:number]
                      [(word) (and (member (token-word text t) %sql-words) faces:keyword)]
                      [else #f])])
          (if face (cons (list (fx+ from (token-start t)) (fx+ from (token-end t)) (list (cons 'face face))) spans) spans)))
      '() (scan-tokens text dialect))))

(define %sql-words '("update" "set" "where" "insert" "into" "values" "delete" "from" "returning" "and" "or" "only" "abort" "null" "default" "collate" "is"))

(define (%describe-change node view)
  (let ([p (in view)])
    (and p
         (let* ([section (ui:section-at view)] [id (and section (document:node-attribute section 'value))] [changes (%changes p)])
           (let loop ([rest changes] [n 1])
             (cond [(null? rest) #f] [(eq? id (change-id (car rest))) (format "~a of ~a" n (length changes))] [else (loop (cdr rest) (fx+ n 1))]))))))

;; A table that the save did not write to says nothing of it, not even that
;; nothing was being written.
(define (table-strip subject table lost)
  (let* ([p (hashtable-ref %pages subject #f)] [o (and p (%page-outcome p))] [n (length (database/waiting:changes subject))])
    (cond
      [(and p (member table (%page-tables p))
            (or (%page-doubted? p) (and o (memq (%outcome-kind o) '(writing unknown checking running unclear unasked written kept misplaced fewer unplaced not-written)))))
       (let ([found (%strip-text p)])
         (and found (%strip found database/arranging:refresh)))]
      [(and lost (fx> n 0))
       (database/look:strip (format "Connection lost at ~a." (database/look:clock-text (database/session:since lost))) 'failed
         (haml (:span "These rows are as they were read."
                 (if (or o (and p (or (%question? p) (%page-doubted? p))))
                     ""
                     (format " ~a kept: nothing was being written." (if (fx= n 1) "Your change is" (format "Your ~a changes are" n))))))
         (database/look:button database/arranging:refresh "Connect again" "g" "Connect again  g"))]
      [else #f])))

(define (%page-about who)
  (let* ([subject (database/connecting:subject)] [p (and subject (hashtable-ref %pages subject #f))])
    (or p (error who "Nothing is open on this connection"))))

(commands:define-command (ask-here) "Asks again whether the changes were written." (%ask-again! (%page-about 'database/review:ask-here)))
(commands:define-command (go-on-here) "Goes on without knowing whether the changes were written." (%go-on! (%page-about 'database/review:go-on-here)))
(commands:define-command (stop-here) "Stops writing." (%stop! (%page-about 'database/review:stop-here)))

(define (%follow-waiting! subject)
  (let ([p (hashtable-ref %pages subject #f)])
    (when p
      (when (null? (database/waiting:changes subject)) (%page-doubted?-set! p #f))
      (when (memq (%kind p)
                  (if (null? (database/waiting:changes subject))
                      '(conflicts refused refused-all differences altered outgrown unmeasured must-be-alone locked not-written)
                      ;; A change made since is another matter.
                      '(written fewer unplaced)))
        (%forget-outcome! p)))))

(define (%forget-killed b)
  (let ([p (%buffer-page b)])
    (when p (%page-shown-set! p #f))))

(advice-add! batch-ended %follow-pages)
(hooks:add! database/session:changed %follow-session!)
(hooks:add! database/waiting:changed %follow-waiting!)
(hooks:add! database/session:changed %wake-answered!)
(hooks:add! database/table:changed %note-rows-read)
(hooks:add! buffers:kill-queries %may-kill?)
(hooks:add! buffers:killed %forget-killed)
(hooks:add! database/connecting:leave-queries %may-leave?)
(hooks:add! ending:questions %ending-question)
(tables:set! mode-icons:icons mode '(interface diff-multiple))
(tables:set! views:span-sources %code-spans 0)
(tables:set! views:position-describers %body %describe-change)
(keys:remap! keymap undo:undo undo-act)
(keys:remap! keymap ui:section-backward-sibling run-earlier)
(keys:remap! keymap ui:section-forward-sibling run-later)
(for-each (lambda (b) (keys:bind! keymap (car b) (cdr b)))
  (list (cons "RET" go-to-row) (cons "k" drop) (cons "C-/" undo-act) (cons "M-p" run-earlier) (cons "M-n" run-later)
        (cons "m" keep-mine-here) (cons "t" take-theirs) (cons "C-c C-c" apply-changes) (cons "C-c C-k" stop)
        (cons "X" discard-all) (cons "q" leave) (cons "g" ask-again)))
