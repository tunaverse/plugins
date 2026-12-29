#!tuna
(plugin (database editing))
(import (buffers) (document) (views) (layout) (layout-float) (commands) (keys) (modes) (hooks) (options) (tables) (editing) (kill-ring) (undo) (ask) (ui) (haml) (minibuffer)
        (database shown) (database driver) (database statement) (database catalogue) (database definitions) (database connections) (database session) (database terms)
        (database pages) (database changes) (database stored) (database waiting) (database saving)
        (database table) (database grid) (database look) (database going) (database row) (database value) (database moving) (database arranging) (database connecting))

(define %self (current-owner))

;; A connection that is closed will be opened as its definition says.
(define (read-only-connection? t)
  (let ([c (database/table:connection t)] [d (database/definitions:named (database/table:definition-name t))])
    (if (and c (memq c (database/connections:all)))
        (database/connections:read-only? c)
        (and d (eq? 'production (database/definitions:environment d))))))

(define (saving-refusal subject)
  (let ([c (database/connecting:open-of subject)] [name (database/connecting:subject-text subject)])
    (cond
      [(and c (database/saving:under-way? c)) (format "Changes are being written to ~a; wait for the answer" name)]
      [(and c (database/saving:open-question c)) (format "Whether the last changes were written to ~a is not known yet" name)]
      [else #f])))

(define (%read-only-reason relation)
  (let ([name (relation-name relation)])
    (case (relation-read-only relation)
      [(view) (format "~a is a view: its rows are changed in their tables" name)]
      [(children) (format "Other tables inherit from ~a, and some of these rows are theirs" name)]
      [(foreign-table) (format "~a is a foreign table: its rows are not edited here" name)]
      [(shadow-table) (format "~a holds a search index, which SQLite keeps itself" name)]
      [(virtual-table) (format "~a is a virtual table with no key, so its rows are not edited" name)]
      [else (and (not (relation-key relation))
                 (format "~a has no primary key and no unique column that is never NULL, so a row cannot be told from its twin" name))])))

(define (table-refusal t)
  (let ([relation (database/table:relation t)])
    (cond
      [(not (database/table:held t)) "The rows are not here yet"]
      [(%read-only-reason relation) => values]
      [(read-only-connection? t)
       (format "~a is production and open read-only. @ w turns writes on" (database/table:connection-name t))]
      [else (saving-refusal (database/table:subject t))])))

(define (%writable! who t)
  (let ([why (table-refusal t)]) (when why (error who why))))

(define (%column-refusal relation index kind)
  (let ([name (field-name (relation-column relation index))])
    (case (column-refusal relation index kind)
      [(generated) (format "~a is made from other columns by the database" name)]
      [(identity) (format "~a is numbered by the database, which writes it itself" name)]
      [(denied) (format "You may not change ~a" name)]
      [else #f])))

(define (value-editable? t i index)
  (and (not (%flagged? t i)) (not (column-refusal (database/table:relation t) index (if (database/table:new-row t i) 'add 'edit)))))

(define (null-settable? t i index)
  (and (value-editable? t i index) (field-nullable? (relation-column (database/table:relation t) index))))

(define (lost-values subject ids)
  (let ([found (database/waiting:takers subject ids)])
    (if (null? found)
        ""
        (string-append ". Its key is gone from "
          (database/going:join-names
            (map (lambda (taker)
                   (let* ([c (car taker)] [r (change-relation c)])
                     (format "~a of ~a~a, which lost it" (cdr taker) (if (eq? 'add (change-kind c)) "the new row of " "a row of ") (relation-name r))))
              found))))))

(define (%here who)
  (cond
    [(database/row:in (views:current))
     => (lambda (r)
          (let ([i (database/row:row-at r)])
            (unless i (error who "There is no row"))
            (values (database/row:row-grid r) r i (database/row:field-here r))))]
    [else
     (let ([g (database/grid:here who)])
       (unless (database/grid:some-row? g) (error who "There is no row"))
       (let-values ([(i k) (database/grid:point-cell g (views:current))])
         (values g #f i (database/grid:column-index g k))))]))

(define (%flagged? t i) (let ([c (database/table:change-at t i)]) (and c (eq? 'delete (change-kind c)))))

(define (%target t i)
  (cond
    [(database/table:new-row t i) => change-id]
    [(database/table:change-at t i) => change-seen]
    [else (database/table:snapshot t i)]))

(define (%target-key t target)
  (if (snapshot? target) (snapshot-key target) (list 'new target)))

(define (%target-change t target)
  (if (snapshot? target)
      (database/waiting:row-change (database/table:subject t) (database/table:schema t) (database/table:name t) (snapshot-key target))
      (database/waiting:change-of (database/table:subject t) target)))

(define (%waits subject)
  (let ([n (length (database/waiting:changes subject))])
    (cond [(fx= n 0) "No change waits"] [(fx= n 1) "1 change waits: x shows the SQL"] [else (format "~a changes wait: x shows the SQL" n)])))

(define (%say first subject)
  (ask:message (if (string=? first "") (%waits subject) (string-append first ". " (%waits subject)))))

(define (read-waiting! who subject c columns)
  (let* ([relation (change-relation c)] [connection (database/connecting:open-of subject)]
         [target (or (change-seen c) (change-id c))])
    (for-each
      (lambda (column)
        (let* ([index (relation-column-index relation column)] [w (assoc column (change-wanted c))]
               [seen (and (change-seen c) (snapshot-value (change-seen c) index))])
          (when (and w (string? (cdr w)))
            (let-values ([(stored misfit)
                          (database/session:call (database/connections:lookups connection) #f
                            (lambda (link tell) (read-stored link relation index (cdr w) seen)))])
              (cond
                [(saving-refusal subject) => (lambda (why) (error who why))])
              ;; Dropped or given other text meanwhile.
              (let ([now (database/waiting:change-of subject (change-id c))])
                (when (and now (equal? w (assoc column (change-wanted now))))
                  (database/waiting:set-value! subject target column stored)
                  (%note! subject (change-id c) 'unread column #f)
                  (%note! subject (change-id c) 'odd column
                    (and misfit (format "'~a' would be stored as ~a" (%shown-value stored) (%type-name-of (relation-column relation index) misfit))))))))))
      columns)))

;; An editor is orphaned when rows replaced took its cell while its text was
;; being read.
(define-record-type (%edit %make-edit edit?)
  (sealed #t)
  (fields view grid row index target kind initial current
          (mutable popup) (mutable found) (mutable found-for) (mutable more?) (mutable moved?) (mutable reading?) (mutable orphaned?)))

(define %edit-now #f)

(define (%typed e) (if (%edit-row e) (database/row:typed-text (%edit-row e)) (database/grid:typed-text (%edit-grid e))))

(define (%edit-table e) (database/grid:grid-table (%edit-grid e)))

(define (%edit-buffer e) (if (%edit-row e) (database/row:row-buffer (%edit-row e)) (database/grid:grid-buffer (%edit-grid e))))

(define (%there? e) (and (buffers:live? (%edit-buffer e)) (memq (%edit-view e) (layout:views)) (eq? (%edit-buffer e) (views:buffer (%edit-view e))) #t))

(define (editing-view) (and %edit-now (%edit-view %edit-now)))

(define (editing? view) (and %edit-now (eq? view (%edit-view %edit-now))))

(define (%close-popup! e)
  (let ([popup (%edit-popup e)])
    (when popup
      (%edit-popup-set! e #f)
      (let ([b (views:buffer popup)])
        (layout-float:close! popup)
        (buffers:kill! b)))))

(define (%close! e)
  (when (eq? e %edit-now)
    (set! %edit-now #f)
    (%close-popup! e)
    (when (buffers:live? (%edit-buffer e))
      (if (%edit-row e) (database/row:end-text! (%edit-row e)) (database/grid:end-text! (%edit-grid e))))
    (when (memq (%edit-view e) (layout:views))
      (views:remove-option! (%edit-view e) views:cursor-visible))))

(define (%read-failure c)
  (let ([text (database/look:failure-text c)])
    (if (and (failure? c) (failure-detail c)) (string-append text ". " (failure-detail c)) text)))

(define (%column t index) (relation-column (database/table:relation t) index))

(define (%read-value t target index text)
  (let ([c (database/table:connection t)]
        [relation (database/table:relation t)]
        [seen (and (snapshot? target) (snapshot-value target index))])
    (if (not (and c (memq c (database/connections:all)) (not (database/look:lost-session c))))
        (values 'unread text #f)
        (guard (x [(and (cancelled? x) (failure? (cancelled-reason x))) (values 'unread text #f)]
                  [(failure? x) (values 'refused (%read-failure x) #f)])
          (database/session:call (database/connections:lookups c) #f
            (lambda (link tell)
              (let ([json? (eq? 'json (field-kind (database/table:dialect t) (relation-column relation index)))])
                (if (and json? (eq? 'sqlite (database/table:dialect t))
                         (not (eqv? 1 (vector-ref (car (link-query link "select json_valid(" (bound text #f) ")")) 0))))
                    (values 'refused "This is not JSON" #f)
                    (let-values ([(stored misfit) (read-stored link relation index text seen)])
                      (values 'read stored misfit))))))))))

(define (%number-like s) (and (string? s) (string->number s 10)))

;; A number that only gains zeros is read as it was typed.
(define (%read-differently? text stored)
  (let ([shown (if (number? stored) (number->string stored) stored)])
    (and (string? shown) (not (string=? text shown))
         (let ([a (%number-like text)] [b (%number-like shown)]) (not (and a b (= a b)))))))

(define (%shown-value v) (cond [(not v) "NULL"] [(string? v) v] [(number? v) (number->string v)] [else "that"]))

(define (%note! subject id kind column value)
  (let ([had (or (database/waiting:note subject id kind) '())])
    (let ([rest (remp (lambda (n) (string=? column (car n))) had)])
      (database/waiting:set-note! subject id kind (let ([now (if value (cons (cons column value) rest) rest)]) (and (pair? now) now))))))

(define (%type-name-of f misfit)
  (let ([type (field-type f)])
    (format "~a in ~a ~a column" misfit (if (and (fx> (string-length type) 0) (memv (char-downcase (string-ref type 0)) '(#\a #\e #\i #\o #\u))) "an" "a") type)))

(define (%blocked t target)
  (let ([subject (database/table:subject t)])
    (cond
      [(saving-refusal subject) => values]
      [(not (snapshot? target))
       (and (not (database/waiting:change-of subject target)) "The new row is no longer waiting: it was applied or dropped")]
      [(let ([c (%target-change t target)]) (and c (eq? 'delete (change-kind c)))) "This row is flagged for deletion. u takes the flag off"]
      [else #f])))

(define (apply-value! t target index value text how misfit)
  (cond
    [(%blocked t target) => (lambda (why) (ask:message why) #f)]
    [else
     (let* ([subject (database/table:subject t)] [column (field-name (%column t index))])
       (when (database/waiting:set-value! subject target column value)
         (let ([c (%target-change t target)])
           (when c
             (%note! subject (change-id c) 'unread column (and (eq? how 'unread) #t))
             (%note! subject (change-id c) 'odd column
               (and misfit (format "'~a' would be stored as ~a" (%shown-value value) (%type-name-of (%column t index) misfit)))))))
       (cond
         [(eq? how 'unread) (%say "Not connected, so the database has not read it yet" subject)]
         [misfit (%say (format "'~a' would be stored as ~a" text (%type-name-of (%column t index) misfit)) subject)]
         [(and text (eq? how 'read) (%read-differently? text value)) (%say (format "~a is read as ~a" text (%shown-value value)) subject)]
         [else (%say "" subject)])
       #t)]))

(define (%keep! e value)
  (let ([t (%edit-table e)] [target (%edit-target e)] [index (%edit-index e)])
    (cond
      [(%blocked t target) => (lambda (why) (ask:message why) #f)]
      [(not (string? value)) (%close! e) (apply-value! t target index value #f 'given #f)]
      [else
       (let ([typed (%typed e)])
         (%edit-reading?-set! e #t)
         (ask:message "Reading…")
         ;; Not dynamic-wind, which would take the mark off while the task
         ;; waits for the answer.
         (let-values ([(how stored misfit)
                       (guard (x [#t (%edit-reading?-set! e #f) (raise x)])
                         (%read-value t target index value))])
           (%edit-reading?-set! e #f)
           (cond
             ;; Left meanwhile.
             [(not (or (%edit-orphaned? e) (and (eq? e %edit-now) (equal? typed (%typed e))))) #f]
             [(eq? how 'refused) (ask:message (if (%edit-orphaned? e) (string-append "Not kept: " stored) stored)) #f]
             [(%blocked t target) => (lambda (why) (ask:message why) #f)]
             [else (%close! e) (apply-value! t target index stored value how misfit)])))])))

(define (%candidate e)
  (let ([popup (%edit-popup e)] [found (%edit-found e)])
    (and popup (fx> (vector-length found) 0)
         (let ([i (ui:selected-row (%list-node popup) popup)]) (and i (fx< i (vector-length found)) (vector-ref found i))))))

(define (%unkept? e)
  (let ([typed (%typed e)])
    (and typed (or (not (string=? typed (%edit-initial e))) (and (memq (%edit-kind e) '(choice reference)) (%edit-moved? e))))))

(define (%finish! how)
  (let ([e %edit-now])
    (cond
      [(not e) #t]
      [(eq? how 'leave) (%close! e) #t]
      [(%edit-reading? e) (ask:message "Reading…") #f]
      [(or (not (buffers:live? (%edit-buffer e))) (not (%typed e))) (%close! e) #t]
      [else
       (let ([typed (%typed e)] [choice? (memq (%edit-kind e) '(choice reference))])
         (cond
           [(and (string=? typed (%edit-initial e)) (not (and choice? (eq? how 'take) (%edit-moved? e)))) (%close! e) #t]
           [(and choice? (eq? how 'take))
            ;; What was typed may be ahead of what was found for it.
            (unless (equal? typed (%edit-found-for e)) (%find-choices! e typed))
            (cond
              [(not (eq? e %edit-now)) #f]
              [(%candidate e) => (lambda (c) (%keep! e (vector-ref c 0)))]
              [else (%keep! e typed)])]
           [else (%keep! e typed)]))])))

(define (%edit-words e)
  (format "~a ~a is still being edited"
    (buffers:name (database/grid:grid-buffer (%edit-grid e))) (field-name (%column (%edit-table e) (%edit-index e)))))

(define (settle! subject)
  (or (let ([e %edit-now])
        (and e (equal? subject (database/table:subject (%edit-table e)))
             (begin
               (%finish! 'take)
               (and (eq? e %edit-now)
                    (begin
                      ;; Asked again as this command ends, it would say the
                      ;; refusal over what Apply says.
                      (set! %left-with (cons e (%typed e)))
                      (%edit-words e))))))
      (database/value:keep-all! subject)))

(define (open-text subject)
  (or (let ([e %edit-now])
        (and e (or (not subject) (equal? subject (database/table:subject (%edit-table e)))) (%unkept? e) (%edit-words e)))
      (database/value:unkept subject)))

(define (%open-count)
  (fx+ (if (and %edit-now (%unkept? %edit-now)) 1 0) (database/value:unkept-count)))

(define (%edit-help-text f)
  (string-append (field-short-type f) (if (field-nullable? f) "" ", not null")))

(define (%draw-help node view) (haml (:div.database-edit (views:draw-children view node))))

(define (%draw-help-foot node view)
  (let ([e %edit-now])
    (if (not (and e (eq? 'reference (%edit-kind e))))
        '()
        (let* ([t (%edit-table e)] [index (%edit-index e)] [k (database/table:foreign-key-of t index)] [n (vector-length (%edit-found e))])
          (haml (:div.database-edit-help
                  (:span (cond [(fx= n 0) "No row"] [(%edit-more? e) (string-append "first " (plural n "row"))] [else (plural n "row")])
                    " of " (foreign-key-other-table k))))))))

;; The buttons of the editor stand in the bar, since below the cell they
;; would cover the next row, and a click meant for that row would press one.
(define (bar-part view)
  (let ([e %edit-now])
    (and e (eq? view (%edit-view e))
         (let* ([t (%edit-table e)] [index (%edit-index e)] [f (%column t index)] [new? (not (snapshot? (%edit-target e)))])
           (haml (:span.database-editing
                   (:span (if (eq? 'binary (%edit-kind e)) "binary: only NULL" (%edit-help-text f)))
                   (when (field-nullable? f) (database/look:button set-null-here "NULL" "C-c C-n" "Set NULL  C-c C-n"))
                   (when (or (field-default f) (and new? (memq (field-generated f) '(by-default))))
                     (database/look:button set-default-here "default" "C-c C-d" "Set the default  C-c C-d"))
                   (when (%takes-empty? t e) (database/look:button set-empty-here "empty" "C-c C-e" "Set an empty string  C-c C-e"))))))))

(define (%takes-empty? t e)
  (and (eq? 'text (%edit-kind e)) (eq? 'text (field-kind (database/table:dialect t) (%column t (%edit-index e))))))

(define (%draw-choice e i)
  (let ([c (vector-ref (%edit-found e) i)])
    ;; WebKit gives a tap to the nearest button or link, which without one
    ;; here is a button of the rows below the list.
    (haml (:button.database-pick ([type "button"] [tabindex "-1"])
            (when (vector-ref c 1) (:span (vector-ref c 1))) (:span ([class (and (vector-ref c 1) "database-muted")]) (vector-ref c 2))))))

(buffers:define-kind %help-page (content nodes) (draw %draw-help))
(buffers:define-kind %help-foot (content atom) (stops none) (draw %draw-help-foot))

(define (%list-node popup) (document:token (buffers:document (views:buffer popup)) 1))

(define (%show-popup! e)
  (let* ([b (call-as-owner %self
              (lambda ()
                (let ([b (buffers:make (buffers:free-name " *edit*") (%help-page '() (ui:list '()) (%help-foot '())))])
                  (buffers:set-silent! b #t)
                  (buffers:with-buffer b (options:set-local! views:cursor-visible #f))
                  b)))]
         [view (%edit-view e)]
         [popup (layout-float:show-at! view (views:point view) b 'content 'content)])
    (%edit-popup-set! e popup)
    (%list-found! e)))

(define (%list-found! e)
  (let ([popup (%edit-popup e)] [found (%edit-found e)])
    (when popup
      (ui:set-rows! (views:buffer popup) (%list-node popup) (vector-length found)
        (lambda (i) (%draw-choice e i))
        (lambda (i) (%take! e i)))
      (when (fx> (vector-length found) 0)
        (ui:select-row! (%list-node popup) popup
          (let loop ([i 0])
            (cond
              [(or (not (equal? "" (%edit-found-for e))) (fx= i (vector-length found))) 0]
              [(equal? (%edit-current e) (vector-ref (vector-ref found i) 0)) i]
              [else (loop (fx+ i 1))])))))))

(define (%take! e i)
  (when (and (eq? e %edit-now) (not (%edit-reading? e)) (fx< i (vector-length (%edit-found e))))
    (let ([view (%edit-view e)])
      (when (memq view (layout:views)) (layout:select! view))
      (%keep! e (vector-ref (vector-ref (%edit-found e) i) 0)))))

(define (%contains? text part)
  (let ([text (string-downcase text)] [part (string-downcase part)])
    (let ([n (string-length part)])
      (let loop ([i 0]) (and (fx<= (fx+ i n) (string-length text)) (or (string=? part (substring text i (fx+ i n))) (loop (fx+ i 1))))))))

(define %most-choices 8)

(define (%value-text v) (cond [(not v) "NULL"] [(string? v) v] [(number? v) (number->string v)] [else ""]))

;; Run on the session's thread.
(define (%reference-rows link key typed dialect-sym)
  (let* ([relation (read-relation link (foreign-key-other-schema key) (foreign-key-other-table key))]
         [column (car (foreign-key-other-columns key))]
         [at (relation-column-index relation column)]
         [kind (lambda (i) (field-kind dialect-sym (relation-column relation i)))]
         [label (let loop ([i 0])
                  (cond [(fx= i (vector-length (relation-columns relation))) #f]
                        [(and (not (fx= i at)) (field-readable? (relation-column relation i)) (eq? 'text (kind i))) (field-name (relation-column relation i))]
                        [else (loop (fx+ i 1))]))]
         [label-at (and label (relation-column-index relation label))]
         ;; The row whose key is what was typed comes first, or one that only
         ;; holds it in its key could be taken for it.
         [queries
           (cond
             [(string=? typed "") (list '())]
             [else
              (append
                (if (or (not (eq? 'number (kind at))) (%number-like typed)) (list (list (make-term 'equal column typed))) '())
                (if (eq? 'number (kind at)) '() (list (list (make-term 'contains column typed))))
                (if label (list (list (make-term 'contains label typed))) '()))])])
    (define (result found)
      (let ([n (length found)])
        (values (list->vector (list-head (reverse found) (fxmin n %most-choices))) (fx> n %most-choices))))
    (let next ([queries queries] [found '()])
      (if (or (null? queries) (fx> (length found) %most-choices))
          (result found)
          ;; A text that is no value of the key's type equals none.
          (let ([page (guard (x [(and (failure? x) (not (memq (failure-kind x) '(lost interrupted)))) #f])
                        (read-first link (make-selection relation '() (car queries) 60) (fx+ %most-choices 1)))])
            (let row ([i 0] [found found])
              (if (or (not page) (fx= i (page-count page)) (fx> (length found) %most-choices))
                  (next (cdr queries) found)
                  (let ([v (page-value page i at)])
                    (row (fx+ i 1)
                      (if (exists (lambda (c) (equal? v (vector-ref c 0))) found)
                          found
                          (cons (vector v (%value-text v) (if label-at (cell-text 'text (page-value page i label-at) (page-cut page i label-at)) "")) found)))))))))))

(define (%new-choices e key typed)
  (let* ([t (%edit-table e)] [subject (database/table:subject t)] [column (car (foreign-key-other-columns key))])
    (filter values
      (map (lambda (c)
             (let ([name (database/table:new-row-name subject (change-id c))])
               (and (not (eqv? (change-id c) (%edit-target e)))
                    (or (string=? typed "") (%contains? name typed))
                    (vector (make-given c column) "new row" name))))
           (database/waiting:new-rows subject (foreign-key-other-schema key) (foreign-key-other-table key))))))

(define (%find-choices! e typed)
  (let* ([t (%edit-table e)] [index (%edit-index e)] [f (%column t index)])
    (define (found! choices more?)
      (%edit-found-set! e choices)
      (%edit-found-for-set! e typed)
      (%edit-more?-set! e more?)
      (%edit-moved?-set! e #f)
      (%list-found! e))
    (case (%edit-kind e)
      [(choice)
       (let* ([all (field-choices (database/table:dialect t) f)]
              [starts (filter (lambda (c) (and (fx>= (string-length c) (string-length typed)) (string-ci=? typed (substring c 0 (string-length typed))))) all)]
              [others (filter (lambda (c) (and (not (member c starts)) (%contains? c typed))) all)])
         (found! (list->vector (map (lambda (c) (vector c #f c)) (append starts others))) #f))]
      [(reference)
       (let ([c (database/table:connection t)] [key (database/table:foreign-key-of t index)] [dialect (database/table:dialect t)])
         (let-values ([(rows more?)
                       (if (and c (memq c (database/connections:all)) (not (database/look:lost-session c)))
                           (guard (x [(failure? x) (ask:message (database/look:failure-text x)) (values (vector) #f)]
                                     [(and (cancelled? x) (or (failure? (cancelled-reason x)) (eq? 'replaced (cancelled-reason x)))) (values #f #f)])
                             (database/session:call (database/connections:lookups c) 'choices
                               (lambda (link tell) (%reference-rows link key typed dialect))))
                           (values (vector) #f))])
           ;; A later text's rows are on their way, or the editor is gone.
           (when (and rows (eq? e %edit-now) (equal? typed (%typed e)))
             (found! (list->vector (append (%new-choices e key typed) (vector->list rows))) more?))))]
      [else (void)])))

(define (%kind t index v cut width)
  (let* ([f (%column t index)] [kind (field-kind (database/table:dialect t) f)] [key (database/table:foreign-key-of t index)])
    (cond
      [(eq? kind 'binary) 'binary]
      [(and key (null? (cdr (foreign-key-columns key)))) 'reference]
      [(field-choices (database/table:dialect t) f) 'choice]
      [(or cut (eq? kind 'json)) 'buffer]
      ;; Spaces at the ends are drawn as marks and can be typed, a line
      ;; break or a tab cannot.
      [(and v (real-value? v)
            (let ([text (whole-text kind v)])
              (or (and width (fx> (text-columns text) width))
                  (exists (lambda (c) (memv c '(#\tab #\newline #\return #\nul))) (string->list text)))))
       'buffer]
      [else 'text])))

(define (%initial t index kind v)
  (cond
    [(memq kind '(choice reference binary)) ""]
    [(and v (real-value? v)) (whole-text (field-kind (database/table:dialect t) (%column t index)) v)]
    [else ""]))

(define (%check-editable! who t i index)
  (%writable! who t)
  (unless index (error who "No field is here"))
  (when (%flagged? t i) (error who "This row is flagged for deletion. u takes the flag off"))
  (let ([why (%column-refusal (database/table:relation t) index (if (database/table:new-row t i) 'add 'edit))])
    (when why (error who why))))

(define (%begin! who g r i index)
  (let ([t (database/grid:grid-table g)])
    (%check-editable! who t i index)
    (%finish! 'typed)
    (let* ([view (views:current)]
           [v (database/table:value t i index)] [cut (database/table:cut t i index)]
           [k (and (not r) (database/grid:place-of-column g index))]
           [kind (%kind t index v cut (and k (database/grid:column-width g k)))])
      (unless (or r k) (error who "That column is hidden"))
      (if (eq? kind 'buffer)
          (%edit-in-buffer! who g i index)
          (let* ([target (%target t i)] [initial (%initial t index kind v)])
            (if r
                (database/row:begin-text! r index initial)
                (database/grid:begin-text! g i k initial))
            (let ([e (%make-edit view g r index target kind initial v #f (vector) #f #f #f #f #f)])
              (set! %edit-now e)
              (views:set-option! view views:cursor-visible #t)
              (views:set-mark! view #f)
              (views:set-point! view (fx+ (car (%text-range e)) (string-length initial)))
              (when (memq kind '(choice reference))
                (%show-popup! e)
                (%find-choices! e ""))
              (ask:message
                (case kind
                  [(binary) "Binary: C-c C-n sets NULL, C-g leaves it as it was"]
                  [(choice reference) "Type to narrow. RET takes the one chosen, C-g leaves it as it was"]
                  [else "RET keeps it, TAB keeps it and edits the next, C-g leaves it as it was"]))))))))

(define (%text-range e)
  (if (%edit-row e)
      (database/row:value-range (%edit-row e))
      (let ([cell (database/grid:editing-cell (%edit-grid e))])
        (database/grid:cell-range (%edit-grid e) (car cell) (cdr cell)))))

(define (%row-as-read t key opened)
  (let ([i (database/table:row-index t key)] [c (database/table:connection t)])
    (cond
      [i (database/table:snapshot t i)]
      [(not (and c (memq c (database/connections:all)) (not (database/look:lost-session c)))) 'unknown]
      [else
       (let ([relation (database/table:relation t)])
         (database/session:call (database/connections:lookups c) #f
           (lambda (link tell)
             (let ([page (read-row link (make-selection relation '() '() (snapshot-cut-length opened)) key)])
               (and (= 1 (page-count page)) (take-snapshot page 0))))))])))

(define (%row-now g key opened)
  (let* ([t (database/grid:grid-table g)] [subject (database/table:subject t)])
    (cond
      [(not (buffers:live? (database/grid:grid-buffer g))) (values "The table was closed since this was opened" #f)]
      [(not opened)
       (if (database/waiting:change-of subject (cadr key))
           (values #f (cadr key))
           (values "The new row is no longer waiting: it was applied or dropped" #f))]
      [else
       (let* ([c (database/waiting:row-change subject (database/table:schema t) (database/table:name t) key)]
              [now (if (and c (eq? 'delete (change-kind c))) 'flagged (%row-as-read t key opened))])
         (cond
           [(eq? now 'flagged) (values "This row is flagged for deletion. u takes the flag off" #f)]
           [(eq? now 'unknown) (values "The row is not among those read, and there is no connection to look for it" #f)]
           [(not now) (values "The row is not there any more" #f)]
           [(pair? (snapshot-differences opened now))
            (values (format "The row was written since this was opened: ~a" (database/going:join-names (snapshot-differences opened now))) #f)]
           [else (values #f (if c (change-seen c) now))]))])))

(define (%edit-in-buffer! who g i index)
  (let* ([t (database/grid:grid-table g)] [kind (field-kind (database/table:dialect t) (%column t index))]
         [view (views:current)] [key (database/table:row-key t i)]
         [opened (and (not (database/table:new-row t i)) (database/table:snapshot t i))]
         [row (database/going:row-text g i)]
         [text (database/value:whole-text-of t i index kind)])
    (when (database/going:shows? (if (database/row:in view) (or (layout:find-view (database/grid:grid-buffer g)) view) view) g)
      (let ([initial (if (eq? kind 'json) (json-layout text) text)])
        (database/value:edit! g index initial row
          (lambda (typed)
            (cond
              [(string=? typed initial) #t]
              [(table-refusal t) => (lambda (why) (ask:message why) #f)]
              [else
               (let-values ([(why target) (%row-now g key opened)])
                 (cond
                   [why (ask:message (string-append why ". C-c C-k leaves this text")) #f]
                   [else
                    ;; JSON kept on one line stays on one.
                    (let ([value (if (and (eq? kind 'json) (not (exists (lambda (c) (char=? c #\newline)) (string->list text)))) (json-compact typed) typed)])
                      (let-values ([(how stored misfit) (%read-value t target index value)])
                        (cond
                          [(eq? how 'refused) (ask:message stored) #f]
                          [else (apply-value! t target index stored (and (not (eq? kind 'json)) value) how misfit)])))]))])))))))

(define (%choice-move! n)
  (let ([e %edit-now])
    (when (and e (%edit-popup e) (fx> (vector-length (%edit-found e)) 0))
      (let* ([popup (%edit-popup e)] [at (or (ui:selected-row (%list-node popup) popup) 0)])
        (%edit-moved?-set! e #t)
        (ui:select-row! (%list-node popup) popup (fxmod (fx+ at n) (vector-length (%edit-found e))))))))

(define (%editor who) (or %edit-now (error who "Nothing is being edited")))

;; What is typed while the text is read would be lost with the answer.
(define (%typing who)
  (let ([e (%editor who)])
    (when (%edit-reading? e) (error who "Reading…"))
    e))

(tables:define-table editing-keymap "Keys while a value is typed in a cell or a field.")

(modes:define-minor-mode editing-value? "Whether a value is being typed in the current view."
  (state () (and %edit-now (eq? (views:current) (%edit-view %edit-now)) #t))
  (depth -30)
  (lighter "Edit")
  (keymap editing-keymap))

(commands:define-command (type [char (keys:typed-char)])
  "Types CHAR into the value."
  (%typing 'database/editing:type)
  (editing:self-insert 1 char))

(commands:define-command (finish) "Keeps what was typed, or takes the choice selected." (%editor 'database/editing:finish) (%finish! 'take))
(commands:define-command (cancel) "Leaves the value as it was." (%editor 'database/editing:cancel) (%finish! 'leave))

(commands:define-command (finish-next) "Keeps it and edits the next value." (%step! 'database/editing:finish-next 1))
(commands:define-command (finish-previous) "Keeps it and edits the value before." (%step! 'database/editing:finish-previous -1))

(define (%step! who by)
  (let* ([e (%editor who)] [g (%edit-grid e)] [r (%edit-row e)] [t (%edit-table e)] [view (%edit-view e)]
         [key (%target-key t (%edit-target e))] [index (%edit-index e)])
    (when (%finish! 'take)
      (let ([i (database/table:row-index t key)])
        (when (and i (memq view (layout:views)))
          (views:with-view view
            (if r
                (begin
                  (commands:run (if (fx> by 0) database/row:next-field database/row:previous-field))
                  (let ([next (database/row:field-here r)])
                    (when (and next (not (eqv? next index))) (%begin! who g r (database/row:row-at r) next))))
                (let ([n (database/grid:column-count g)] [rows (database/grid:rows g)])
                  (let loop ([i i] [k (database/grid:place-of-column g index)])
                    (let*-values ([(k) (values (fx+ k by))]
                                  [(i k) (cond [(fx>= k n) (values (fx+ i 1) 0)] [(fx< k 0) (values (fx- i 1) (fx- n 1))] [else (values i k)])])
                      (when (fx< -1 i rows)
                        (let ([index (database/grid:column-index g k)])
                          (if (or (column-refusal (database/table:relation t) index (if (database/table:new-row t i) 'add 'edit)) (%flagged? t i))
                              (loop i k)
                              (begin
                                (database/grid:go! g view i k)
                                (%begin! who g #f i index)))))))))))))))

(define (%set-here! who value refused)
  (let* ([e (%typing who)] [t (%edit-table e)] [index (%edit-index e)])
    (when (refused (%column t index)) (error who (format "~a takes no such value" (field-name (%column t index)))))
    (let ([view (%edit-view e)])
      (when (memq view (layout:views)) (layout:select! view)))
    (%keep! e value)))

(commands:define-command (set-null-here) "Sets NULL." (%set-here! 'database/editing:set-null-here #f (lambda (f) (not (field-nullable? f)))))
(commands:define-command (set-default-here) "Sets the column's default." (%set-here! 'database/editing:set-default-here 'default (lambda (f) (not (or (field-default f) (eq? 'by-default (field-generated f)))))))
(commands:define-command (set-empty-here) "Sets an empty string." (%set-here! 'database/editing:set-empty-here "" (lambda (f) #f)))

(commands:define-command (yank) "Puts the last kill into the value."
  (%typing 'database/editing:yank)
  (commands:run editing:yank))
(commands:define-command (undo-typing) "Takes back what was typed."
  (%typing 'database/editing:undo-typing)
  (commands:run undo:undo))

(commands:define-command (next-choice) "Selects the next choice." (%choice-move! 1))
(commands:define-command (previous-choice) "Selects the choice before." (%choice-move! -1))

(commands:define-command (field-start) "Goes to the start of the value."
  (let ([e (%editor 'database/editing:field-start)]) (views:set-point! (%edit-view e) (car (%text-range e)))))
(commands:define-command (field-end) "Goes to the end of the value."
  (let ([e (%editor 'database/editing:field-end)]) (views:set-point! (%edit-view e) (cdr (%text-range e)))))
(commands:define-command (kill-to-end) "Kills the rest of the value."
  (let* ([e (%typing 'database/editing:kill-to-end)] [view (%edit-view e)] [end (cdr (%text-range e))] [p (views:point view)])
    (when (fx< p end)
      (kill-ring:push! (list (document:text (buffers:document (%edit-buffer e)) p end)))
      (buffers:replace! (%edit-buffer e) p end ""))))
(commands:define-command (backward-delete) "Deletes the character before point."
  (let* ([e (%typing 'database/editing:backward-delete)])
    (when (fx> (views:point (%edit-view e)) (car (%text-range e))) (commands:run editing:delete-backward-char))))
(commands:define-command (forward-delete) "Deletes the character after point."
  (let* ([e (%typing 'database/editing:forward-delete)])
    (when (fx< (views:point (%edit-view e)) (cdr (%text-range e))) (commands:run editing:delete-char))))
(commands:define-command (move-left) "Moves left in the value."
  (let ([e (%editor 'database/editing:move-left)])
    (when (fx> (views:point (%edit-view e)) (car (%text-range e))) (commands:run editing:backward-char))))
(commands:define-command (move-right) "Moves right in the value."
  (let ([e (%editor 'database/editing:move-right)])
    (when (fx< (views:point (%edit-view e)) (cdr (%text-range e))) (commands:run editing:forward-char))))

(commands:define-command (click-while-editing [event (keys:command-event)])
  "Puts the cursor where the value was clicked, or keeps it and goes where the click was."
  (let* ([e (%editor 'database/editing:click-while-editing)] [posn (keys:event-start event)]
         [view (views:posn-view posn)] [p (views:posn-point posn)] [range (%text-range e)])
    (cond
      [(and (eq? view (%edit-view e)) p (fx<= (car range) p (cdr range))) (views:set-point! view p)]
      [(%finish! 'typed)
       (commands:run (if (database/row:in view) database/row:select-field database/moving:select-cell))])))

(commands:define-command (edit)
  "Edits the value at point, in its cell or field."
  (let-values ([(g r i index) (%here 'database/editing:edit)])
    (%begin! 'database/editing:edit g r i index)))

(commands:define-command (edit-or-list)
  "Edits the field at point, or on a table that references the row, lists its rows."
  (if (database/row:field-here (database/row:in (views:current)))
      (commands:run edit)
      (commands:run database/row:follow)))

(commands:define-command (edit-clicked [event (keys:command-event)])
  "Edits the value double-clicked."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)])
    (cond
      [(database/row:in view)
       (commands:run database/row:select-field)
       (views:with-view (database/look:turn-to! posn) (commands:run edit))]
      [(database/grid:in view)
       (database/moving:turn-to-cell! event)
       (views:with-view view (commands:run edit))]
      [else (void)])))

(commands:define-command (set-null)
  "Sets the value at point to NULL."
  (let-values ([(g r i index) (%here 'database/editing:set-null)])
    (let ([t (database/grid:grid-table g)])
      (%check-editable! 'database/editing:set-null t i index)
      (unless (field-nullable? (%column t index)) (error 'database/editing:set-null (format "~a is NOT NULL" (field-name (%column t index)))))
      (apply-value! t (%target t i) index #f #f 'given #f))))

(define (%rows-meant g r i)
  (let* ([t (database/grid:grid-table g)] [marks (database/table:marks t)])
    (cond
      [r (values (list i) 0)]
      [(fx> (hashtable-size marks) 0)
       (let ([rows (filter values (map (lambda (key) (database/table:row-index t key)) (vector->list (hashtable-keys marks))))])
         (values (list-sort fx< rows) (fx- (hashtable-size marks) (length rows))))]
      [(database/grid:rectangle g (views:current))
       => (lambda (rect) (values (map (lambda (n) (fx+ n (vector-ref rect 0))) (iota (fx+ 1 (fx- (vector-ref rect 1) (vector-ref rect 0))))) 0))]
      [else (values (list i) 0)])))

(commands:define-command (flag)
  "Flags the row, the region's rows or the marked ones for deletion; a new row is dropped."
  (let-values ([(g r i index) (%here 'database/editing:flag)])
    (let ([t (database/grid:grid-table g)])
      (%writable! 'database/editing:flag t)
      (let-values ([(rows left) (%rows-meant g r i)])
        (when (null? rows) (error 'database/editing:flag (string-append (plural left "marked row") " not read, so nothing was flagged")))
        (let* ([subject (database/table:subject t)] [new (filter (lambda (i) (database/table:new-row t i)) rows)]
               [targets (map (lambda (i) (%target t i)) rows)]
               [lost (lost-values subject (map (lambda (i) (change-id (database/table:new-row t i))) new))])
          (database/waiting:delete! subject targets)
          (hashtable-clear! (database/table:marks t))
          (unless r
            (views:set-mark! (views:current) #f)
            (when (and (null? (cdr rows)) (null? new))
              (let-values ([(j k) (database/grid:point-cell g (views:current))]) (database/grid:go! g (views:current) (fx+ j 1) k))))
          (let ([flagged (fx- (length rows) (length new))])
            (%say (string-append
                    (cond [(fx= flagged 0) (if (fx= (length new) 1) "New row dropped" (format "~a new rows dropped" (length new)))]
                          [else (string-append "Flagged " (plural flagged "row") " for deletion")])
                    (if (fx= left 0) "" (format ". ~a not read ~a left" (plural left "marked row") (if (fx= left 1) "was" "were")))
                    lost)
              subject)))))))

(define (%goto-new-row! g r id)
  (let ([t (database/grid:grid-table g)])
    (let ([i (database/table:row-index t (list 'new id))])
      (when i
        (let ([view (if r (layout:find-view (database/grid:grid-buffer g)) (views:current))])
          (when view
            (let loop ([k 0])
              (if (and (fx< (fx+ k 1) (database/grid:column-count g))
                       (memq (database/table:value t i (database/grid:column-index g k)) '(default)))
                  (loop (fx+ k 1))
                  (database/grid:go! g view i k)))))))))

;; A new row stands before the first, so that one has to be held.
(define (%with-first-rows! who g)
  (let ([t (database/grid:grid-table g)])
    (when (database/table:more-before? t)
      (database/going:needs-connection! t)
      (database/table:while-waiting t "Reading the first rows"
        (lambda () (database/table:read! t 'first (database/table:coming-order t) (database/table:coming-terms t)))))))

(define (%add-row! who g r wanted)
  (let* ([t (database/grid:grid-table g)] [view (views:current)])
    (%with-first-rows! who g)
    (let ([id (database/waiting:add! (database/table:subject t) (database/table:relation t) wanted)])
      (when (memq view (layout:views))
        (views:with-view view (%goto-new-row! g r id)))
      (%say (if (null? wanted) "New row" "Row duplicated") (database/table:subject t)))))

(commands:define-command (new-row)
  "Adds a row, before the first."
  (let* ([r (database/row:in (views:current))] [g (if r (database/row:row-grid r) (database/grid:here 'database/editing:new-row))] [t (database/grid:grid-table g)])
    (%writable! 'database/editing:new-row t)
    (%finish! 'typed)
    (%add-row! 'database/editing:new-row g r '())))

;; Not the key's, which would be taken.
(define (%copy-of t i)
  (let* ([relation (database/table:relation t)] [c (database/table:change-at t i)]
         [columns (filter (lambda (index)
                            (let ([f (relation-column relation index)])
                              (and (field-readable? f) (not (column-refusal relation index 'add)) (not (database/table:key-column? t index)))))
                    (iota (vector-length (relation-columns relation))))]
         [raw (lambda (index) (and c (assoc (field-name (relation-column relation index)) (change-wanted c))))]
         [cut (filter (lambda (index) (and (not (raw index)) (database/table:cut t i index))) columns)]
         [whole (if (null? cut)
                    '()
                    (begin
                      (database/going:needs-connection! t)
                      (let-values ([(page row) (database/table:held-place t i)])
                        (let ([names (map (lambda (index) (field-name (relation-column relation index))) cut)])
                          (map cons cut
                            (database/session:call (database/connections:lookups (database/table:connection t)) #f
                              (lambda (link tell) (whole-values link page row names))))))))])
    (filter values
      (map (lambda (index)
             (let* ([f (relation-column relation index)]
                    [v (cond [(raw index) => cdr] [(assv index whole) => cdr]
                             [(database/table:new-row t i) 'default]
                             [else (database/table:stored t i index)])])
               (and (not (eq? v 'default)) (or v (field-default f)) (cons (field-name f) v))))
        columns))))

(commands:define-command (duplicate)
  "Adds a row with the values of the row at point, but for its key."
  (let-values ([(g r i index) (%here 'database/editing:duplicate)])
    (let ([t (database/grid:grid-table g)])
      (%writable! 'database/editing:duplicate t)
      (%add-row! 'database/editing:duplicate g r (%copy-of t i)))))

(commands:define-command (unmark-or-put-back)
  "Takes the mark off the row, or those of the region; else puts back the changed value at point; else the row."
  (let-values ([(g r i index) (%here 'database/editing:unmark-or-put-back)])
    (let* ([t (database/grid:grid-table g)] [subject (database/table:subject t)] [marks (database/table:marks t)])
      (cond
        [(and (not r)
              (or (hashtable-contains? marks (database/table:row-key t i))
                  (and (database/grid:rectangle g (views:current)) (fx> (hashtable-size marks) 0))))
         (commands:run database/arranging:unmark)]
        [(database/table:change-at t i)
         => (lambda (c)
              (let ([why (saving-refusal subject)]) (when why (error 'database/editing:unmark-or-put-back why)))
              (case (change-kind c)
                [(add) (let ([lost (lost-values subject (list (change-id c)))])
                         (database/waiting:drop! subject (change-id c))
                         (%say (string-append "New row dropped" lost) subject))]
                [(delete) (database/waiting:drop! subject (change-id c)) (%say "The row is no longer flagged for deletion" subject)]
                [else
                 (if (and index (database/table:changed? t i index))
                     (let ([name (field-name (%column t index))])
                       (database/waiting:put-back! subject name c)
                       (%say (string-append name " put back") subject))
                     (begin (database/waiting:drop! subject (change-id c)) (%say "The row's changes put back" subject)))]))]
        [(and (not r) (fx> (hashtable-size marks) 0)) (commands:run database/arranging:unmark)]
        [else (error 'database/editing:unmark-or-put-back "Nothing to put back here")]))))

(commands:define-command (discard)
  "Discards the changes that wait for this table, after asking."
  (let* ([r (database/row:in (views:current))] [g (if r (database/row:row-grid r) (database/grid:here 'database/editing:discard))] [t (database/grid:grid-table g)]
         [subject (database/table:subject t)] [name (database/table:name t)]
         [n (length (database/waiting:table-changes subject (database/table:schema t) name))])
    (when (fx= n 0) (error 'database/editing:discard (format "No change to ~a waits" name)))
    (let ([why (saving-refusal subject)]) (when why (error 'database/editing:discard why)))
    (%finish! 'leave)
    (when (ask:yes-or-no? (format "Discard ~a to ~a? " (plural n "change") name))
      (let ([lost (lost-values subject (map change-id (database/waiting:table-changes subject (database/table:schema t) name)))])
        (database/waiting:drop-table! subject (database/table:schema t) name)
        (%say (format "Discarded the changes to ~a~a" name lost) subject)))))

(define (%subject-here who)
  (cond
    [(database/connecting:subject) => values]
    [else (error who "No connection is here")]))

(commands:define-command (undo-change)
  "Takes back the last change."
  (let* ([subject (%subject-here 'database/editing:undo-change)])
    (let ([why (saving-refusal subject)]) (when why (error 'database/editing:undo-change why)))
    (if (database/waiting:undo! subject)
        (%say "Undone" subject)
        (ask:message "No change to take back"))))

;; Rows about to be replaced take the cell with them, so what was typed is
;; kept first.
(define (%keep-before-replaced t what)
  (let ([e %edit-now])
    (when (and e (eq? what 'replacing) (eq? t (%edit-table e)))
      (cond
        [(%edit-reading? e)
         (%edit-orphaned?-set! e #t)
         (%close! e)]
        [else
         (let ([typed (%typed e)] [target (%edit-target e)] [index (%edit-index e)])
           (let ([changed? (and typed (not (string=? typed (%edit-initial e))) (not (eq? 'binary (%edit-kind e))))])
             (%close! e)
             (when changed?
               (call-as-owner %self
                 (lambda ()
                   (spawn-task
                     (lambda (restore)
                       (let-values ([(how stored misfit) (%read-value t target index typed)])
                         (if (eq? how 'refused)
                             (ask:message (format "Not kept: ~a" stored))
                             (apply-value! t target index stored typed how misfit))))))))))]))))

(define %looked-for #f)
;; The editor and text last kept on leaving it. Refused, it stays open, and
;; asking again at every batch would ask the database without end.
(define %left-with #f)

(define (%follow-editor!)
  (let ([e %edit-now])
    (when (and e (not (%edit-reading? e)))
      (cond
        [(not (buffers:live? (%edit-buffer e))) (%close! e)]
        [(not (%typed e)) (%close! e) (ask:message "The row being edited is gone")]
        [(or (not (%there? e))
             (and (not (eq? (layout:selected-view) (%edit-view e)))
                  (not (eq? (layout:selected-view) (%edit-popup e)))
                  (not (minibuffer:current-prompt))))
         (let ([left (cons e (%typed e))])
           (unless (equal? left %left-with)
             (set! %left-with left)
             (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%finish! 'typed)))))))]
        [(begin (set! %left-with #f) (memq (%edit-kind e) '(choice reference)))
         (let ([typed (%typed e)])
           (unless (or (equal? typed (%edit-found-for e)) (equal? (cons e typed) %looked-for))
             (set! %looked-for (cons e typed))
             (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%find-choices! e typed)))))))]))))

(define (%after-batch ended)
  (guard (c [(not (cancelled? c)) (report c)]) (%follow-editor!))
  (ended))

(advice-add! batch-ended %after-batch)
(hooks:add! database/waiting:open-texts %open-count)
(hooks:add! database/table:changed %keep-before-replaced)
(tables:set! views:previews type "insert")

(for-each (lambda (b) (keys:bind! editing-keymap (car b) (cdr b)))
  (list (cons "<printing-char>" type) (cons "SPC" type)
        (cons "DEL" backward-delete) (cons "C-d" forward-delete) (cons "<delete>" forward-delete)
        (cons "C-f" move-right) (cons "<right>" move-right) (cons "C-b" move-left) (cons "<left>" move-left)
        (cons "C-a" field-start) (cons "<home>" field-start) (cons "C-e" field-end) (cons "<end>" field-end)
        (cons "C-k" kill-to-end) (cons "C-y" yank) (cons "C-/" undo-typing)
        (cons "C-n" next-choice) (cons "<down>" next-choice) (cons "C-p" previous-choice) (cons "<up>" previous-choice)
        (cons "RET" finish) (cons "C-g" cancel) (cons "ESC" cancel) (cons "TAB" finish-next) (cons "S-TAB" finish-previous)
        (cons "C-c C-n" set-null-here) (cons "C-c C-d" set-default-here) (cons "C-c C-e" set-empty-here)
        (cons "<down-mouse-1>" click-while-editing) (cons "<double-down-mouse-1>" click-while-editing) (cons "<triple-down-mouse-1>" click-while-editing)
        (cons "<mouse-1>" keys:ignore) (cons "<double-mouse-1>" keys:ignore) (cons "<triple-mouse-1>" keys:ignore) (cons "<drag-mouse-1>" keys:ignore)))
