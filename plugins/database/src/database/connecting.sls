#!tuna
(plugin (database connecting))
(import (buffers) (views) (layout) (ask) (commands) (hooks) (completion) (saved) (faces) (tables)
        (database shown) (database driver) (database catalogue) (database definitions) (database connections) (database session)
        (database table) (database grid) (database look) (database going) (database structure))

(hooks:define-hook subjects
  "Called with a view; the first entry that returns a pair of a connection's name and a database's name or #f, and not #f, says what connection the view is about.")

(define (%subject view)
  (and view
       (let ([g (database/grid:in view)] [p (database/structure:in view)])
         (cond
           [g (let ([t (database/grid:grid-table g)]) (cons (database/table:definition-name t) (database/table:database t)))]
           [p (cons (database/structure:page-definition-name p) (database/structure:page-database p))]
           [else (exists (lambda (entry) (entry view)) (hooks:entries subjects))]))))

(define (subject) (%subject (views:current)))

(define (%definition-named name) (or (database/definitions:named name) (error 'database (format "There is no connection ~a any more" name))))

(define (%ask-connection)
  (let ([all (map database/definitions:name (database/definitions:all))])
    (cond
      [(null? all) (error 'database "There is no connection yet. M-x database:add-connection adds one")]
      [(null? (cdr all)) (cons (car all) #f)]
      [else (cons (ask:choice "Connection: " (map (lambda (name) (cons name name)) all)) #f)])))

(define (subject-or-ask) (or (subject) (%ask-connection)))

(define (open-of subject)
  (find (lambda (c) (and (string=? (car subject) (database/definitions:name (database/connections:definition c))) (equal? (cdr subject) (database/connections:database c))))
        (database/connections:all)))

(define (connect! subject)
  (let ([c (database/connections:open (%definition-named (car subject)) (cdr subject))])
    (when (eq? 'lost (database/connections:state c)) (database/connections:reopen! c))
    c))

;; A connection that is lost ends its requests as a cancel does, in
;; silence, since its tables say so. Here there may be none to say it.
(define (look-up! subject key work)
  (raising-loss (lambda () (database/session:call (database/connections:lookups (connect! subject)) key work))))

(define (raising-loss thunk) (guard (c [(and (cancelled? c) (failure? (cancelled-reason c))) (raise (cancelled-reason c))]) (thunk)))

(define (subject-text subject) (if (cdr subject) (string-append (car subject) "/" (cdr subject)) (car subject)))

(define (join-with-and words)
  (cond [(null? words) ""] [(null? (cdr words)) (car words)] [(null? (cddr words)) (string-append (car words) " and " (cadr words))]
        [else (string-append (car words) ", " (join-with-and (cdr words)))]))

;;; By name

(saved:define-saved table-history '() (lambda (v) (and (list? v) (for-all string? v))))

(completion:define-category object-category "Tables, views and the other objects of a database.")

(define (object-kind-text o)
  (case (object-kind o)
    [(partitioned-table) "table"] [(materialized-view) "materialized view"] [(foreign-table) "foreign table"] [(virtual-table) "virtual table"] [(shadow-table) "shadow table"]
    [(window-function) "window function"] [else (symbol->string (object-kind o))]))

(define (rows-object? o) (and (memq (object-kind o) '(table partitioned-table view materialized-view foreign-table virtual-table shadow-table)) #t))
(define (routine? o) (and (memq (object-kind o) '(function procedure window-function aggregate)) #t))

(define (estimate-text n) (string-append "~" (rounded-text n)))

(define (%rank o) (case (object-kind o) [(table partitioned-table foreign-table virtual-table) 0] [(view materialized-view) 1] [(shadow-table) 3] [else 2]))

(define (%annotator session)
  (lambda (o details)
    (list (cons 'shadow (object-kind-text o))
          (cons 'shadow (cond [(object-estimate o) (string-append (estimate-text (object-estimate o)) " rows")] [(object-arguments o) (string-append "(" (object-arguments o) ")")] [else ""])))))

(define (show-object! subject o)
  (cond
    [(rows-object? o) (database/going:visit-table! (car subject) (cdr subject) (object-schema o) (object-name o))]
    [(routine? o) (database/structure:show! (car subject) (cdr subject) (object-schema o) (object-name o) (object-id o) (object-name o))]
    [else (error 'database (format "~a is a ~a, which has no page of its own" (object-name o) (object-kind-text o)))]))

(commands:define-command (go-to-table)
  "Goes to a table, view or function of the connection, read by its name."
  (let* ([subject (subject-or-ask)] [objects (look-up! subject #f (lambda (link tell) (read-every-object link)))]
         [objects (filter (lambda (o) (or (rows-object? o) (routine? o))) objects)])
    (show-object! subject
      (completion:read (format "Go to in ~a: " (subject-text subject))
        (list (completion:source
                (candidates (list->vector (map (lambda (o) (cons (database/going:object-text (object-schema o) (object-name o)) o)) objects)))
                (category object-category) (rank (list->vector (map %rank objects)))))
        table-history))))

;;; Other databases

(commands:define-command (open-database)
  "Opens another database of the connection's server, read by its name, and goes to one of its tables."
  (let* ([subject (subject-or-ask)] [d (%definition-named (car subject))])
    (when (eq? 'sqlite (database/definitions:kind d)) (error 'database/connecting:open-database "A file holds one database"))
    (let* ([all (look-up! (cons (car subject) #f) #f (lambda (link tell) (read-databases link)))]
           [name (ask:choice (format "Database on ~a: " (database/look:host-text d))
                   (map (lambda (i) (vector (database-info-name i) (database-info-name i) (if (open-of (cons (car subject) (and (not (database-info-current? i)) (database-info-name i)))) "open" "not open")))
                        (filter database-info-usable? all)))]
           [other (cons (car subject) (let ([i (find (lambda (i) (string=? name (database-info-name i))) all)]) (and (not (database-info-current? i)) name)))])
      (let ([objects (filter rows-object? (look-up! other #f (lambda (link tell) (read-every-object link))))])
        (when (null? objects) (error 'database/connecting:open-database (format "~a holds no table" name)))
        (show-object! other
          (completion:read (format "Go to in ~a: " (subject-text other))
            (list (completion:source (candidates (list->vector (map (lambda (o) (cons (database/going:object-text (object-schema o) (object-name o)) o)) objects)))
                    (category object-category) (rank (list->vector (map %rank objects)))))
            table-history))))))

;;; Connecting again and leaving

(hooks:define-hook leave-queries
  "Called with a subject, a pair of a connection's name and a database's or #f, with words for what is about to end its sessions, as \"Disconnect\", and with whether what belongs to the connection goes with them. An entry asks the user where he would lose something, and returns #f to leave the connection as it is.")

(define (may-leave? subject doing discards?) (for-all (lambda (entry) (entry subject doing discards?)) (hooks:entries leave-queries)))

;; The same for every database of a server.
(define (may-leave-all? name doing discards?)
  (for-all (lambda (c) (or (not (string=? name (database/definitions:name (database/connections:definition c)))) (may-leave? (cons name (database/connections:database c)) doing discards?))) (database/connections:all)))

(define (%tables-of subject)
  (filter (lambda (g) (let ([t (database/grid:grid-table g)]) (and (equal? (car subject) (database/table:definition-name t)) (equal? (cdr subject) (database/table:database t)))))
          (database/grid:all)))

(commands:define-command (reconnect [subject (subject-or-ask)])
  "Connects again, whether or not the connection is lost."
  (let ([c (open-of subject)])
    (when (or (not c) (may-leave? subject "Connect again" #f))
      (when c (database/connections:close! c))
      (look-up! subject #f (lambda (link tell) (void)))
      (ask:message (format "Connected to ~a" (subject-text subject))))))

(commands:define-command (disconnect [subject (subject-or-ask)])
  "Ends the connection. The rows read stay, and g connects again."
  (let ([c (open-of subject)])
    (unless c (error 'database/connecting:disconnect (format "~a is not connected" (subject-text subject))))
    (when (may-leave? subject "Disconnect" #t)
      (database/connections:close! c)
      (ask:message (format "Disconnected from ~a" (subject-text subject))))))

(tables:set! completion:annotators object-category %annotator)
