(library (database catalogue)
  (export make-schema-reader
          read-databases read-schemas read-objects read-every-object read-relation read-referrers read-indexes
          read-constraints read-triggers read-definition read-routine-definition read-sizes read-estimate read-completion
          read-types read-origins read-details

          make-database-info database-info? database-info-name database-info-owner database-info-comment
          database-info-usable? database-info-current?
          make-schema schema? schema-name schema-owner schema-comment schema-usable?
          make-object object? object-schema object-name object-kind object-id object-arguments object-estimate
          object-comment object-readable? object-parent

          make-relation relation? relation-schema relation-name relation-kind relation-comment relation-estimate
          relation-columns relation-key relation-place relation-versioned? relation-foreign-keys relation-read-only relation-conflict-rules? relation-column
          relation-readable? relation-column-index
          make-field field? field-name field-type field-bind-type field-long? field-exact? field-composite? field-nullable? field-default
          field-generated field-readable? field-writable? field-labels field-comment
          make-key-part key-part? key-part-name key-part-index key-part-collation key-part-type

          make-foreign-key foreign-key? foreign-key-name foreign-key-schema foreign-key-table foreign-key-columns
          foreign-key-other-schema foreign-key-other-table foreign-key-other-columns foreign-key-on-delete
          foreign-key-on-update
          make-index index? index-name index-definition index-method index-primary? index-unique? index-valid?
          index-partial? index-size index-scans
          make-constraint constraint? constraint-name constraint-kind constraint-definition constraint-validated?
          make-trigger trigger? trigger-name trigger-definition trigger-enabled?
          make-sizes sizes? sizes-table sizes-indexes sizes-total)
  (import (chezscheme) (database driver))

  (define-syntax define-data
    (syntax-rules ()
      [(_ name field ...) (define-record-type name (nongenerative) (sealed #t) (fields field ...))]))

  (define-data schema-reader
    databases schemas objects every-object relation referrers indexes constraints triggers definition routine-definition
    sizes estimate completion types origins)

  (define-data database-info name owner comment usable? current?)
  (define-data schema name owner comment usable?)

  ;; kind is table, partitioned-table, view, materialized-view,
  ;; foreign-table, virtual-table, shadow-table, sequence, function,
  ;; procedure, aggregate, window-function, enum, domain, composite or
  ;; range. parent is the name of the table a partition belongs to. id tells
  ;; apart functions that differ only in their arguments.
  (define-data object schema name kind id arguments estimate comment readable? parent)

  ;; What a page of a table is read by. key is a list of parts that together
  ;; name one row, or #f; place, for a table with no key, parts that tell
  ;; rows apart only as long as nobody changes the table, or #f. read-only
  ;; is why its rows cannot be edited, or #f where they can: view,
  ;; foreign-table, virtual-table, shadow-table, no-key, or children, for a
  ;; table whose rows are in others that inherit from it as well.
  (define-data relation schema name kind comment estimate columns key place versioned? foreign-keys read-only conflict-rules?)

  ;; bind-type is what a value is read as to be compared with the column: the
  ;; type without its length, by which a value would be cut or rounded, or
  ;; a domain's own, whose checks it need not pass. long? tells whether a
  ;; value can be long enough to cut, and exact? whether = compares two of
  ;; them as someone would expect.
  ;; generated is #f, stored, virtual, always or by-default, the last two
  ;; being identities.
  (define-data field
    name type bind-type long? exact? composite? nullable? default generated readable? writable? labels comment)

  (define-data key-part name index collation type)

  (define-data foreign-key name schema table columns other-schema other-table other-columns on-delete on-update)
  (define-data index name definition method primary? unique? valid? partial? size scans)
  (define-data constraint name kind definition validated?)
  (define-data trigger name definition enabled?)
  (define-data sizes table indexes total)

  (define (relation-column r i) (vector-ref (relation-columns r) i))

  (define (relation-readable? r) (for-all field-readable? (vector->list (relation-columns r))))

  ;; SQLite gives a foreign key's other columns as its author wrote them,
  ;; whose letters may differ in case from the table's.
  (define (relation-column-index r name)
    (define n (vector-length (relation-columns r)))
    (define (search same?)
      (let loop ([i 0]) (and (fx< i n) (if (same? name (field-name (relation-column r i))) i (loop (fx+ i 1))))))
    (or (search string=?) (search string-ci=?)))

  (define-syntax define-reader
    (syntax-rules ()
      [(_ (name argument ...) select)
       (define (name link argument ...)
         (unless (link? link) (assertion-violation 'name "not a link" link))
         ((select (driver-catalogue (link-driver link))) link argument ...))]))

  (define-reader (read-databases) schema-reader-databases)
  (define-reader (read-schemas) schema-reader-schemas)
  (define-reader (read-objects schema) schema-reader-objects)
  (define-reader (read-every-object) schema-reader-every-object)
  (define-reader (read-relation schema name) schema-reader-relation)
  (define-reader (read-referrers schema name) schema-reader-referrers)
  (define-reader (read-indexes schema name) schema-reader-indexes)
  (define-reader (read-constraints schema name) schema-reader-constraints)
  (define-reader (read-triggers schema name) schema-reader-triggers)
  (define-reader (read-definition schema name) schema-reader-definition)
  (define-reader (read-routine-definition id) schema-reader-routine-definition)
  (define-reader (read-sizes schema name) schema-reader-sizes)
  (define-reader (read-estimate schema name) schema-reader-estimate)
  (define-reader (read-completion) schema-reader-completion)
  ;; The names of types given as pairs of a type and a modifier, as the
  ;; columns of a result have them, #f for one that is not known.
  (define-reader (read-types types) schema-reader-types)
  ;; For each of the tables that columns of a result are from, given by the
  ;; server's number or for SQLite as a pair of a schema and a name, which
  ;; has a key that names its rows: a list of what was given, the schema,
  ;; the name and, for each column of the key, a pair of its number, or for
  ;; SQLite its name, and its name. PostgreSQL adds a pair of the name and
  ;; the number for every column.
  (define-reader (read-origins tables) schema-reader-origins)

  ;; A part that had to wait for a lock says that the next would too, and is
  ;; not waited for again.
  (define (read-details link schema name)
    (define locked #f)
    (define (read part waits? reader)
      (cons part
        (if (and waits? locked)
            locked
            (guard (c [(and (failure? c) (not (memq (failure-kind c) '(lost interrupted))))
                       (when (eq? (failure-kind c) 'locked) (set! locked c))
                       c])
              (reader link schema name)))))
    (let* ([referrers (read 'referrers #f read-referrers)] [triggers (read 'triggers #f read-triggers)]
           [relation (read 'relation #t read-relation)] [constraints (read 'constraints #t read-constraints)]
           [indexes (read 'indexes #t read-indexes)] [definition (read 'definition #t read-definition)]
           [sizes (read 'sizes #t read-sizes)])
      (list relation constraints referrers indexes triggers definition sizes))))
