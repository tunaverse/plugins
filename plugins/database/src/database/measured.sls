(library (database measured)
  (export make-tally tally? tally-table tally-action tally-rows tallies-added tallies-over tallies-under
          call-measured
          read-alone)
  (import (chezscheme) (only (sql scanner) scan-tokens significant-token? token-word token-start)
          (database statement) (database driver) (database catalogue) (database changes))

  ;; A partition's rows are its whole table's.
  (define-record-type tally (nongenerative) (sealed #t) (fields table action rows))

  (define (%same-place? a b) (and (eq? (tally-action a) (tally-action b)) (equal? (tally-table a) (tally-table b))))

  (define (%postgres? link) (eq? 'postgres (dialect-name (link-dialect link))))

  (define (tallies-added tallies)
    (let loop ([tallies tallies] [found '()])
      (cond
        [(null? tallies) (reverse found)]
        [else
         (let ([t (car tallies)])
           (loop (cdr tallies)
             (cond
               [(find (lambda (f) (%same-place? f t)) found)
                => (lambda (had) (map (lambda (f) (if (eq? f had) (make-tally (tally-table f) (tally-action f) (+ (tally-rows f) (tally-rows t))) f)) found))]
               [else (cons t found)])))])))

  (define (%rows-at tallies t)
    (cond [(find (lambda (f) (%same-place? f t)) tallies) => tally-rows] [else 0]))

  (define (tallies-over measured allowed)
    (filter (lambda (t) (> (tally-rows t) (%rows-at allowed t))) measured))

  (define (tallies-under measured allowed)
    (fold-right (lambda (a found)
                  (let ([n (%rows-at measured a)])
                    (if (< n (tally-rows a)) (cons (list (tally-table a) (tally-action a) (tally-rows a) n) found) found)))
      '() allowed))

  (define (call-measured link proc)
    (if (%postgres? link)
        (%call-measured-postgres link proc)
        (%call-measured-sqlite link proc)))

  ;; Temporary tables are the session's own, the rows of the catalogue come
  ;; with statements that define, and those of TOAST with their rows.
  (define (%read-counts link)
    (link-query link
      "select c.oid::text, rn.nspname, r.relname, c.relkind,
              pg_stat_get_xact_tuples_inserted(c.oid), pg_stat_get_xact_tuples_updated(c.oid), pg_stat_get_xact_tuples_deleted(c.oid),
              n.nspname, c.relname, current_setting('track_counts')
       from pg_class c join pg_namespace n on n.oid = c.relnamespace
       join pg_class r on r.oid = coalesce(pg_partition_root(c.oid), c.oid) join pg_namespace rn on rn.oid = r.relnamespace
       where c.relkind in ('r', 'p', 'f', 'm') and c.relpersistence <> 't'
         and n.nspname <> 'pg_catalog' and n.nspname <> 'information_schema' and n.nspname !~ '^pg_toast'"))

  (define (%number v) (if (string? v) (string->number v) v))

  (define (%counts-kept? rows) (not (exists (lambda (r) (string=? "off" (vector-ref r 9))) rows)))

  (define %not-kept "PostgreSQL keeps no counts of what a save does on this server, since track_counts is off")

  ;; A statement that empties, rewrites or drops a table counts none of its
  ;; rows, and a foreign table's are another server's. Both leave a lock
  ;; that writing rows does not take.
  (define (%uncounted link before)
    (let loop ([locks (link-query link
                        "select relation::text, mode from pg_locks
                         where pid = pg_backend_pid() and locktype = 'relation' and granted
                           and database = (select oid from pg_database where datname = current_database())
                           and mode in ('AccessExclusiveLock', 'RowExclusiveLock')")])
      (if (null? locks)
          #f
          (let ([had (hashtable-ref before (vector-ref (car locks) 0) #f)])
            (cond
              [(not had) (loop (cdr locks))]
              [(string=? "AccessExclusiveLock" (vector-ref (car locks) 1))
               (format "The save emptied, altered or dropped ~a, whose rows are then not counted" (vector-ref had 8))]
              [(string=? "f" (vector-ref had 3))
               (format "The save writes to ~a, a table on another server, whose rows are not counted" (vector-ref had 8))]
              [else (loop (cdr locks))])))))

  (define (%call-measured-postgres link proc)
    ;; The counters can hold what transactions before this one did.
    (let ([before (make-hashtable string-hash string=?)] [wholes (make-hashtable equal-hash equal?)]
          [first (%read-counts link)])
      (for-each
        (lambda (r)
          (hashtable-set! before (vector-ref r 0) r)
          (hashtable-set! wholes (cons (vector-ref r 7) (vector-ref r 8)) (cons (vector-ref r 1) (vector-ref r 2))))
        first)
      (proc
        (lambda (tallies)
          (tallies-added (map (lambda (t) (make-tally (hashtable-ref wholes (tally-table t) (tally-table t)) (tally-action t) (tally-rows t))) tallies)))
        (lambda ()
          (define (since r)
            (let ([had (hashtable-ref before (vector-ref r 0) #f)])
              (filter values
                (map (lambda (action i)
                       (let ([n (- (%number (vector-ref r i)) (if had (%number (vector-ref had i)) 0))])
                         (and (> n 0) (make-tally (cons (vector-ref r 1) (vector-ref r 2)) action n))))
                  '(insert update delete) '(4 5 6)))))
          (let ([then (%read-counts link)])
            (values (tallies-added (apply append (map since then))) '()
              (if (and (%counts-kept? first) (%counts-kept? then)) (%uncounted link before) %not-kept))))
        #f)))

;; The module and its arguments decide which, so SQLite is asked, by making
;; another like it among the temporary tables. Where that fails, all that bear
;; such a name are counted as anyone's.
  (define (%made link v)
    (let* ([sql (vector-ref (car (link-query link "select sql from " (quote-name (vector-ref v 0)) ".sqlite_schema where name = " (bound (vector-ref v 1) #f))) 0)]
           [using (find (lambda (t) (equal? "using" (token-word sql t))) (scan-tokens sql 'sqlite))])
      (guard (c [(and (failure? c) (not (memq (failure-kind c) '(lost interrupted)))) '()])
        (link-run link (list "create virtual table temp.tuna_probe " (substring sql (token-start using) (string-length sql))))
        (let ([names (link-query link "select name from temp.sqlite_schema where type = 'table' and name like 'tuna!_probe!_%' escape '!'")])
          (link-run link "drop table temp.tuna_probe")
          (map (lambda (r) (substring (vector-ref r 0) (string-length "tuna_probe_") (string-length (vector-ref r 0)))) names)))))

  ;; A virtual table's rows are told of by nothing, and those of the tables
  ;; it keeps them in say little and differ from one save to the next.
  (define (%call-measured-sqlite link proc)
    (let ([seen (make-hashtable equal-hash equal?)] [since '()] [made (make-hashtable equal-hash equal?)])
      (define (made-by? v shadow)
        (let* ([key (cons (vector-ref v 0) (vector-ref v 1))]
               [ends (or (hashtable-ref made key #f) (let ([found (%made link v)]) (hashtable-set! made key found) found))])
          (and (member (string-downcase (substring shadow (fx+ 1 (string-length (vector-ref v 1))) (string-length shadow))) ends) #t)))
      (define (note! action database table old new)
        (unless (string=? "temp" database)
          (set! since (cons (list action database table old new) since))
          (hashtable-update! seen (cons (cons database table) action) (lambda (n) (+ n 1)) 0)))
      (define (written-rows)
        (let ([found (reverse since)]) (set! since '()) found))
      (define (measured)
        (let-values ([(places counts) (hashtable-entries seen)])
          (let* ([own (guard (c [(and (failure? c) (not (memq (failure-kind c) '(lost interrupted locked)))) '()])
                        ;; It fails as a whole where one virtual table is broken.
                        (link-query link "select schema, name, type from pragma_table_list where type in ('virtual', 'shadow')"))]
                 [kind-of (lambda (table)
                            (find (lambda (r) (and (string=? (car table) (vector-ref r 0)) (string-ci=? (cdr table) (vector-ref r 1)))) own))]
                 [owner (lambda (shadow)
                          (let ([name (vector-ref shadow 1)])
                            (find (lambda (r)
                                    (let ([v (string-append (vector-ref r 1) "_")])
                                      (and (string=? "virtual" (vector-ref r 2)) (string=? (vector-ref r 0) (vector-ref shadow 0))
                                           (fx> (string-length name) (string-length v)) (string-ci=? v (substring name 0 (string-length v))))))
                              own)))])
            (let next ([i 0] [tallies '()] [indexes '()])
              (if (fx= i (vector-length places))
                  (values (list-sort (lambda (a b) (string<? (cdr (tally-table a)) (cdr (tally-table b)))) tallies) indexes #f)
                  (let* ([table (car (vector-ref places i))] [action (cdr (vector-ref places i))] [kind (kind-of table)])
                    (cond
                      [(not kind) (next (fx+ i 1) (cons (make-tally table action (vector-ref counts i)) tallies) indexes)]
                      [(let ([v (owner kind)]) (and v (made-by? v (vector-ref kind 1)) v))
                       => (lambda (v) (next (fx+ i 1) tallies (if (member (vector-ref v 1) indexes) indexes (cons (vector-ref v 1) indexes))))]
                      [else (next (fx+ i 1) (cons (make-tally table action (vector-ref counts i)) tallies) indexes)])))))))
      (dynamic-wind
        (lambda () (link-watch! link note!))
        (lambda () (proc tallies-added measured written-rows))
        (lambda () (link-watch! link #f)))))

;; RETURNING does not see what a trigger that runs after the row is written
;; does.
  (define (%triggers link relation)
    (define (named where) (list where " where n.nspname = " (bound (relation-schema relation) "text") " and c.relname = " (bound (relation-name relation) "text")))
    (if (%postgres? link)
        (let ([found (link-query link
                       (named "select t.tgtype & 66 = 0 or t.tgdeferrable, case when l.lanname in ('plpgsql', 'sql') then p.prosrc end
                               from pg_class c join pg_namespace n on n.oid = c.relnamespace
                               join pg_trigger t on t.tgrelid in (select c.oid union select relid from pg_partition_tree(c.oid)) and not t.tgisinternal
                               join pg_proc p on p.oid = t.tgfoid join pg_language l on l.oid = p.prolang"))]
              [rules? (pair? (link-query link (named "select 1 from pg_class c join pg_namespace n on n.oid = c.relnamespace and c.relhasrules")))])
          (values (or rules? (pair? found))
            (or rules? (exists (lambda (r) (string=? "t" (vector-ref r 0))) found))
            (if rules? '(#t) (map (lambda (r) (or (vector-ref r 1) #t)) found))))
        (let ([code (map trigger-definition (read-triggers link (relation-schema relation) (relation-name relation)))])
          (values (pair? code) (exists %after-trigger? code) code))))

  ;; A trigger runs before the row is written where it says neither.
  (define (%after-trigger? sql)
    (let next ([words (map (lambda (t) (token-word sql t)) (filter significant-token? (scan-tokens sql 'sqlite)))])
      (and (pair? words)
           (case (car words)
             [("after") #t]
             [("on" "begin") #f]
             [else (next (cdr words))]))))

  ;; A trigger that sets a column names it.
  (define (%names? code column)
    (define (part? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))
    (or (eq? code #t)
        (let ([n (string-length code)] [m (string-length column)])
          (let loop ([i 0])
            (and (fx<= (fx+ i m) n)
                 (or (and (string-ci=? column (substring code i (fx+ i m)))
                          (or (fx= i 0) (not (part? (string-ref code (fx- i 1)))))
                          (or (fx= (fx+ i m) n) (not (part? (string-ref code (fx+ i m))))))
                     (loop (fx+ i 1))))))))

  (define (%unique-columns link relation)
    (if (%postgres? link)
        (map (lambda (r) (vector-ref r 0))
          (link-query link
            "select a.attname from pg_index i join pg_class c on c.oid = i.indrelid join pg_namespace n on n.oid = c.relnamespace
             join pg_attribute a on a.attrelid = c.oid and (a.attnum = any(i.indkey)
               or exists (select from pg_depend d where d.classid = 'pg_class'::regclass and d.objid = i.indexrelid and d.refobjid = c.oid and d.refobjsubid = a.attnum))
             where i.indisunique and n.nspname = " (bound (relation-schema relation) "text") " and c.relname = " (bound (relation-name relation) "text")))
        (let ([schema (bound (relation-schema relation) #f)] [name (bound (relation-name relation) #f)])
          (map (lambda (r) (or (vector-ref r 0) #t))
            (link-query link "select x.name from pragma_index_list(" name ", " schema ") i, pragma_index_info(i.name, " schema ") x where i.\"unique\"")))))

  ;; Nothing counted tells whether the rows of the save are still the ones
  ;; meant after such a change.
  (define (read-alone link changes alone?)
    (define known (make-hashtable equal-hash equal?))
    (define (of relation)
      (let ([name (cons (relation-schema relation) (relation-name relation))])
        (or (hashtable-ref known name #f)
            (let-values ([(any after code) (%triggers link relation)])
              (let ([found (vector any after code
                             (apply append (map key-part-name (relation-key relation)) (%unique-columns link relation)
                               (map foreign-key-other-columns (read-referrers link (car name) (cdr name)))))])
                (hashtable-set! known name found)
                found)))))
    (define (passed c)
      (apply append
        (map (lambda (other)
               (fold-right (lambda (w rest) (if (and (given? (cdr w)) (eq? (change-id c) (given-change (cdr w)))) (cons (given-column (cdr w)) rest) rest))
                 '() (change-wanted other)))
          changes)))
    (define (may-change? c)
      (let* ([t (of (change-relation c))] [columns (passed c)])
        (if alone?
            (vector-ref t 0)
            (and (pair? columns)
                 (or (vector-ref t 1) (exists (lambda (code) (exists (lambda (n) (%names? code n)) columns)) (vector-ref t 2)))))))
    (fold-right
      (lambda (c found)
        (case (change-kind c)
          [(edit)
           (let ([keys (vector-ref (of (change-relation c)) 3)])
             (if (or (memv #t keys) (exists (lambda (w) (member (car w) keys)) (change-wanted c))) (cons (cons c 'key) found) found))]
          [(add) (if (may-change? c) (cons (cons c 'passed) found) found)]
          [else found]))
      '() changes)))
