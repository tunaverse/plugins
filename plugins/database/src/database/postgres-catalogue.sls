(library (database postgres-catalogue)
  (export postgres-catalogue parse-array)
  (import (chezscheme) (database statement) (database driver) (database catalogue))

  (define (text v) (bound v "text"))
  (define (true? v) (equal? v "t"))
  (define (number v) (and v (string->number v)))

  ;; An array's text: names between braces and commas, quoted where they
  ;; hold anything else, with NULL for none.
  (define (parse-array text)
    (define n (string-length text))
    (define (quoted i chars)
      (case (string-ref text i)
        [(#\") (values (list->string (reverse chars)) (fx+ i 1))]
        [(#\\) (quoted (fx+ i 2) (cons (string-ref text (fx+ i 1)) chars))]
        [else (quoted (fx+ i 1) (cons (string-ref text i) chars))]))
    (define (bare i start)
      (if (memv (string-ref text i) '(#\, #\}))
          (let ([word (substring text start i)]) (values (if (string=? word "NULL") #f word) i))
          (bare (fx+ i 1) start)))
    (unless (and (fx>= n 2) (char=? (string-ref text 0) #\{) (char=? (string-ref text (fx- n 1)) #\}))
      (assertion-violation 'parse-array "not the text of an array" text))
    (if (fx= n 2)
        '()
        (let loop ([i 1] [found '()])
          (let-values ([(v i) (if (char=? (string-ref text i) #\") (quoted (fx+ i 1) '()) (bare i i))])
            (if (char=? (string-ref text i) #\,)
                (loop (fx+ i 1) (cons v found))
                (reverse (cons v found)))))))

  (define own-schemas " n.nspname !~ '^pg_' and n.nspname <> 'information_schema' ")

  (define (databases link)
    (map (lambda (r) (make-database-info (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) (true? (vector-ref r 3)) (true? (vector-ref r 4))))
         (link-query link
           "select d.datname, pg_get_userbyid(d.datdba), shobj_description(d.oid, 'pg_database'),
                   has_database_privilege(d.oid, 'CONNECT'), d.datname = current_database()
            from pg_database d where d.datallowconn and not d.datistemplate order by d.datname")))

  (define (schemas link)
    (map (lambda (r) (make-schema (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) (true? (vector-ref r 3))))
         (link-query link
           "select n.nspname, pg_get_userbyid(n.nspowner), obj_description(n.oid, 'pg_namespace'), has_schema_privilege(n.oid, 'USAGE')
            from pg_namespace n where" own-schemas "order by n.nspname")))

  (define kinds
    '(("r" . table) ("p" . partitioned-table) ("v" . view) ("m" . materialized-view) ("f" . foreign-table) ("S" . sequence)
      ("fn f" . function) ("fn p" . procedure) ("fn a" . aggregate) ("fn w" . window-function)
      ("type e" . enum) ("type d" . domain) ("type c" . composite) ("type r" . range)))

  (define (family oid)
    (list "(with recursive f(oid) as (select " oid "::oid union select i.inhrelid from pg_inherits i join f on i.inhparent = f.oid) "))

  ;; reltuples is the count when a table was last analyzed, or -1. A
  ;; partitioned table is analyzed only by hand, and its partitions as any
  ;; other.
  (define estimate-sql
    (list
      "case when exists (select from pg_inherits i where i.inhparent = o.oid) then "
      (family "o.oid") "select sum(greatest(k.reltuples, 0))::bigint from f join pg_class k on k.oid = f.oid
                        where k.relkind in ('r','m','f') and exists (select from f join pg_class a on a.oid = f.oid where a.relkind in ('r','m','f') and a.reltuples >= 0))
       when o.reltuples >= 0 then o.reltuples::bigint end"))

  ;; What an extension brought is left out of the functions and the types:
  ;; one extension can bring hundreds.
  (define (objects-where condition)
    (define (own class) (list "not exists (select from pg_depend d where d.classid = '" class "'::regclass and d.objid = o.oid and d.deptype = 'e')"))
    (list
      "select n.nspname, o.relname, o.relkind::text, o.oid, null, " estimate-sql ",
              obj_description(o.oid, 'pg_class'),
              case o.relkind when 'S' then has_sequence_privilege(o.oid, 'SELECT')
                             else has_table_privilege(o.oid, 'SELECT') or has_any_column_privilege(o.oid, 'SELECT') end,
              case when o.relispartition then (select p.relname from pg_inherits i join pg_class p on p.oid = i.inhparent where i.inhrelid = o.oid limit 1) end
       from pg_class o join pg_namespace n on n.oid = o.relnamespace where o.relkind in ('r','p','v','m','f','S') and" condition
      "union all
       select n.nspname, o.proname, 'fn ' || o.prokind::text, o.oid, pg_get_function_identity_arguments(o.oid), null,
              obj_description(o.oid, 'pg_proc'), has_function_privilege(o.oid, 'EXECUTE'), null
       from pg_proc o join pg_namespace n on n.oid = o.pronamespace where " (own "pg_proc") " and" condition
      "union all
       select n.nspname, o.typname, 'type ' || o.typtype::text, o.oid, null, null, obj_description(o.oid, 'pg_type'), true, null
       from pg_type o join pg_namespace n on n.oid = o.typnamespace
       where o.typtype in ('e','d','c','r') and (o.typrelid = 0 or (select relkind from pg_class where oid = o.typrelid) = 'c')
             and " (own "pg_type") " and" condition
      "order by 1, 2, 5"))

  (define (row->object r)
    (let ([kind (cdr (assoc (vector-ref r 2) kinds))])
      (make-object (vector-ref r 0) (vector-ref r 1) kind (vector-ref r 3) (vector-ref r 4)
        (and (memq kind '(table partitioned-table materialized-view foreign-table)) (number (vector-ref r 5)))
        (vector-ref r 6) (true? (vector-ref r 7)) (vector-ref r 8))))

  (define (objects link schema)
    (map row->object (link-query link (objects-where (list " n.nspname = " (text schema) " ")))))

  (define (every-object link) (map row->object (link-query link (objects-where own-schemas))))

  (define (table-condition schema name) (list " n.nspname = " (text schema) " and c.relname = " (text name) " "))

  (define (missing schema name)
    (raise (failure-of 'missing #f (format "there is no table or view ~a.~a" schema name) #f #f #f)))

  ;; The first unique index whose columns name one row for good: every one
  ;; of them never NULL, not partial, not on an expression, not deferrable,
  ;; and comparing as its column does. PostgreSQL 18 marks a column NOT NULL
  ;; before the rows it has were checked.
  (define not-null
    "a.attnotnull and not exists (select from pg_constraint nn where nn.conrelid = a.attrelid and nn.contype = 'n'
                                  and not nn.convalidated and nn.conkey[1] = a.attnum)")

  (define key-sql
    (list
      "(select array(select k.n from unnest(i.indkey::int2[]) with ordinality k(n, o) where k.o <= i.indnkeyatts order by k.o)
        from pg_index i
        where i.indrelid = c.oid and i.indisunique and i.indisvalid and i.indimmediate and i.indpred is null and i.indexprs is null
          and not exists (select from unnest(i.indkey::int2[], i.indcollation::oid[]) with ordinality k(n, coll, o)
                          join pg_attribute a on a.attrelid = i.indrelid and a.attnum = k.n
                          where k.o <= i.indnkeyatts
                            and (not (" not-null ") or k.coll <> a.attcollation or not has_column_privilege(c.oid, a.attnum, 'SELECT')))
        order by i.indisprimary desc, i.indnkeyatts, i.indexrelid limit 1)"))

  ;; A cast to text of these is not the text PostgreSQL shows, and they are
  ;; short.
  (define never-cut "'bpchar','numeric','inet','cidr','bit','varbit'")

  ;; Whoever makes a type can make its cast to text say anything.
  (define own-cast "exists (select from pg_cast w where w.castsource = b.oid and w.casttarget = 'text'::regtype and w.castmethod = 'f' and b.typname <> 'xml')")

  ;; These have no =, or one that compares areas.
  (define not-exact "'json','xml','point','box','lseg','line','path','polygon','circle'")

  (define (row->field r)
    (make-field (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) (true? (vector-ref r 3)) (true? (vector-ref r 4)) (true? (vector-ref r 12))
      (not (true? (vector-ref r 5))) (vector-ref r 6)
      (cdr (assoc (vector-ref r 7) '(("" . #f) ("a" . always) ("d" . by-default) ("s" . stored) ("v" . virtual))))
      (true? (vector-ref r 8)) (true? (vector-ref r 9)) (and (vector-ref r 10) (parse-array (vector-ref r 10))) (vector-ref r 11)))

  (define (columns link oid)
    (list->vector
      (map row->field
           (link-query link
             "select a.attname, format_type(a.atttypid, a.atttypmod), format_type(b.oid, -1),
                     t.typlen = -1 and b.typname not in (" never-cut ") and not " own-cast ", b.typname not in (" not-exact "), " not-null
                     " and c.relkind <> 'f',
                     coalesce(pg_get_expr(d.adbin, d.adrelid), t.typdefault), a.attidentity::text || a.attgenerated::text,
                     has_column_privilege(a.attrelid, a.attnum, 'SELECT'),
                     has_column_privilege(a.attrelid, a.attnum, 'UPDATE') and a.attgenerated = '' and a.attidentity <> 'a',
                     (select array_agg(e.enumlabel::text order by e.enumsortorder) from pg_enum e where e.enumtypid = b.oid),
                     col_description(a.attrelid, a.attnum), b.typtype = 'c'
              from pg_attribute a join pg_class c on c.oid = a.attrelid join pg_type t on t.oid = a.atttypid
              join pg_type b on b.oid = case t.typtype when 'd' then t.typbasetype else t.oid end
              left join pg_attrdef d on d.adrelid = a.attrelid and d.adnum = a.attnum
              where a.attrelid = " (bound oid "oid") " and a.attnum > 0 and not a.attisdropped order by a.attnum"))))

  (define actions '(("a" . "no action") ("r" . "restrict") ("c" . "cascade") ("n" . "set null") ("d" . "set default")))

  (define (foreign-keys link condition)
    (map (lambda (r)
           (define (at i) (vector-ref r i))
           (make-foreign-key (at 0) (at 1) (at 2) (parse-array (at 3)) (at 4) (at 5) (parse-array (at 6))
             (cdr (assoc (at 7) actions)) (cdr (assoc (at 8) actions))))
         (link-query link
           "select k.conname, sn.nspname, s.relname,
                   array(select a.attname::text from unnest(k.conkey) with ordinality p(n, o)
                         join pg_attribute a on a.attrelid = k.conrelid and a.attnum = p.n order by p.o),
                   tn.nspname, t.relname,
                   array(select a.attname::text from unnest(k.confkey) with ordinality p(n, o)
                         join pg_attribute a on a.attrelid = k.confrelid and a.attnum = p.n order by p.o),
                   k.confdeltype, k.confupdtype
            from pg_constraint k join pg_class s on s.oid = k.conrelid join pg_namespace sn on sn.oid = s.relnamespace
            join pg_class t on t.oid = k.confrelid join pg_namespace tn on tn.oid = t.relnamespace
            where k.contype = 'f' and " condition " order by sn.nspname, s.relname, k.conname")))

  ;; The number a row stands at is one for each table, so where several
  ;; are read together the table is told too. Foreign ones have none.
  (define place-parts (list (make-key-part "tableoid" #f #f "oid") (make-key-part "ctid" #f #f "tid")))

  (define (relation link schema name)
    (let ([found (link-query link
                   "select c.oid, c.relkind, (select " estimate-sql " from pg_class o where o.oid = c.oid), obj_description(c.oid, 'pg_class'),
                           has_table_privilege(c.oid, 'SELECT'), " key-sql ",
                           array(select attnum from pg_attribute where attrelid = c.oid and attnum > 0 and not attisdropped order by attnum),
                           exists (select from pg_inherits i where i.inhparent = c.oid),
                           " (family "c.oid") "select bool_or(k.relkind = 'f') from f join pg_class k on k.oid = f.oid)
                    from pg_class c join pg_namespace n on n.oid = c.relnamespace
                    where c.relkind in ('r','p','v','m','f') and" (table-condition schema name))])
      (when (null? found) (missing schema name))
      (let* ([r (car found)] [oid (vector-ref r 0)] [kind (cdr (assoc (vector-ref r 1) kinds))]
             [fields (columns link oid)] [numbers (parse-array (vector-ref r 6))]
             [children? (and (eq? kind 'table) (true? (vector-ref r 7)))]
             [placed? (and (memq kind '(table partitioned-table materialized-view)) (true? (vector-ref r 4)) (not (true? (vector-ref r 8))))])
        (define (part number)
          (let find ([numbers numbers] [i 0])
            (if (string=? number (car numbers))
                (let ([f (vector-ref fields i)]) (make-key-part (field-name f) i #f (field-bind-type f)))
                (find (cdr numbers) (fx+ i 1)))))
        (unless (= (length numbers) (vector-length fields))
          (raise (failure-of 'other #f (format "~a.~a was changed while it was read" schema name) #f #f #f)))
        (let* ([parts (and (vector-ref r 5) (map part (parse-array (vector-ref r 5))))] [key (and (not children?) parts)])
          (make-relation schema name kind (vector-ref r 3) (and (not (eq? kind 'view)) (number (vector-ref r 2))) fields key
            (and (not key) placed?
                 (cond
                   ;; The key each of the tables has an index on, first.
                   [children? (append (or parts '()) place-parts)]
                   [(eq? kind 'partitioned-table) place-parts]
                   [else (cdr place-parts)]))
            (and placed? #t)
            (foreign-keys link (list "k.conrelid = " (bound oid "oid")))
            (cond [children? 'children] [key #f] [(memq kind '(view materialized-view)) 'view] [(eq? kind 'foreign-table) 'foreign-table] [else 'no-key])
            #f)))))

  ;; A key that refers to a partitioned table is of its partitions' rows as
  ;; well, and one that refers to a partition is of the whole table's.
  (define (referrers link schema name)
    (foreign-keys link
      (list "k.conparentid = 0 and k.confrelid in
               (select r.oid from pg_class c join pg_namespace n on n.oid = c.relnamespace,
                       lateral (select c.oid union select relid from pg_partition_ancestors(c.oid) union select relid from pg_partition_tree(c.oid)) r(oid)
                where" (table-condition schema name) ")")))

  (define (indexes link schema name)
    (map (lambda (r)
           (define (at i) (vector-ref r i))
           (make-index (at 0) (at 1) (at 2) (true? (at 3)) (true? (at 4)) (true? (at 5)) (true? (at 6)) (number (at 7)) (number (at 8))))
         (link-query link
           "select x.relname, pg_get_indexdef(i.indexrelid), am.amname, i.indisprimary, i.indisunique, i.indisvalid,
                   i.indpred is not null, pg_relation_size(i.indexrelid), pg_stat_get_numscans(i.indexrelid)
            from pg_index i join pg_class x on x.oid = i.indexrelid join pg_am am on am.oid = x.relam
            join pg_class c on c.oid = i.indrelid join pg_namespace n on n.oid = c.relnamespace
            where" (table-condition schema name) "order by not i.indisprimary, x.relname")))

  (define (constraints link schema name)
    (map (lambda (r)
           (make-constraint (vector-ref r 0)
             (cdr (assoc (vector-ref r 1) '(("p" . primary-key) ("u" . unique) ("f" . foreign-key) ("c" . check) ("x" . exclusion)
                                            ("t" . trigger) ("n" . not-null))))
             (vector-ref r 2) (true? (vector-ref r 3))))
         (link-query link
           "select k.conname, k.contype::text, pg_get_constraintdef(k.oid), k.convalidated
            from pg_constraint k join pg_class c on c.oid = k.conrelid join pg_namespace n on n.oid = c.relnamespace
            where" (table-condition schema name) "order by position(k.contype::text in 'pufcxtn'), k.conname")))

  (define (triggers link schema name)
    (map (lambda (r) (make-trigger (vector-ref r 0) (vector-ref r 1) (not (string=? (vector-ref r 2) "D"))))
         (link-query link
           "select t.tgname, pg_get_triggerdef(t.oid), t.tgenabled::text from pg_trigger t join pg_class c on c.oid = t.tgrelid
            join pg_namespace n on n.oid = c.relnamespace
            where not t.tgisinternal and" (table-condition schema name) "order by t.tgname")))

  ;; PostgreSQL has no function that writes a table's CREATE statement.
  ;; Left out are the owner, tablespace, storage, statistics, inheritance,
  ;; replica identity, row security and publications.
  (define definition-sql
    "with t as (
       select c.oid, c.oid::regclass::text as name, c.relkind, c.relispartition, c.relacl, c.relowner
       from pg_class c join pg_namespace n on n.oid = c.relnamespace where")

  (define definition-rest
    "), cols as (
       select a.attnum, format('  %I %s%s%s%s', a.attname, format_type(a.atttypid, a.atttypmod),
           case when a.attcollation <> ty.typcollation then ' COLLATE ' || a.attcollation::regcollation::text else '' end,
           case when a.attgenerated = 's' then ' GENERATED ALWAYS AS (' || pg_get_expr(d.adbin, d.adrelid) || ') STORED'
                when a.attgenerated = 'v' then ' GENERATED ALWAYS AS (' || pg_get_expr(d.adbin, d.adrelid) || ') VIRTUAL'
                when a.attidentity = 'a' then ' GENERATED ALWAYS AS IDENTITY'
                when a.attidentity = 'd' then ' GENERATED BY DEFAULT AS IDENTITY'
                when d.adbin is not null then ' DEFAULT ' || pg_get_expr(d.adbin, d.adrelid)
                else '' end,
           case when a.attnotnull then ' NOT NULL' else '' end) as line
       from t join pg_attribute a on a.attrelid = t.oid join pg_type ty on ty.oid = a.atttypid
       left join pg_attrdef d on d.adrelid = a.attrelid and d.adnum = a.attnum
       where a.attnum > 0 and not a.attisdropped
     ), cons as (
       select con.conname, format('  CONSTRAINT %I %s', con.conname, pg_get_constraintdef(con.oid)) as line
       from t join pg_constraint con on con.conrelid = t.oid where con.contype in ('p','u','f','c','x')
     )
     select case when t.relkind in ('v','m') then
         format(E'CREATE %sVIEW %s AS\\n%s', case t.relkind when 'm' then 'MATERIALIZED ' else '' end, t.name, pg_get_viewdef(t.oid, true))
       else concat_ws(E'\\n',
       case when t.relispartition then
         format('CREATE TABLE %s PARTITION OF %s %s;', t.name, (select inhparent::regclass from pg_inherits where inhrelid = t.oid),
           (select pg_get_expr(relpartbound, oid) from pg_class where oid = t.oid))
       else
         format(E'CREATE %sTABLE %s (\\n%s\\n)%s;', case t.relkind when 'f' then 'FOREIGN ' else '' end, t.name,
           (select string_agg(line, E',\\n' order by k, n) from
             (select 1 as k, attnum::int as n, line from cols
              union all select 2, row_number() over (order by conname), line from cons) x),
           case t.relkind when 'p' then ' PARTITION BY ' || pg_get_partkeydef(t.oid)
                          when 'f' then (select ' SERVER ' || quote_ident(s.srvname) from pg_foreign_table ft
                                         join pg_foreign_server s on s.oid = ft.ftserver where ft.ftrelid = t.oid)
                          else '' end)
       end,
       (select string_agg(pg_get_indexdef(i.indexrelid) || ';', E'\\n' order by i.indexrelid) from pg_index i
        where i.indrelid = t.oid and not exists (select from pg_constraint c where c.conindid = i.indexrelid and c.conrelid = t.oid)
          and not exists (select from pg_inherits h where h.inhrelid = i.indexrelid)),
       (select string_agg(pg_get_triggerdef(tg.oid) || ';', E'\\n' order by tg.tgname)
        from pg_trigger tg where tg.tgrelid = t.oid and not tg.tgisinternal and tg.tgparentid = 0),
       (select format('COMMENT ON TABLE %s IS %L;', t.name, d) from obj_description(t.oid, 'pg_class') d where d is not null),
       (select string_agg(format('COMMENT ON COLUMN %s.%I IS %L;', t.name, a.attname, col_description(t.oid, a.attnum)), E'\\n' order by a.attnum)
        from pg_attribute a where a.attrelid = t.oid and a.attnum > 0 and col_description(t.oid, a.attnum) is not null),
       (select string_agg(format('GRANT %s ON TABLE %s TO %s;', x.privilege_type, t.name,
                 case when x.grantee = 0 then 'PUBLIC' else quote_ident(pg_get_userbyid(x.grantee)) end), E'\\n')
        from aclexplode(t.relacl) x where x.grantee <> t.relowner)) end
     from t")

  (define (one-value link . parts)
    (let ([rows (apply link-query link parts)]) (and (pair? rows) (vector-ref (car rows) 0))))

  (define (definition link schema name)
    (or (one-value link definition-sql (table-condition schema name) definition-rest) (missing schema name)))

  ;; An aggregate has no source to show.
  (define (routine-definition link id)
    (one-value link "select case when p.prokind <> 'a' then pg_get_functiondef(p.oid) end from pg_proc p where p.oid = " (bound id "oid")))

  (define (sizes link schema name)
    (let ([rows (link-query link
                  "select z.* from pg_class c join pg_namespace n on n.oid = c.relnamespace, lateral " (family "c.oid")
                    "select sum(pg_table_size(f.oid)), sum(pg_indexes_size(f.oid)), sum(pg_total_relation_size(f.oid)) from f) z
                   where" (table-condition schema name))])
      (when (null? rows) (missing schema name))
      (apply make-sizes (map number (vector->list (car rows))))))

  ;; Scaled by the pages each table has, it is what the planner works with.
  ;; A table never analyzed that holds something leaves the whole unknown.
  (define (estimate link schema name)
    (number
      (one-value link
        "select case when c.relkind = 'v' then null else " (family "c.oid")
            "select case when bool_or(k.reltuples < 0 and (k.relkind = 'f' or pg_relation_size(k.oid) > 0)) then null
                         else sum(case when k.reltuples < 0 then 0 when k.relpages = 0 or k.relkind = 'f' then k.reltuples
                                       else k.reltuples / k.relpages * (pg_relation_size(k.oid) / current_setting('block_size')::int) end)::bigint end
             from f join pg_class k on k.oid = f.oid where k.relkind in ('r','m','f')) end
         from pg_class c join pg_namespace n on n.oid = c.relnamespace where" (table-condition schema name))))

  ;; The data (sql completion)'s make-catalogue takes, in its order.
  (define (completion link)
    (define fields (make-hashtable string-hash string=?))
    (define rows
      (link-query link
        "select c.oid, n.nspname, c.relname, c.relkind::text from pg_class c join pg_namespace n on n.oid = c.relnamespace
         where c.relkind in ('r','p','v','m','f') and" own-schemas "order by n.nspname, c.relname"))
    (for-each
      (lambda (r)
        (hashtable-update! fields (vector-ref r 0) (lambda (found) (cons (list (vector-ref r 1) (vector-ref r 2)) found)) '()))
      (link-query link
        "select a.attrelid, a.attname, format_type(a.atttypid, a.atttypmod)
         from pg_attribute a join pg_class c on c.oid = a.attrelid join pg_namespace n on n.oid = c.relnamespace
         where a.attnum > 0 and not a.attisdropped and c.relkind in ('r','p','v','m','f') and" own-schemas "order by a.attrelid, a.attnum desc"))
    (list
      (map (lambda (r)
             (list (vector-ref r 1) (vector-ref r 2) (if (member (vector-ref r 3) '("v" "m")) 'view 'table)
               (hashtable-ref fields (vector-ref r 0) '())))
           rows)
      (map vector->list
           (link-query link
             "select n.nspname, p.proname, min(case when n.nspname <> 'pg_catalog' then '(' || pg_get_function_identity_arguments(p.oid) || ')' end)
              from pg_proc p join pg_namespace n on n.oid = p.pronamespace
              where n.nspname !~ '^pg_(toast|temp)' and n.nspname <> 'information_schema'
                and p.prorettype not in ('internal'::regtype, 'trigger'::regtype, 'event_trigger'::regtype)
              group by 1, 2 order by 1, 2"))
      (map vector->list
           (link-query link
             "select n.nspname, format_type(t.oid, null) from pg_type t join pg_namespace n on n.oid = t.typnamespace
              where n.nspname = 'pg_catalog' and t.typtype = 'b' and t.typelem = 0
              union all
              select n.nspname, t.typname from pg_type t join pg_namespace n on n.oid = t.typnamespace
              where" own-schemas "and t.typtype in ('b','e','d','c','r') and t.typcategory <> 'A'
                and (t.typrelid = 0 or (select relkind from pg_class where oid = t.typrelid) = 'c')
              order by 1, 2"))
      (map (lambda (k)
             (list (foreign-key-schema k) (foreign-key-table k) (foreign-key-columns k)
               (foreign-key-other-schema k) (foreign-key-other-table k) (foreign-key-other-columns k)))
           (foreign-keys link "k.conparentid = 0"))
      (parse-array (one-value link "select current_schemas(true)::text[]"))))

  (define (array-of numbers) (string-append "{" (apply string-append (join "," (map number->string numbers))) "}"))

  (define (types link pairs)
    (if (null? pairs)
        '()
        (map (lambda (row) (vector-ref row 0))
          (link-query link "select format_type(t, m) from unnest(" (bound (array-of (map car pairs)) "oid[]") ", " (bound (array-of (map cdr pairs)) "int4[]")
            ") with ordinality as x (t, m, n) order by n"))))

  (define (origins link tables)
    (filter values
      (map (lambda (row)
             (let* ([schema (vector-ref row 1)] [name (vector-ref row 2)] [table (number (vector-ref row 0))] [key (relation-key (relation link schema name))])
               (and key
                    (let ([columns (map (lambda (row) (cons (vector-ref row 1) (number (vector-ref row 0))))
                                     (link-query link "select attnum, attname from pg_attribute where attrelid = " (bound (number->string table) "oid")))])
                      (list table schema name
                        (map (lambda (part) (cons (cdr (assoc (key-part-name part) columns)) (key-part-name part))) key)
                        columns)))))
        (if (null? tables)
            '()
            (link-query link "select c.oid, n.nspname, c.relname from pg_class c join pg_namespace n on n.oid = c.relnamespace where c.relkind in ('r', 'p') and c.oid = any("
              (bound (array-of tables) "oid[]") ")")))))

  (define postgres-catalogue
    (make-schema-reader databases schemas objects every-object relation referrers indexes constraints triggers definition
      routine-definition sizes estimate completion types origins)))
