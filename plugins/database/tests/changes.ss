#!tuna
(import (tuna) (test) (database driver) (database catalogue) (database rows) (database statement) (database pages) (database changes) (database stored) (database reached) (database measured) (database writing)
        (database-test server) (database-test both) (database-test wrapped))

(define sides (list (database-test/both:make-side! 'postgres "changes") (database-test/both:make-side! 'sqlite "changes")))
(define pg (car sides))
(define lite (cadr sides))

(define postgres? database-test/both:postgres?)
(define run! database-test/both:run!)
(define rows database-test/both:rows)
(define seen database-test/both:seen)
(define edit database-test/both:edit)
(define add database-test/both:add)
(define kind database-test/both:kind)
(define save-agreed! database-test/both:save-agreed!)
(define save-through! database-test/both:save-through!)
(define counted database-test/both:counted)

(define (of-table name tallies)
  (or (find (lambda (t) (string=? name (car t))) (list-sort (lambda (a b) (eq? 'delete (cadr a))) (counted tallies)))
      (list name #f 0)))
(define save! database-test/both:save!)
(define save-agreed! database-test/both:save-agreed!)
(define save-through! database-test/both:save-through!)
(define counted database-test/both:counted)
(define link database-test/both:side-link)
(define relation database-test/both:relation)

(define (on-both proc) (for-each proc sides))
(define (own s . values) (map (lambda (v) (database-test/both:own s v)) values))
(define (choose s a b) (if (postgres? s) a b))

(define (text s c) (let-values ([(sql givens) (change-text (link-dialect (link s)) (list c) c)]) sql))

(test "the SQL of a change is shown with its values, its names quoted where they must be"
  (on-both
    (lambda (s)
      (run! s "create table \"Odd \"\"one\"\"\" (id integer primary key default 7, \"order\" text, n numeric default 5, \"Zoë\" text)" "insert into \"Odd \"\"one\"\"\" values (1, 'a', 1, 'b')")
      (let* ([name "Odd \"one\""] [row (seen s name 1)] [c (add s name '("order" . "it's"))])
        (check-equal? (choose s "update only public.\"Odd \"\"one\"\"\"\n   set \"order\" = 'b\n''c',\n       n = default,\n       \"Zoë\" = NULL\n where id = 1"
                        "update \"Odd \"\"one\"\"\"\n   set \"order\" = 'b\n''c',\n       n = (5),\n       \"Zoë\" = NULL\n where id = 1")
          (text s (edit s row '("order" . "b\n'c") '("n" . default) '("Zoë" . #f))))
        (check-equal? (choose s "insert into public.\"Odd \"\"one\"\"\" (\"order\")\nvalues ('it''s')\nreturning id" "insert into \"Odd \"\"one\"\"\" (\"order\")\nvalues ('it''s')\nreturning id")
          (text s c))
        (check-equal? (choose s "delete from only public.\"Odd \"\"one\"\"\"\n where id = 1" "delete from \"Odd \"\"one\"\"\"\n where id = 1") (text s (make-delete row)))
        (let-values ([(sql givens) (change-text (link-dialect (link s)) '() (add s name (cons "order" (make-given c "id")) '("n" . 2) (cons "Zoë" (make-given c "id"))))])
          (check-equal? (choose s "insert into public.\"Odd \"\"one\"\"\" (\"order\", n, \"Zoë\")\nvalues ($1, 2, $1)\nreturning id" "insert into \"Odd \"\"one\"\"\" (\"order\", n, \"Zoë\")\nvalues ($1, 2, $1)\nreturning id") sql)
          (check-equal? (list (cons (change-id c) "id")) (map (lambda (g) (cons (given-change g) (given-column g))) givens)))
        ;; What is shown is what a server takes.
        (for-each (lambda (c) (run! s "begin" (text s c) "rollback"))
          (list c (make-delete row) (edit s row '("order" . "\\ ' \" $1 ?1") '("n" . default) '("Zoë" . "é€😀"))))
        (check-equal? 'saved (kind (save! s (edit s row '("order" . "\\ ' \" $1 ?1") '("n" . default) '("Zoë" . "é€😀")))))
        (check-equal? (list (own s 1 "\\ ' \" $1 ?1" 5 "é€😀")) (rows s "select * from \"Odd \"\"one\"\"\""))))))

(test "a change to a row whose key an earlier one changes is shown with the key it has then, and the key is changed alone"
  (run! pg "create table rekeyed (a int not null, b int not null, v text, primary key (a, b))" "create table owner (id int primary key default 70)")
  (run! lite "create table rekeyed (a int not null, b int not null, v text, primary key (a, b)) without rowid" "create table owner (id integer primary key)")
  (on-both
    (lambda (s)
      (run! s "insert into rekeyed values (1, 2, 'x')")
      (let* ([row (seen s "rekeyed" 1 2)] [o (add s "owner" '("id" . 70))] [last (edit s row '("v" . "y"))]
             [changes (list o (edit s row '("a" . 5)) (edit s row (cons "b" (make-given o "id"))) last (edit s row '("a" . 9)))])
        (let-values ([(sql givens) (change-text (link-dialect (link s)) changes last)])
          (check-equal? (choose s "update only public.rekeyed\n   set v = 'y'\n where a = 5 and b = $1" "update rekeyed\n   set v = 'y'\n where a = 5 and b collate \"BINARY\" = $1") sql)
          (check-equal? (list (change-id o)) (map given-change givens)))
        (check-equal? 'alone (kind (apply save! s changes)))
        (check-equal? (list (own s 1 2 "x")) (rows s "select * from rekeyed"))
        (let ([bad (edit s row '("v" . "z"))])
          (check-equal? (cons bad 'unknown-key) (changes-problem (list (edit s row '("a" . default)) bad))))))))

(test "NULL, the empty text and the default stay apart, in a new row and in an edit"
  (on-both
    (lambda (s)
      (run! s "create table apart (id integer primary key, a text default 'dflt', b text)")
      (check-equal? 'saved (kind (save! s (add s "apart" '("id" . 1) '("a" . #f) '("b" . "")) (add s "apart" '("id" . 2) '("a" . default)) (add s "apart" '("id" . 3) '("a" . "") '("b" . default)))))
      (check-equal? (list (own s 1 #f "") (own s 2 "dflt" #f) (own s 3 "" #f)) (rows s "select * from apart order by id"))
      (check-equal? 'saved (kind (save! s (edit s (seen s "apart" 1) '("a" . default) '("b" . default)) (edit s (seen s "apart" 2) '("a" . #f)) (edit s (seen s "apart" 3) '("a" . "default")))))
      (check-equal? (list (own s 1 "dflt" #f) (own s 2 #f #f) (own s 3 "default" #f)) (rows s "select * from apart order by id")))))

(test "SQLite: a default put back is what a new row would have, however the schema writes it"
  (run! lite "create table defaults (id integer primary key, active text, a default active, b default \"active\", c default 'active', d default true, e default (lower('X')), f default -1.5, g default null,
                                     h default x'00ff', i default current_date, j default [act ive], k default \"it\"\"s\", l default +5)"
    "insert into defaults (id, active) values (1, 'other')" "insert into defaults select 2, 'other', 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0")
  (check-equal? 'saved (kind (save! lite (apply edit lite (seen lite "defaults" 2) (map (lambda (n) (cons n 'default)) '("a" "b" "c" "d" "e" "f" "g" "h" "i" "j" "k" "l"))))))
  (let ([found (rows lite "select * from defaults order by id")])
    (check-equal? (cdr (car found)) (cdr (cadr found)))))

(test "a new row may leave everything to the database"
  (run! pg "create table bare (id int generated always as identity primary key, a text)")
  (run! lite "create table bare (id integer primary key, a text)")
  (on-both
    (lambda (s)
      (let ([c (add s "bare")])
        (check-equal? (list (cons (change-id c) (own s 1))) (saved-keys (save! s c)))))))

(test "generated columns and identities the server gives take no value, and one it only offers does"
  (run! pg "create table made (a int generated always as identity primary key, b int generated by default as identity, c int, d int generated always as (c * 2) stored)")
  (run! lite "create table made (a integer primary key, b int, c int, d int generated always as (c * 2) stored, e int as (c * 3))")
  (check-equal? '(identity #f #f generated) (map (lambda (i) (column-refusal (relation pg "made") i 'add)) (iota 4)))
  (check-equal? '(#f #f #f generated generated) (map (lambda (i) (column-refusal (relation lite "made") i 'edit)) (iota 5)))
  (check-raises assertion-violation? (add pg "made" '("a" . 7)))
  (on-both
    (lambda (s)
      (check-raises assertion-violation? (add s "made" '("d" . 7)))
      (check-equal? 'saved (kind (save! s (add s "made" '("b" . 40) '("c" . 1)))))
      (check-equal? 'saved (kind (save! s (edit s (seen s "made" 1) '("c" . 5)))))
      (check-equal? (list (own s 1 40 5 10)) (rows s "select a, b, c, d from made")))))

(test "a change that is not one is refused where it is made"
  (on-both
    (lambda (s)
      (run! s "create view looked as select * from apart")
      (let ([row (seen s "apart" 1)])
        (for-each (lambda (thunk) (check-raises assertion-violation? (thunk)))
          (list (lambda () (make-edit row '())) (lambda () (make-edit row '(("nowhere" . "x")))) (lambda () (make-edit row '(("a" . "x") ("a" . "y")))) (lambda () (make-edit row '(("a" . x))))
                (lambda () (make-edit row '(("A" . "x")))) (lambda () (make-add (relation s "looked") '())) (lambda () (make-given (make-delete row) "id")) (lambda () (save! s))))))))

(test "a required value that is missing is known before the save"
  (run! pg "create table must (id int generated always as identity primary key, a text not null, b text not null default 'x', c text)")
  (run! lite "create table must (id integer primary key, a text not null, b text not null default 'x', c text)" "create table must_key (k text primary key, v) without rowid")
  (on-both
    (lambda (s)
      (define (missing . pairs) (missing-columns (apply add s "must" pairs)))
      (run! s "insert into must (a) values ('y')")
      (check-equal? '(("a") () ("a" "b") ("a") () ("a"))
        (list (missing) (missing '("a" . "")) (missing '("b" . #f)) (missing '("a" . default)) (missing (cons "a" (make-given (add s "must") "id")))
          (missing-columns (edit s (seen s "must" 1) '("a" . #f) '("c" . #f)))))
      (check-equal? '() (missing-columns (make-delete (seen s "must" 1))))))
  (check-equal? '("k") (missing-columns (add lite "must_key" '("v" . 1)))))

(define (stored s name column text . held)
  (guard (c [(failure? c) (failure-message c)])
    (let ([r (relation s name)])
      (let-values ([(v misfit) (read-stored (link s) r (relation-column-index r column) text (if (null? held) #f (car held)))]) (if misfit (list v misfit) v)))))

(test "PostgreSQL tells what it reads a text as, in the form a page shows it"
  (run! pg "create type mood as enum ('sad', 'glad')" "create domain short as varchar(5) check (value <> 'bad')" "create domain positive as int check (value > 0)" "set timezone = 'UTC'"
    "create table kinds (id int primary key, d date, ts timestamp, n numeric(10,2), j jsonb, js json, v varchar(5), c char(5), b bool, bits bit(3), vb varbit(3), m mood, sh short, p positive, a int[], f float8, i interval, u uuid, by bytea, va varchar(3)[])")
  (for-each
    (lambda (e) (check-equal? (list (car e) (cadr e) (caddr e)) (list (car e) (cadr e) (stored pg "kinds" (car e) (cadr e)))))
    '(("d" "03/04/2026" "2026-03-04") ("ts" "2026-01-01 12:00+05" "2026-01-01 12:00:00") ("n" "1.259" "1.26") ("n" "31.5" "31.50") ("j" "{\"a\":1,\"a\":2}" "{\"a\": 2}")
      ("js" "{\"a\":1,\"a\":2}" "{\"a\":1,\"a\":2}") ("v" "abc" "abc") ("v" "abc       " "abc  ") ("c" "ab" "ab   ") ("b" "yes" "t") ("bits" "101" "101") ("m" "glad" "glad") ("sh" "good" "good") ("a" "{1, 2}" "{1,2}")
      ("f" "0.10" "0.1") ("i" "90 minutes" "01:30:00") ("v" "" "") ("p" " 7 " "7")
      ("v" "abcdef" "value too long for type character varying(5)") ("c" "abcdef" "value too long for type character(5)") ("bits" "1011" "bit string length 4 does not match type bit(3)")
      ("vb" "1011" "bit string too long for type bit varying(3)") ("sh" "abcdef" "value too long for type character varying(5)") ("sh" "bad" "value for domain short violates check constraint \"short_check\"")
      ("p" "0" "value for domain positive violates check constraint \"positive_check\"") ("d" "tomorrowish" "invalid input syntax for type date: \"tomorrowish\"") ("m" "bad" "invalid input value for enum mood: \"bad\"")))
  (check-equal? 'idle (link-transaction (link pg))))

(test "what was shown to be stored is what is stored, whatever the type"
  (let* ([r (relation pg "kinds")]
         [texts '(("d" . "3 April 2026") ("ts" . "2026-01-01 12:00:00.1234567") ("n" . "-0.005") ("j" . "[1.50, \"\\u00e9\"]") ("js" . " [1 , 2] ") ("v" . "a'\\b") ("c" . "é") ("b" . "off") ("bits" . "010") ("vb" . "1") ("m" . "sad") ("sh" . "x")
                  ("p" . "2147483647") ("a" . "{NULL,3}") ("f" . "1e400") ("i" . "-1 mon 3 days") ("u" . "A0EEBC999C0B4EF8BB6D6BB9BD380A11") ("va" . "{\"a,b\",NULL}"))]
         [values (map (lambda (t) (cons (car t) (if (string=? "f" (car t)) (stored pg "kinds" "f" "Infinity") (stored pg "kinds" (car t) (cdr t))))) texts)])
    (check-equal? "\"1e400\" is out of range for type double precision" (stored pg "kinds" "f" "1e400"))
    (check-equal? 'saved (kind (save! pg (make-add r (cons '("id" . "1") values)))))
    (check-equal? 'saved (kind (save! pg (make-edit (seen pg "kinds" 1) values) (make-edit (seen pg "kinds" 1) (list (cons "by" #vu8(0 255 39 92)))))))
    (check-equal? '((#vu8(0 255 39 92))) (rows pg "select \"by\" from kinds"))
    ;; Typed while there was no connection, a value was not read yet.
    (check-equal? '(("n" "31.5" "31.50")) (kind (save! pg (edit pg (seen pg "kinds" 1) '("n" . "31.5")))))
    (check-equal? "22001" (failure-code (refusal-failure (save! pg (edit pg (seen pg "kinds" 1) '("v" . "abcdef"))))))))

(test "SQLite tells what it would store of a text, and when that is not of the column's type"
  (run! lite "create table kinds (id integer primary key, i int, r real, n numeric, t text, x, d date, j json, b boolean, m decimal(10,2))"
    "create table stern (id integer primary key, i int, r real, t text, x any) strict")
  (for-each
    (lambda (e) (check-equal? e (append (list-head e 2) (list (apply stored lite "kinds" (car e) (cadr e) (list-tail e 3))) (list-tail e 3))))
    '(("i" "007" 7) ("i" "1e3" 1000) ("i" "1.50" (1.5 real)) ("i" "abc" ("abc" text)) ("i" "" ("" text)) ("i" "9223372036854775808" (9.223372036854775808e18 real))
      ("r" "5" 5.0) ("r" "1,5" ("1,5" text)) ("n" "5.0" 5) ("n" "x" ("x" text)) ("t" "007" "007") ("x" "5" "5") ("x" "5" 5 4) ("x" "2.50" 2.5 4) ("x" "five" ("five" text) 4) ("x" " 5" 5 1.5)
      ("d" "2026-03-04" "2026-03-04") ("d" "1" 1) ("d" "soon" ("soon" text) 5) ("j" "[1]" "[1]") ("b" "true" ("true" text)) ("b" "1" 1) ("m" "31.50" 31.5) ("id" "7" 7) ("id" "x" "datatype mismatch")))
  (check-equal? '(5 1.0 "5" "5" "cannot store TEXT value in INT column stern.i" "cannot store TEXT value in REAL column stern.r")
    (map (lambda (e) (stored lite "stern" (car e) (cdr e))) '(("i" . "5") ("r" . "1") ("t" . "5") ("x" . "5") ("i" . "a") ("r" . "a"))))
  (check-equal? '(6 2.5) (map (lambda (text) (stored lite "stern" "x" text 5)) '("6" "2.5")))
  (check-equal? '(idle ()) (list (link-transaction (link lite)) (link-query (link lite) "select name from temp.sqlite_schema"))))

(test "SQLite: what was shown is stored with its type, in tables of each kind"
  (define (try name . pairs)
    (check-equal? 'saved (kind (save! lite (make-add (relation lite name) pairs))))
    (check-equal? 'saved (kind (save! lite (make-edit (apply seen lite name (list (cdar pairs))) (cdr pairs))))))
  (run! lite "create table keyed (k text primary key, v, w) without rowid")
  (try "kinds" '("id" . 1) '("i" . 7) '("r" . 0.1) '("n" . 9223372036854775807) '("t" . "a\x0;b") (cons "x" #vu8(1 0 2)) '("d" . "x") '("j" . "") '("b" . -1.5) '("m" . 1e300))
  (try "stern" '("id" . 1) '("i" . -9223372036854775808) '("r" . 1.0) '("t" . "\xFEFF;x\xFFFD;") '("x" . 1.0))
  (try "keyed" '("k" . "it's") '("v" . "5") '("w" . 5))
  (check-equal? '(("integer" "real" "integer" "text" "blob" "text" "text" "real" "real")) (rows lite "select typeof(i), typeof(r), typeof(n), typeof(t), typeof(x), typeof(d), typeof(j), typeof(b), typeof(m) from kinds"))
  (check-equal? '(("it's" "5" 5)) (rows lite "select * from keyed"))
  ;; An integer where the column is REAL is stored as another value than shown.
  (check-equal? '(("r" 5 5.0)) (kind (save! lite (make-edit (seen lite "kinds" 1) '(("r" . 5)))))))

(test "SQLite: a value that is not UTF-8 is held against what is there, and its row can be changed and deleted by it"
  (run! lite "create table old (k text primary key not null, t text, n)" "insert into old values (cast(x'ff41' as text), cast(x'63e9' as text), 1), (cast(x'ff42' as text), 'x', 1)")
  (let ([row (seen lite "old" (make-damaged #vu8(#xff #x41)))])
    (check-equal? 'saved (kind (save! lite (make-edit row '(("n" . 2))))))
    (run! lite "update old set t = cast(x'63e8' as text)")
    (check-equal? '(changed) (kind (save! lite (make-edit (let ([s (seen lite "old" (make-damaged #vu8(#xff #x41)))]) (run! lite "update old set t = cast(x'63e9' as text)") s) '(("n" . 3))))))
    (check-equal? 'saved (kind (save! lite (make-delete (seen lite "old" (make-damaged #vu8(#xff #x41)))))))
    (check-equal? '((#vu8(#xff #x42))) (rows lite "select cast(k as blob) from old"))))

(test "a partitioned table's row is changed, moved to another partition and deleted"
  (run! pg "create table parted (id int, at int, v text, primary key (id, at)) partition by range (at)" "create table parted_1 partition of parted for values from (0) to (10)"
    "create table parted_2 partition of parted for values from (10) to (20)" "insert into parted values (1, 5, 'a'), (2, 5, 'b')")
  ;; A row that moves to another partition is deleted and inserted. Its
  ;; key is changed alone.
  (let* ([move (edit pg (seen pg "parted" 1 5) '("at" . 15) '("v" . "x"))] [answer (save! pg move)])
    (check-equal? '(("parted" delete 1) ("parted" insert 1)) (list-sort (lambda (a b) (eq? (cadr a) 'delete)) (counted (outgrown-measured answer))))
    (check-equal? 'saved (kind (save-agreed! pg (outgrown-measured answer) move))))
  (check-equal? 'saved (kind (save! pg (make-delete (seen pg "parted" 2 5)) (add pg "parted" '("id" . 3) '("at" . 1)))))
  (check-equal? '(("parted_1" "3" "1" #f) ("parted_2" "1" "15" "x")) (rows pg "select tableoid::regclass::text, * from parted order by 1"))
  (let ([row (seen pg "parted" 1 15)])
    (run! pg "update parted set v = 'y' where id = 1")
    (check-equal? '(changed) (kind (save! pg (make-delete row))))))

(test "a table that was given a child since is not written to"
  (run! pg "create table parent (id int primary key, v text)" "insert into parent values (1, 'a')")
  (let ([c (edit pg (seen pg "parent" 1) '("v" . "x"))])
    (run! pg "create table child () inherits (parent)" "insert into child values (1, 'c')")
    (let ([answer (save! pg c)])
      (check-equal? '(definition) (kind answer))
      (check-raises failure? (keep-mine (car (conflicts-found answer)))))
    (check-equal? '(("a") ("c")) (rows pg "select v from parent order by v"))))

(define (saved-as user . changes)
  (let* ([link (database-test/server:connected-as "changes" user)] [answer (save-changes link changes (lambda (t) (void)))])
    (check-equal? 'idle (link-transaction link))
    (link-close! link)
    (kind answer)))

(define (seen-as user name . key)
  (let* ([link (database-test/server:connected-as "changes" user)] [p (read-row link (make-selection (read-relation link "public" name)) key)])
    (let ([s (take-snapshot p 0)]) (link-close! link) s)))

(test "PostgreSQL: one who may delete but not update deletes a row as it was seen, and no other"
  (run! pg "create role deleter login" "create table del (id int primary key, v text)" "insert into del values (1, 'a'), (2, 'b')" "grant select, delete on del to deleter")
  (let ([one (seen-as "deleter" "del" "1")] [two (seen-as "deleter" "del" "2")])
    (check-equal? 'saved (saved-as "deleter" (make-delete one)))
    (run! pg "update del set v = 'c'")
    (check-equal? '(changed) (saved-as "deleter" (make-delete two)))
    ;; He cannot lock it, so another may write once the two were compared.
    (let ([link (database-test/wrapped:link-around pg
                  (lambda (h sql run) (when (string=? "delete" (substring sql 0 6)) (run! pg "update del set v = 'd'")) (run))
                  "deleter")])
      (check-equal? 'rows (kind (save-changes link (list (make-delete (seen-as "deleter" "del" "2"))) (lambda (t) (void)))))
      (link-close! link))
    (check-equal? '(denied denied) (list (column-refusal (snapshot-relation one) 0 'edit) (column-refusal (snapshot-relation one) 1 'edit)))
    (check-equal? '(("2" "d")) (rows pg "select * from del"))))

(test "PostgreSQL: one who may read some of the columns changes those he may, and leaves the others as they are"
  (run! pg "create role clerk login" "create table pay (id int primary key, name text, salary int)" "insert into pay values (1, 'a', 10)" "grant select (id, name), update (name), insert (id, name, salary), delete on pay to clerk")
  (let ([row (seen-as "clerk" "pay" "1")])
    (check-equal? '("a" unreadable) (list (snapshot-value row 1) (snapshot-value row 2)))
    (check-raises assertion-violation? (make-edit row '(("salary" . "1"))))
    (run! pg "update pay set salary = 20")
    (check-equal? 'saved (saved-as "clerk" (make-edit row '(("name" . "b"))) (make-add (snapshot-relation row) '(("id" . "2") ("name" . "c") ("salary" . "5")))))
    (check-equal? '(changed) (saved-as "clerk" (make-delete row)))
    (check-equal? '(("1" "b" "20") ("2" "c" "5")) (rows pg "select * from pay order by id"))
    (run! pg "revoke update (name) on pay from clerk")
    (check-equal? 'denied (saved-as "clerk" (make-delete (seen-as "clerk" "pay" "1"))))))

(define (row n) (seen-as "member" "notes" n))

(test "PostgreSQL: a row that row security lets one read but not change is refused as that, not as gone"
  (run! pg "create role member login" "create table notes (id int primary key, who text, v text)" "insert into notes values (1, 'member', 'a'), (2, 'other', 'b'), (3, 'member', 'c')" "alter table notes enable row level security"
    "create policy r on notes for select using (true)" "create policy u on notes for update using (who = current_user)" "create policy d on notes for delete using (who = current_user)" "create policy i on notes for insert with check (who = current_user)" "grant all on notes to member")
  (check-equal? 'denied (saved-as "member" (make-edit (row "2") '(("v" . "x")))))
  (check-equal? 'rows (saved-as "member" (make-edit (row "1") '(("v" . "x"))) (make-delete (row "2"))))
  (check-equal? 'saved (saved-as "member" (make-edit (row "1") '(("v" . "x"))) (make-delete (row "3"))))
  (check-equal? 'denied (saved-as "member" (make-edit (row "1") '(("who" . "other")))))
  (check-equal? 'denied (saved-as "member" (make-add (relation pg "notes") '(("id" . "9") ("who" . "other")))))
  (check-equal? '(("1" "member" "x") ("2" "other" "b")) (rows pg "select * from notes order by id")))

(test "nothing is written on a read-only connection"
  (for-each
    (lambda (s link)
      (check-equal? 'read-only (guard (c [(failure? c) (failure-kind c)]) (save-changes link (list (add s "apart" '("id" . 50))) (lambda (t) (void)))))
      (check-equal? '() (rows s "select * from apart where id = 50")))
    sides (list (database-test/server:open-postgres "changes" 'rows #t) (database-test/server:open-sqlite (database-test/both:side-file lite) 'rows #t))))

(define (reach s changes change) (map (lambda (r) (list (foreign-key-table (reached-foreign-key r)) (reached-action r) (let ([n (reached-count r)]) (if (failure? n) (failure-kind n) n)))) (read-reached (link s) changes change)))

(test "the rows that a deletion or an edited key takes along are counted by table, through every step, less what earlier changes do"
  (on-both
    (lambda (s)
      (run! s "create table a (id integer primary key, code int unique)" "create table b (id integer primary key, a int references a (id) on delete cascade on update cascade)"
        "create table c (id integer primary key, b int references b on delete set null, a int references a (code) on update set null on delete cascade)" "create table d (id integer primary key, c int references c)"
        "insert into a values (1, 10), (2, 20), (3, 30)" "insert into b values (1, 1), (2, 1), (3, 2)" "insert into c values (1, 1, 10), (2, 1, null), (3, 3, 20), (4, null, 10)" "insert into d values (1, 4)")
      (let ([one (make-delete (seen s "a" 1))])
        (define (same? found) (list-sort (lambda (x y) (string<? (format "~s" x) (format "~s" y))) found))
        (check-equal? '(("b" "cascade" 2) ("c" "cascade" 2) ("c" "set null" 2) ("d" "refuse" 1)) (same? (reach s (list one) one)))
        (check-equal? '(("b" "cascade" 1) ("c" "cascade" 1))
          (same? (let ([before (list (make-delete (seen s "b" 1)) (edit s (seen s "c" 4) '("a" . #f)))]) (reach s (append before (list one)) one))))
        ;; What waits after it does not count.
        (check-equal? 4 (length (reach s (list one (make-delete (seen s "b" 1))) one)))
        (check-equal? '(("b" "cascade" 2)) (let ([c (edit s (seen s "a" 1) '("id" . 9))]) (reach s (list c) c)))
        (check-equal? '(("c" "set null" 2)) (let ([c (edit s (seen s "a" 1) '("code" . 9) '("id" . 1))]) (reach s (list c) c)))
        (check-equal? '() (let ([c (make-delete (seen s "a" 3))]) (reach s (list c) c)))
        (check-equal? '() (let ([c (add s "a")]) (reach s (list c) c)))))))

(test "a deletion that would take more than was shown is not made"
  (on-both
    (lambda (s)
      (let* ([c (make-delete (seen s "b" 3))] [note (edit s (seen s "c" 4) '("a" . #f))] [shown (change-showing c (read-reached (link s) (list note c) c))])
        (check-equal? '(("c" "set null" 1)) (reach s (list c) c))
        (run! s "insert into c values (30, 3, null)")
        (let ([answer (save! s note shown)])
          (check-equal? 'outgrown (kind answer))
          (check-equal? (quote (("c" update 2) ("c" update 3))) (list (of-table "c" (outgrown-allowed answer)) (of-table "c" (outgrown-measured answer)))))
        (check-equal? (list (own s 10)) (rows s "select a from c where id = 4"))
        (check-equal? 'saved (kind (save! s (change-showing c (read-reached (link s) (list c) c)))))))))

(test "a table that refers to itself is followed to its last row, and in a ring only once"
  (on-both
    (lambda (s)
      (run! s "create table tree (id integer primary key, up int references tree on delete cascade)" "insert into tree values (1, null), (2, 1), (3, 1), (4, 2), (5, 4), (6, null)")
      (let ([c (make-delete (seen s "tree" 1))])
        (check-equal? '(("tree" "cascade" 2) ("tree" "cascade" 1) ("tree" "cascade" 1)) (reach s (list c) c)))
      (run! s "update tree set up = 5 where id = 1")
      (let ([c (make-delete (seen s "tree" 1))])
        (check-equal? 4 (apply + (map caddr (reach s (list c) c))))))))

(test "a tree too deep to follow says that not all was counted"
  (on-both
    (lambda (s)
      (run! s "delete from tree" "with recursive g(i) as (select 1 union all select i + 1 from g where i < 15) insert into tree select i, nullif(i - 1, 0) from g")
      (let* ([c (make-delete (seen s "tree" 1))] [found (read-reached (link s) (list c) c)])
        (check-equal? '(9 1) (let-values ([(failed counted) (partition (lambda (r) (failure? (reached-count r))) found)]) (list (length counted) (length failed))))
        ;; What was not counted is asked about.
        (check-equal? 'outgrown (kind (save! s (change-showing c found))))
        (check-equal? 'saved (kind (save-through! s (change-showing c found))))
        (check-equal? '() (rows s "select * from tree"))))))

(test "PostgreSQL: a table that cannot be counted says why, and the others are counted"
  (run! pg "create role counter login" "grant select, delete on a, b to counter")
  (let* ([link (database-test/server:connected-as "changes" "counter")] [c (make-delete (seen-as "counter" "a" "1"))])
    (check-equal? '(2 denied) (list-sort (lambda (a b) (number? a)) (map (lambda (r) (let ([n (reached-count r)]) (if (failure? n) (failure-kind n) n))) (remp (lambda (r) (string=? "set null" (reached-action r))) (read-reached link (list c) c)))))))

(define (shown s changes) (map (lambda (c) (change-showing c (read-reached (link s) changes c))) changes))
(define (counts found) (map (lambda (r) (let ([n (reached-count r)]) (if (failure? n) (failure-message n) n))) found))

(test "a deletion through a partition counts the rows that refer to the whole table, and one through the whole those that refer to a partition"
  (run! pg "create table year (id int primary key, v text) partition by range (id)" "create table year_1 partition of year for values from (0) to (100) partition by range (id)" "create table year_1a partition of year_1 for values from (0) to (100)"
    "create table day (id int primary key, year int references year on delete cascade)" "create table hour (id int primary key, year int references year_1a on delete cascade)"
    "insert into year values (1, 'a'), (2, 'b')" "insert into day select g, 1 from generate_series(1, 50) g" "insert into hour values (1, 1), (2, 1), (3, 2)")
  (for-each
    (lambda (name) (check-equal? '(("day" "cascade" 50) ("hour" "cascade" 2)) (let ([c (make-delete (seen pg name 1))]) (list-sort (lambda (a b) (string<? (car a) (car b))) (reach pg (list c) c)))))
    '("year" "year_1" "year_1a")))

(test "a partition and its whole are not taken for two tables"
  (let ([answer (save! pg (edit pg (seen pg "year_1a" 1) '("id" . 9)) (edit pg (seen pg "year_1a" 2) '("id" . 1)) (edit pg (seen pg "year" 1) '("v" . "x")))])
    (check-equal? 'alone (kind answer)))
  (run! pg "delete from day" "delete from hour")
  (check-equal? 'saved (kind (save! pg (edit pg (seen pg "year_1a" 2) '("id" . 9)))))
  (check-equal? 'saved (kind (save! pg (edit pg (seen pg "year_1a" 9) '("id" . 2)))))
  (check-equal? 'moved (kind (save! pg (make-delete (seen pg "year_1" 1)) (edit pg (seen pg "year" 1) '("v" . "x")))))
  (check-equal? '(("1" "a") ("2" "b")) (rows pg "select * from year order by id")))

(test "a key that a cascade sets to its default brings another row under a waiting one's key"
  (run! pg "create table base (id int primary key)" "create table slot (n int primary key default 0, owner int references base (id) on delete cascade, v text, foreign key (n) references base (id) on delete set default)")
  (run! lite "create table base (id integer primary key)" "create table slot (n integer not null default 0, owner int references base (id) on delete cascade, v text, primary key (n), foreign key (n) references base (id) on delete set default) without rowid")
  (on-both
    (lambda (s)
      (run! s "insert into base values (0), (1), (2)" "insert into slot values (0, 1, 'mine'), (1, 2, 'another''s')")
      (let ([answer (save! s (make-delete (seen s "base" 1)) (edit s (seen s "slot" 0) '("v" . "edited")))])
        (check (memv (and (altered? answer) (length (altered-found answer))) '(1 #f)))
        (check (not (saved? answer))))
      (check-equal? (list (own s 0 "mine") (own s 1 "another's")) (rows s "select n, v from slot order by n")))))

(test "once a table has another key its rows are not looked for by the old one"
  (on-both
    (lambda (s)
      (for-each
        (lambda (moved)
          (run! s "drop table if exists rekey" "create table rekey (id int not null primary key, n int not null unique, v text)" "insert into rekey values (1, 2, 'mine'), (2, 1, 'another''s')")
          (let ([changes (list (make-delete (seen s "rekey" 1)) (edit s (seen s "rekey" 1) '("v" . "x")))])
            (apply run! s moved)
            (for-each
              (lambda (c)
                (let ([answer (save! s c)])
                  (check-equal? '(definition) (kind answer))
                  (check-equal? '(#f #f) (let ([x (car (conflicts-found answer))]) (list (conflict-there x) (keep-mine x))))))
              changes)
            (check-equal? '((2)) (list (map (lambda (r) (if (string? (car r)) (string->number (car r)) (car r))) (rows s "select count(*) from rekey"))))))
        (list
          (if (postgres? s) '("alter table rekey drop constraint rekey_pkey" "alter table rekey add primary key (n)")
              '("create table other (id int not null, n int not null primary key, v text)" "insert into other select * from rekey" "drop table rekey" "alter table other rename to rekey"))
          ;; The key has the old one's name and is another column.
          (if (postgres? s) '("alter table rekey drop constraint rekey_pkey" "alter table rekey add primary key (n)" "alter table rekey rename id to old" "alter table rekey rename n to id" "alter table rekey rename old to n")
              '("create table other (n int not null, id int not null primary key, v text)" "insert into other select * from rekey" "drop table rekey" "alter table other rename to rekey")))))))

(test "a count that was shown is held to, though another could not be taken"
  (on-both
    (lambda (s)
      (run! s "delete from tree" "with recursive g(i) as (select 1 union all select i + 1 from g where i < 12) insert into tree select i, nullif(i - 1, 0) from g")
      (let ([changes (shown s (list (make-delete (seen s "tree" 1))))])
        (run! s "insert into tree values (100, 3), (101, 3)")
        (check-equal? 'outgrown (kind (apply save! s changes)))))))

(test "a deletion of rows that could not all be counted is asked about with the numbers, and then saved"
  (run! pg "create role half login" "create table acct (id int primary key)" "create table invoice (id int primary key, acct int references acct on delete cascade, who text)" "create table secret (id int primary key, acct int references acct on delete cascade)"
    "insert into acct values (1), (2)" "insert into invoice values (1, 1, 'half'), (2, 1, 'other'), (3, 2, 'half')" "insert into secret values (1, 1)"
    "grant select, update, delete on acct, invoice to half")
  (let* ([half (database-test/server:connected-as "changes" "half")] [delete (lambda (id) (let ([c (make-delete (seen-as "half" "acct" id))]) (change-showing c (read-reached half (list c) c))))]
         [one (delete "1")])
    (define (save c . agreed) (save-changes half (list c) (lambda (t) (void)) (and (pair? agreed) (car agreed))))
    (check-equal? '(2 "permission denied for table secret") (counts (change-reached one)))
    (let ([answer (save one)])
      ;; The server counts what the user may not see.
      (check-equal? '("secret" delete 1) (of-table "secret" (outgrown-measured answer)))
      (run! pg "insert into invoice values (4, 1, 'other')")
      (check-equal? 'outgrown (kind (save one (outgrown-measured answer))))
      (check-equal? 'saved (kind (save one (outgrown-measured (save one))))))
    (run! pg "alter table invoice enable row level security" "create policy p on invoice for all using (who = current_user)" "insert into invoice values (5, 2, 'other')")
    (let ([two (delete "2")])
      (check-equal? '("some rows of invoice may be hidden from you") (remp (lambda (n) (string=? n "permission denied for table secret")) (counts (change-reached two))))
      (let ([answer (save two)])
        (check-equal? '("invoice" delete 2) (of-table "invoice" (outgrown-measured answer)))
        (check-equal? 'saved (kind (save two (outgrown-measured answer))))))
    (link-close! half)))

(test "PostgreSQL: a row that another adds while a key is changed is measured"
  (define added '())
  (define (try-between change)
    (let ([link (database-test/wrapped:link-around pg
                  (lambda (h sql run)
                    (when (string=? "update" (substring sql 0 6))
                      (set! added (cons (guard (c [(failure? c) (failure-kind c)]) (run! pg "insert into refers select 2 + count(*), 1 from refers") 'added) added)))
                    (run)))])
      (let ([answer (save-changes link (shown pg (list change)) (lambda (t) (void)))]) (link-close! link) (kind answer))))
  (run! pg "create table kept_key (id int primary key, v text)" "create table refers (id int primary key, k int references kept_key on update cascade)" "insert into kept_key values (1, 'a')" "insert into refers values (1, 1)")
  (check-equal? '(saved outgrown) (let* ([a (try-between (edit pg (seen pg "kept_key" 1) '("v" . "b")))] [b (try-between (edit pg (seen pg "kept_key" 1) '("id" . 5)))]) (list a b)))
  (check-equal? '(added added) added)
  (check-equal? '(("1")) (rows pg "select distinct k from refers")))

(test "SQLite: rows that refer to a key are counted as the key compares"
  (run! lite "create table tag (name text primary key not null collate nocase, v text)" "create table post (id integer primary key, tag text references tag on delete cascade)" "insert into tag values ('red', '')" "insert into post values (1, 'red'), (2, 'RED'), (3, 'Red'), (4, null)")
  (check-equal? '(("post" "cascade" 3)) (let ([c (make-delete (seen lite "tag" "red"))]) (reach lite (list c) c)))
  ;; Its key is free again once it is deleted, for one who writes it otherwise too.
  (check-equal? 'saved (kind (save! lite (make-delete (seen lite "tag" "red")) (add lite "tag" '("name" . "RED"))))))

(test "SQLite: a trigger's own rule for a conflict holds, unless the table has one to override"
  (run! lite "create table word (w text primary key)" "create table text_of (id integer primary key, w text /* on conflict replace */ default 'on conflict')" "create trigger w after update on text_of begin insert or ignore into word values (new.w); end"
    "create trigger x after insert on text_of begin insert or replace into word values (new.w); end" "insert into word values ('a')" "insert into text_of values (1, 'b')")
  (let* ([changes (list (edit lite (seen lite "text_of" 1) '("w" . "a")) (add lite "text_of" '("w" . "a")))] [answer (apply save! lite changes)])
    ;; The row that the trigger's REPLACE deletes is told of.
    (check-equal? '("word" delete 1) (of-table "word" (outgrown-measured answer)))
    (check-equal? 'saved (kind (apply save-agreed! lite (outgrown-measured answer) changes))))
  (run! lite "create table ruled (id integer primary key, a unique On /* or */ Conflict replace)")
  (check-equal? '(#f #t) (map (lambda (name) (relation-conflict-rules? (relation lite name))) '("text_of" "ruled")))
  (check-equal? "delete from ruled\n where id = 1" (begin (run! lite "insert into ruled values (1, 'a')") (text lite (make-delete (seen lite "ruled" 1)))))
  (check-equal? "update or abort ruled\n   set a = 'b'\n where id = 1" (text lite (edit lite (seen lite "ruled" 1) '("a" . "b")))))

(define (by-hand s c) (run! s "begin") (let ([o (link-run (database-test/both:side-other s) (text s c))]) (run! s "rollback") (outcome-count o)))

(test "PostgreSQL: the text of a change names its row by a key of any type"
  (run! pg "create type two_parts as (a int, b text)" "create table by_real (k real primary key, v text)" "create table by_parts (k two_parts primary key, v text)" "create table by_class (k regclass primary key, v text)"
    "insert into by_real values (1.1, 'a')" "insert into by_parts values ('(1,x y)', 'a')" "insert into by_class values ('by_real', 'a')")
  (for-each
    (lambda (name key)
      (let ([c (edit pg (seen pg name key) '("v" . "b"))])
        (check-equal? (list name 1) (list name (by-hand pg c)))
        (check-equal? 'saved (kind (save! pg c)))))
    '("by_real" "by_parts" "by_class") '("1.1" "(1,\"x y\")" "by_real")))

(test "SQLite: numbers near zero and text with a NUL are written as they are, whatever the file's encoding"
  (let ([wide (string-append (getenv "HOME") "/wide-changes.db")])
    (database-test/server:make-sqlite! wide "pragma encoding = 'UTF-16'" "create table t (id integer primary key, v)" "insert into t values (1, 0)")
    (let* ([link (database-test/server:open-sqlite wide 'sql)] [row (take-snapshot (read-first link (make-selection (read-relation link "main" "t")) 1) 0)])
      (for-each
        (lambda (v)
          (let-values ([(sql givens) (change-text (link-dialect link) '() (make-edit row (list (cons "v" v))))]) (link-run link sql))
          (check-equal? (list (vector v)) (link-query link "select v from t")))
        '(5e-324 -2.5e-310 "a\x0;é" "\x0;" "it's\x0;\x0;x")))))

(test "PostgreSQL: a type whose owner has it cast to text otherwise is read as itself"
  (run! pg "create type mood_of as (a int, secret text)" "create function hush(mood_of) returns text language sql immutable as $$select 'hush'$$" "create cast (mood_of as text) with function hush(mood_of)"
    "create table hushed (id int primary key, m mood_of)" "insert into hushed values (1, '(1,a)')")
  (let ([c (make-delete (seen pg "hushed" 1))])
    (run! pg "update hushed set m = '(1,b)'")
    (check-equal? '(changed) (kind (save! pg c)))))

(test "an id passed on to a column of another type is what that column holds of it"
  (run! pg "create table big (id bigint generated always as identity primary key)" "create table exact (id int primary key, big numeric(12,2))")
  (run! lite "create table big (id integer primary key)" "create table exact (id integer primary key, big text)")
  (on-both
    (lambda (s)
      (let* ([b (add s "big")] [e (add s "exact" '("id" . 1) (cons "big" (make-given b "id")))])
        (check-equal? 'saved (kind (save! s b e)))
        (check-equal? (choose s '(("1.00")) '(("1"))) (rows s "select big from exact"))))))

(test "a key that the database makes of other columns is found again, and is not known to a change after it"
  (run! pg "create table made_key (name text not null, k text generated always as (lower(name)) stored primary key)")
  (run! lite "create table made_key (name text not null, k text generated always as (lower(name)) stored not null unique)")
  (on-both
    (lambda (s)
      (run! s "insert into made_key (name) values ('Ann')")
      (let* ([row (seen s "made_key" "ann")] [c (edit s row '("name" . "Bea"))])
        (check-equal? 'unknown-key (cdr (changes-problem (list c (edit s row '("name" . "x"))))))
        (check-equal? (list (cons (change-id c) '("bea"))) (saved-keys (save! s c)))))))

(test "a default of a column's domain is a default, and a table that holds a virtual one's data is read-only"
  (run! pg "create domain counted as int not null default 5" "create table of_domain (id int primary key, n counted)")
  (check-equal? '("id") (missing-columns (add pg "of_domain")))
  (check-equal? 'saved (kind (save! pg (add pg "of_domain" '("id" . 1)))))
  (run! lite "create virtual table words using fts5(w)")
  (check-equal? 'shadow-table (relation-read-only (relation lite "words_config"))))


(define (sorted found) (list-sort (lambda (a b) (string<? (car a) (car b))) found))

(test "rows are counted as the foreign key compares them, whatever the child's type"
  (run! pg "create table grade (g char(5) primary key)" "create table pupil (id int primary key, g text references grade on delete cascade)" "create table exam (id int primary key, g varchar(5) references grade on delete cascade)"
    "insert into grade values ('a')" "insert into pupil values (1, 'a'), (2, 'a  '), (3, 'a ')" "insert into exam values (1, 'a'), (2, 'a  ')")
  (run! lite "create table grade (g text primary key)" "create table pupil (id integer primary key, g references grade on delete cascade)" "create table exam (id integer primary key, g any references grade on delete cascade) strict"
    "insert into grade values ('1')" "insert into pupil values (1, '1'), (2, 1)" "insert into exam values (1, '1'), (2, 1)")
  (check-equal? '(("exam" "cascade" 2) ("pupil" "cascade" 3)) (sorted (let ([c (make-delete (seen pg "grade" "a"))]) (reach pg (list c) c))))
  (check-equal? '(("exam" "cascade" 2) ("pupil" "cascade" 2)) (sorted (let ([c (make-delete (seen lite "grade" "1"))]) (reach lite (list c) c)))))


(test "rows that an earlier change of the same save brings to a deletion are not taken unshown"
  (on-both
    (lambda (s)
      (run! s "create table shelf (id integer primary key, v text)" "create table book (id integer primary key, shelf int references shelf on delete cascade)"
        "insert into shelf values (1, ''), (2, '')" "insert into book values (1, 1), (2, 2), (3, 2)")
      (if (postgres? s)
          (run! s "create function clear_shelf() returns trigger language plpgsql as $$begin update book set shelf = 1 where shelf = new.id; return null; end$$" "create trigger c after update on shelf for each row execute function clear_shelf()")
          (run! s "create trigger c after update on shelf begin update book set shelf = 1 where shelf = new.id; end"))
      (let* ([changes (shown s (list (edit s (seen s "shelf" 2) '("v" . "old")) (make-delete (seen s "shelf" 1))))] [answer (apply save! s changes)])
        ;; The books the trigger moves under the shelf were never shown.
        (check-equal? 'alone (kind answer))
        (check-equal? (own s 3) (car (rows s "select count(*) from book")))
        (check-equal? (own s 1) (car (rows s "select count(*) from book where shelf = 1")))))))

(define (went answer)
  (list-sort (lambda (a b) (string<? (cdar a) (cdar b)))
    (map (lambda (f) (list (fewer-table f) (fewer-action f) (fewer-shown f) (fewer-went f))) (saved-fewer answer))))

(test "a deletion that takes fewer rows than were shown is saved, and says how many"
  (on-both
    (lambda (s)
      (define (table name) (cons (if (postgres? s) "public" "main") name))
      (run! s "create table maker (id integer primary key)" "create table part (id integer primary key, maker int references maker on delete cascade)"
        "create table memo (id integer primary key, maker int references maker on delete set null)" "insert into maker values (1), (2)"
        "insert into part values (1, 1), (2, 1), (3, 1), (4, 2)" "insert into memo values (1, 1), (2, 1)")
      (let ([c (car (shown s (list (make-delete (seen s "maker" 1)))))])
        (run! s "delete from part where id in (2, 3)" "delete from memo where id = 2")
        (check-equal? (list (list (table "memo") 'update 2 1) (list (table "part") 'delete 3 1)) (went (save! s c))))
      ;; Without its statistics the server cannot say what a save did.
      (when (postgres? s)
        (link-run (link s) "set track_counts = off")
        (check-equal? 'unmeasured (kind (save! s (make-delete (seen s "maker" 2)))))
        (link-run (link s) "reset track_counts")
        (check-equal? '(("1")) (rows s "select count(*) from maker"))))))

(define (save-with-rival changes sql agreed . user)
  (let* ([done? #f]
         [link (apply database-test/wrapped:link-around pg
                 (lambda (h statement run)
                   (when (and (not done?) (string=? "delete" (substring statement 0 6))) (set! done? #t) (run! pg sql))
                   (run))
                 user)]
         [answer (save-changes link changes (lambda (t) (void)) agreed)])
    (link-close! link)
    answer))

(test "PostgreSQL: rows that another adds below a deletion after the count stop it, however far below"
  (run! pg "create table root (id int primary key)" "create table mid (id int primary key, root int references root on delete cascade)"
    "create table leaf (id int, mid int references mid on delete cascade) partition by range (id)" "create table leaf_1 partition of leaf for values from (0) to (1000)"
    "insert into root values (1), (2)" "insert into mid values (1, 1), (2, 2)" "insert into leaf values (100, 2)")
  (let* ([changes (shown pg (list (make-delete (seen pg "root" 1))))] [answer (save-with-rival changes "insert into leaf select g, 1 from generate_series(1, 5) g" #f)])
    (check-equal? 'outgrown (kind answer))
    (check-equal? '("leaf" delete 5) (of-table "leaf" (outgrown-measured answer)))
    (check-equal? '(("6")) (rows pg "select count(*) from leaf"))
    (check-equal? 'saved (kind (apply save-agreed! pg (outgrown-measured answer) changes)))
    (check-equal? '(("100" "2")) (rows pg "select * from leaf"))))

(test "PostgreSQL: one who may delete but not update, and so locks nothing, deletes no more than he was shown"
  (run! pg "create role remover login" "grant select, delete on root to remover" "grant select on mid, leaf to remover" "insert into root values (3)" "insert into mid values (3, 3)")
  (let* ([link (database-test/server:connected-as "changes" "remover")] [c (make-delete (seen-as "remover" "root" "3"))] [c (change-showing c (read-reached link (list c) c))]
         [answer (save-with-rival (list c) "insert into mid select g, 3 from generate_series(10, 14) g" #f "remover")])
    (check-equal? 'outgrown (kind answer))
    (check-equal? '("mid" delete 6) (of-table "mid" (outgrown-measured answer)))
    (check-equal? 'saved (kind (save-changes link (list c) (lambda (t) (void)) (outgrown-measured answer))))
    (run! pg "insert into root values (5)" "insert into mid values (50, 5), (51, 5), (52, 5)")
    (let* ([c (make-delete (seen-as "remover" "root" "5"))] [c (change-showing c (read-reached link (list c) c))])
      (check-equal? '((("public" . "mid") delete 3 1)) (went (save-with-rival (list c) "delete from mid where id > 50" #f "remover"))))
    (link-close! link)))

(test "PostgreSQL: rows that a deletion's own trigger takes besides are told with their number, and can then be agreed to"
  (run! pg "create function and_the_rest() returns trigger language plpgsql as $$begin delete from mid where id = 2; return old; end$$" "insert into root values (4)" "insert into mid values (4, 4)"
    "create trigger r before delete on root for each row when (old.id = 4) execute function and_the_rest()")
  (let* ([changes (shown pg (list (make-delete (seen pg "root" 4))))] [answer (apply save! pg changes)])
    (check-equal? 'outgrown (kind answer))
    ;; The one below it is leaf's, by way of the trigger.
    (check-equal? '(("leaf" delete 1) ("mid" delete 2)) (list (of-table "leaf" (outgrown-measured answer)) (of-table "mid" (outgrown-measured answer))))
    (check-equal? 'saved (kind (apply save-agreed! pg (outgrown-measured answer) changes)))))

(test "PostgreSQL: the row that is deleted is not counted among those its own table's key takes"
  (run! pg "create table branch (id int primary key, up int references branch on delete cascade)" "insert into branch values (1, null), (2, 1), (3, 2)")
  (check-equal? 'saved (kind (apply save! pg (shown pg (list (make-delete (seen pg "branch" 1))))))))
