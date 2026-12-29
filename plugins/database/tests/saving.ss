#!tuna
(import (tuna) (test) (database driver) (database catalogue) (database rows) (database pages) (database changes) (database writing) (database-test server) (database-test both) (database-test wrapped))

(define sides (list (database-test/both:make-side! 'postgres "saving") (database-test/both:make-side! 'sqlite "saving")))
(define pg (car sides))
(define lite (cadr sides))

(define postgres? database-test/both:postgres?)
(define run! database-test/both:run!)
(define rows database-test/both:rows)
(define seen database-test/both:seen)
(define edit database-test/both:edit)
(define add database-test/both:add)
(define kind database-test/both:kind)
(define save! database-test/both:save!)
(define save-agreed! database-test/both:save-agreed!)
(define save-through! database-test/both:save-through!)
(define counted database-test/both:counted)
(define link database-test/both:side-link)
(define relation database-test/both:relation)

(define (on-both proc) (for-each proc sides))
(define (own s . values) (map (lambda (v) (database-test/both:own s v)) values))
(define (table s . values) (map (lambda (row) (apply own s row)) values))
(define (choose s a b) (if (postgres? s) a b))

(test "an edit, a new row and a deletion are saved together, and the keys of the rows come back"
  (on-both
    (lambda (s)
      (run! s "create table one (id integer primary key, name text, n int default 5)" "insert into one values (1, 'a', 1), (2, 'b', 2), (3, 'c', 3)")
      (let* ([a (edit s (seen s "one" 1) '("name" . "z") '("n" . #f))] [b (add s "one" '("id" . 9) '("name" . ""))] [c (make-delete (seen s "one" 2))] [answer (save! s a b c)])
        (check-equal? 'saved (kind answer))
        (check-equal? (list (cons (change-id a) (own s 1)) (cons (change-id b) (own s 9))) (saved-keys answer))
        (check-equal? (table s '(1 "z" #f) '(3 "c" 3) '(9 "" 5)) (rows s "select * from one order by id"))
        (check-equal? 'idle (link-transaction (link s)))
        (check-equal? 1 (length (database-test/both:tickets)))))))

(define (changed-elsewhere s name setup sql . pairs)
  (run! s setup)
  (let ([row (seen s name 1)])
    (run! s sql)
    (let ([answer (save! s (apply edit s row pairs))])
      (check-equal? 'idle (link-transaction (link s)))
      answer)))

(test "any change to a row since it was seen is a conflict that tells the columns, in case, scale, type and class as well"
  (run! pg "create collation if not exists loose (provider = icu, locale = 'und-u-ks-level2', deterministic = false)"
    "create table two (id integer primary key, name text collate loose, price numeric, doc json, f float8, tag text)")
  (run! lite "create table two (id integer primary key, name text collate nocase, price, doc text, f real, tag text)")
  (on-both
    (lambda (s)
      (for-each
        (lambda (set column)
          (let ([answer (changed-elsewhere s "two" "insert into two values (1, 'ann', 1.0, '{\"a\":1}', 0.5, 'x')" (string-append "update two set " set " where id = 1") '("tag" . "y"))])
            (check-equal? (list set '(changed)) (list set (kind answer)))
            (check-equal? (list column) (conflict-columns (car (conflicts-found answer))))
            (check-equal? '((#f)) (rows s "select null where not exists (select 1 from two where tag = 'y')")))
          (run! s "delete from two"))
        (list "name = 'ANN'" (choose s "price = 1.00" "price = 1") "doc = '{\"a\": 1}'" "f = 0.25" "tag = null" "name = 'ann '")
        '("name" "price" "doc" "f" "tag" "name")))))

(test "a row that was only written again as it was is no conflict, nor one that changed back"
  (on-both
    (lambda (s)
      (check-equal? 'saved (kind (changed-elsewhere s "two" "insert into two values (1, 'ann', 1.0, null, 0.5, 'x')" "update two set price = price" '("tag" . "y")))))))

(test "a change behind what was cut of a value is a conflict"
  (on-both
    (lambda (s)
      (run! s "create table long (id integer primary key, body text, n int)")
      (let ([body (make-string 5000 #\x)])
        (define (with-letter at) (let ([b (string-copy body)]) (string-set! b at #\y) b))
        (run! s (string-append "insert into long values (1, '" body "', 0)"))
        (let ([row (seen s "long" 1)])
          (run! s (string-append "update long set body = '" (with-letter 4000) "'"))
          (check-equal? '(changed) (kind (save! s (edit s row '("n" . 1))))))
        (let ([row (seen s "long" 1)])
          (check-equal? 'saved (kind (save! s (edit s row '("n" . 1)))))
          (check-equal? 'saved (kind (save! s (edit s (seen s "long" 1) (cons "body" (with-letter 3000))))))
          (check-equal? (list (list (with-letter 3000))) (rows s "select body from long")))))))

(test "a row that is gone is a conflict, and every conflict is told at once"
  (on-both
    (lambda (s)
      (run! s "create table three (id integer primary key, v text)" "insert into three values (1, 'a'), (2, 'b'), (3, 'c'), (4, 'd')")
      (let ([changes (list (edit s (seen s "three" 1) '("v" . "x")) (make-delete (seen s "three" 2)) (edit s (seen s "three" 3) '("v" . "x")) (make-delete (seen s "three" 4)))])
        (run! s "delete from three where id in (1, 2)" "update three set v = 'other' where id = 4")
        (let ([answer (apply save! s changes)])
          (check-equal? '(gone gone changed) (kind answer))
          (check-equal? (map change-id (list (car changes) (cadr changes) (cadddr changes))) (map (lambda (c) (change-id (conflict-change c))) (conflicts-found answer)))
          (check-equal? "other" (snapshot-value (conflict-there (caddr (conflicts-found answer))) 1)))
        (check-equal? (table s '(3 "c") '(4 "other")) (rows s "select * from three order by id"))))))

(test "a conflict is settled by keeping mine, against what is there then, or by letting it go"
  (on-both
    (lambda (s)
      (define (conflict-after sql . pairs)
        (run! s "delete from three" "insert into three values (1, 'a')")
        (let ([c (if (null? pairs) (make-delete (seen s "three" 1)) (apply edit s (seen s "three" 1) pairs))])
          (run! s sql)
          (car (conflicts-found (save! s c)))))
      (let* ([x (conflict-after "update three set v = 'theirs'" '("v" . "mine"))] [again (keep-mine x)])
        (check-equal? (change-id (conflict-change x)) (change-id again))
        (run! s "update three set v = 'later still'")
        (check-equal? '(changed) (kind (save! s again)))
        (check-equal? 'saved (kind (save! s (keep-mine (car (conflicts-found (save! s again)))))))
        (check-equal? '(("mine")) (rows s "select v from three")))
      (check-equal? #f (keep-mine (conflict-after "update three set v = 'mine'" '("v" . "mine"))))
      (check-equal? #f (keep-mine (conflict-after "delete from three" '("v" . "mine"))))
      (check-equal? #f (keep-mine (conflict-after "delete from three")))
      (check-equal? 'saved (kind (save! s (keep-mine (conflict-after "update three set v = 'theirs'")))))
      (check-equal? '() (rows s "select * from three")))))

(test "a row read again is held against a waiting change in the same way"
  (on-both
    (lambda (s)
      (run! s "insert into three values (1, 'a')")
      (let ([c (edit s (seen s "three" 1) '("v" . "x"))])
        (check-equal? #f (find-conflict c (seen s "three" 1)))
        (run! s "update three set v = 'b'")
        (check-equal? 'changed (conflict-reason (find-conflict c (seen s "three" 1))))
        (check-equal? 'gone (conflict-reason (find-conflict c #f)))
        (check-equal? #f (find-conflict (add s "three" '("id" . 1)) #f))))))

(test "changes are written in the order they were made"
  (on-both
    (lambda (s)
      (define (fresh!)
        (run! s "drop table if exists ord" "drop table if exists cust" "create table cust (id integer primary key, code text unique)" "create table ord (id integer primary key, c int references cust (id))"
          "insert into cust values (7, 'old'), (8, 'new')" "insert into ord values (1, 7)"))
      (define (point) (edit s (seen s "ord" 1) '("c" . 8)))
      (define (drop) (make-delete (seen s "cust" 7)))
      (define (take-code) (add s "cust" '("id" . 9) '("code" . "old")))
      (define (try . changes) (let ([answer (apply save! s changes)]) (fresh!) (kind answer)))
      (fresh!)
      (check-equal? '(saved other) (let* ([a (try (point) (drop))] [b (try (drop) (point))]) (list a b)))
      (check-equal? '(other saved) (let* ([a (try (take-code) (point) (drop))] [b (try (point) (drop) (take-code))]) (list a b)))
      (check-equal? 'saved (try (point) (drop) (add s "cust" '("id" . 7) '("code" . "old"))))
      (check-equal? 'alone (try (edit s (seen s "cust" 7) '("code" . "new")) (take-code)))
      (let* ([bad (drop)] [answer (save! s (add s "cust" '("id" . 9) '("code" . "x")) bad)])
        (check (eq? bad (refusal-change answer)))
        (check-equal? (choose s "23503" 1811) (let ([code (failure-code (refusal-failure answer))]) (if (postgres? s) code (if (= code 787) 1811 code))))
        (check-equal? (table s '(7 "old") '(8 "new")) (rows s "select * from cust order by id"))))))

(test "a new row's id is passed on to those that refer to it, and nothing is kept when a later one is refused"
  (run! pg "create table customer (id int generated always as identity primary key, name text not null)"
    "create table purchase (id int generated always as identity primary key, customer int not null references customer, first bool default true)"
    "create table line (purchase int references purchase on delete cascade, line int, n int check (n > 0), primary key (purchase, line))")
  (run! lite "create table customer (id integer primary key, name text not null)" "create table purchase (id integer primary key, customer int not null references customer, first default true)"
    "create table line (purchase int references purchase on delete cascade, line int, n int check (n > 0), primary key (purchase, line)) without rowid")
  (on-both
    (lambda (s)
      (define (set-of n)
        (let* ([c (add s "customer" '("name" . "Tiago Vale"))] [p (add s "purchase" (cons "customer" (make-given c "id")))]
               [l (add s "line" (cons "purchase" (make-given p "id")) '("line" . 1) (cons "n" n))])
          (list c p l)))
      (let* ([changes (set-of 3)] [answer (apply save! s changes)])
        (check-equal? 'saved (kind answer))
        (check-equal? (table s '("Tiago Vale" 1 3)) (rows s "select c.name, l.line, l.n from customer c join purchase p on p.customer = c.id join line l on l.purchase = p.id"))
        (check-equal? (own s 1 1) (cdr (assq (change-id (caddr changes)) (saved-keys answer)))))
      (check-equal? 'other (kind (apply save! s (set-of 0))))
      (check-equal? (table s '(1 1 1)) (rows s "select (select count(*) from customer), (select count(*) from purchase), (select count(*) from line)"))
      (let ([changes (set-of 1)])
        (check-equal? (cons (cadr changes) 'needs-new-row) (changes-problem (list (cadr changes) (car changes))))
        (check-raises assertion-violation? (save! s (cadr changes) (car changes)))
        (check-equal? 'idle (link-transaction (link s)))))))

(test "SQLite: a row whose key may be NULL is known by its number"
  (run! lite "create table loose (code text primary key, v text)" "insert into loose values (null, 'a'), (null, 'b')")
  (check-equal? 'saved (kind (save! lite (edit lite (seen lite "loose" 2) '("v" . "x")) (add lite "loose" '("code" . "k")))))
  (check-equal? '((#f "a") (#f "x") ("k" #f)) (rows lite "select * from loose order by rowid")))

(test "a composite key that is edited is changed alone"
  (on-both
    (lambda (s)
      (run! s "create table pair (a int not null, b text not null, v text, w text, primary key (b, a))" "insert into pair values (1, 'x', 'one', ''), (1, 'y', 'two', ''), (2, 'x', 'three', '')")
      (let* ([row (seen s "pair" "x" 1)] [other (seen s "pair" "y" 1)] [c (edit s row '("a" . 5) '("b" . "q"))])
        (check-equal? 'alone (kind (save! s c (edit s other '("w" . "after")))))
        (let ([answer (save! s c)])
          (check-equal? 'saved (kind answer))
          (check-equal? (own s "q" 5) (cdr (assq (change-id c) (saved-keys answer)))))
        (check-equal? (table s '(1 "y" "two" "") '(5 "q" "one" "") '(2 "x" "three" "")) (rows s "select * from pair order by b = 'x', a"))))))

(test "PostgreSQL: a key set to its default is what the server gave it"
  (run! pg "create table numbered (id int generated by default as identity (start with 50) primary key, v text)" "insert into numbered values (1, 'a')")
  (let ([c (edit pg (seen pg "numbered" 1) '("id" . default) '("v" . "b"))])
    (check-equal? (list (cons (change-id c) '("50"))) (saved-keys (save! pg c)))
    (check-equal? '(("50" "b")) (rows pg "select * from numbered"))))

(test "a change to a row that an earlier one deletes is no list to save"
  (on-both
    (lambda (s)
      (let* ([row (seen s "pair" "x" 2)] [bad (edit s row '("v" . "x"))])
        (check-equal? (cons bad 'deleted) (changes-problem (list (make-delete row) bad)))
        (check-raises assertion-violation? (save! s (make-delete row) bad))))))

(test "a row that a cascade of an earlier change took is not written to, and keys that a cascade follows are changed alone"
  (on-both
    (lambda (s)
      (run! s "create table top (id integer primary key)" "create table under (top int not null references top on update cascade on delete cascade, n int not null, v text, primary key (top, n))"
        "insert into top values (1), (2)" "insert into under values (1, 1, 'mine'), (2, 1, 'another')")
      (check-equal? 'alone (kind (save! s (edit s (seen s "top" 1) '("id" . 9)) (edit s (seen s "under" 1 1) '("v" . "changed")))))
      (check-equal? 'moved (kind (save! s (make-delete (seen s "top" 1)) (edit s (seen s "under" 1 1) '("v" . "changed")))))
      (check-equal? (table s '(1 1 "mine") '(2 1 "another")) (rows s "select * from under order by top"))
      (check-equal? 'saved (kind (save! s (edit s (seen s "under" 2 1) '("v" . "changed")) (make-delete (seen s "top" 1))))))))

(define (agreeing changes answer)
  (map (lambda (c)
         (let ([a (find (lambda (a) (eq? (change-id c) (change-id (alteration-change a)))) (altered-found answer))])
           (if a (change-agreeing c a) c)))
    changes))

(define (alteration-parts a) (list (alteration-columns a) (alteration-stamps a) (alteration-restless a)))

(test "an order whose total and time a trigger sets is saved with two of its lines after one question"
  (run! pg "create table o (id int primary key, note text, total int, at timestamptz, day date)" "create table i (id int primary key, o int references o, price int)"
    "create function sum_o() returns trigger language plpgsql as $$begin update o set total = (select sum(price) from i where o = new.o) where id = new.o; return null; end$$"
    "create function stamp_o() returns trigger language plpgsql as $$begin new.at := clock_timestamp(); new.day := now(); return new; end$$"
    "create trigger s after update on i for each row execute function sum_o()" "create trigger t before update on o for each row execute function stamp_o()")
  (run! lite "create table o (id int primary key, note text, total int, at text, day date)" "create table i (id int primary key, o int references o, price int)"
    "create trigger s after update on i begin update o set total = (select sum(price) from i where o = new.o), at = datetime('now', 'localtime'), day = date('now') where id = new.o; end"
    "create trigger t after update of note on o begin update o set at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now') where id = new.id; end")
  (on-both
    (lambda (s)
      (run! s "insert into o values (1, '', 30, '2020-01-01 00:00:00', '2020-01-01')" "insert into i values (1, 1, 10), (2, 1, 20)")
      (let* ([changes (list (edit s (seen s "i" 1) '("price" . 15)) (edit s (seen s "i" 2) '("price" . 25)) (edit s (seen s "o" 1) '("note" . "x")))] [answer (apply save! s changes)])
        (check-equal? '(altered ("total" "at" "day")) (kind answer))
        (let ([a (car (altered-found answer))])
          (check-equal? '(("total" "at" "day") ("at" "day") ()) (alteration-parts a))
          (check-equal? (own s 30 40) (list (snapshot-value (alteration-before a) 2) (snapshot-value (alteration-now a) 2)))
          (check-equal? (map change-id (list-head changes 2)) (map change-id (alteration-by a))))
        (check-equal? (table s '("" 30)) (rows s "select note, total from o"))
        (check-equal? (list '("i" update 2) (list "o" 'update (if (postgres? s) 3 4))) (list-sort (lambda (a b) (string<? (car a) (car b))) (counted (outgrown-measured (altered-outgrown answer)))))
        (check-equal? 'saved (kind (apply save-agreed! s (outgrown-measured (altered-outgrown answer)) (agreeing changes answer))))
        (check-equal? (table s '("x" 40)) (rows s "select note, total from o"))
        ;; Before its lines the order is as it was seen, and is not asked of.
        (let ([line (edit s (seen s "i" 1) '("price" . 1))] [order (edit s (seen s "o" 1) '("note" . "y"))])
          (check-equal? 'outgrown (kind (save! s order line)))
          (check-equal? 'saved (kind (save-through! s order line))))
        ;; The total that a change shows is not the one the trigger leaves.
        (check-equal? (list (cons "total" (own s 99 45))) (kind (save-through! s (edit s (seen s "o" 1) '("total" . 99)) (edit s (seen s "i" 1) '("price" . 20)))))))))

(test "a time that names a row, that a change sets, or that is not of the save is no time of the save"
  (run! pg "create table stamped (id int primary key, v text, named timestamptz unique, ahead timestamptz, back timestamptz, n int, set_too timestamptz, plain timestamp)" "create table poke (id int primary key, v text)"
    "create function poke() returns trigger language plpgsql as $$begin update stamped set named = now(), ahead = now() + interval '1 day', back = now() - interval '1 minute', n = extract(epoch from now())::int, set_too = now(), plain = now() at time zone 'utc'; return null; end$$"
    "create trigger p after update on poke for each row execute function poke()")
  (run! lite "create table stamped (id integer primary key, v text, named text unique, ahead text, back text, n int, set_too text, plain text)" "create table poke (id integer primary key, v text)"
    "create trigger p after update on poke begin update stamped set named = datetime('now'), ahead = datetime('now', '+1 day'), back = datetime('now', '-1 minute'), n = unixepoch(), set_too = datetime('now'), plain = datetime('now'); end")
  (on-both
    (lambda (s)
      (run! s "insert into stamped (id, v) values (1, 'a')" "insert into poke values (1, 'a')")
      (let ([answer (save! s (edit s (seen s "poke" 1) '("v" . "b")) (edit s (seen s "stamped" 1) '("set_too" . "2020-01-01 00:00:00")))])
        (check-equal? '(("named" "ahead" "back" "n" "set_too" "plain") ("plain") ()) (alteration-parts (car (altered-found answer))))))))

(test "a row that is another at each save is named with its columns once it was agreed to twice in vain"
  (run! pg "create sequence restless" "create table odd (id int primary key, v text, r int, at timestamptz)"
    "create function odd() returns trigger language plpgsql as $$begin update odd set r = nextval('restless'), at = now(); return null; end$$" "create trigger o after insert on poke for each row execute function odd()")
  (run! lite "create table odd (id integer primary key, v text, r int, at text)" "create trigger o after insert on poke begin update odd set r = random(), at = datetime('now'); end")
  (on-both
    (lambda (s)
      (run! s "insert into odd values (1, 'a', 0, null)")
      (let* ([changes (list (add s "poke" '("id" . 7)) (edit s (seen s "odd" 1) '("v" . "b")))] [first (apply save! s changes)] [second (apply save! s (agreeing changes first))] [third (apply save! s (agreeing changes second))])
        (check-equal? '((("r" "at") ("at") ()) (("r" "at") ("at") ()) (("r" "at") ("at") ("r"))) (map (lambda (a) (alteration-parts (car (altered-found a)))) (list first second third)))
        (check-equal? '(("a")) (rows s "select v from odd"))))))

(define (make-list! s)
  (if (postgres? s)
      (run! s "create table song (list int, pos int, title text, primary key (list, pos))"
        "create function make_room() returns trigger language plpgsql as $$begin update song set pos = pos + 1001 where list = new.list and pos >= new.pos; update song set pos = pos - 1000 where list = new.list and pos > 1000; return new; end$$"
        "create function close_gap() returns trigger language plpgsql as $$begin update song set pos = pos + 1000 where list = old.list and pos > old.pos; update song set pos = pos - 1001 where list = old.list and pos > 1000; return null; end$$"
        "create trigger r before insert on song for each row execute function make_room()" "create trigger g after delete on song for each row execute function close_gap()")
      (run! s "create table song (list int not null, pos int not null, title text, primary key (list, pos))"
        "create trigger r before insert on song begin update song set pos = pos + 1001 where list = new.list and pos >= new.pos; update song set pos = pos - 1000 where list = new.list and pos > 1000; end"
        "create trigger g after delete on song begin update song set pos = pos + 1000 where list = old.list and pos > old.pos; update song set pos = pos - 1001 where list = old.list and pos > 1000; end")))

;; The trigger moves the rows after one that goes, so they go from the last.
(define (fill-list! s)
  (run! s "delete from song where pos = 5" "delete from song where pos = 4" "delete from song where pos = 3" "delete from song where pos = 2" "delete from song where pos = 1" "insert into song values (1, 1, 'one')" "insert into song values (1, 2, 'two')" "insert into song values (1, 3, 'three')" "insert into song values (1, 4, 'four')"))

(define (titles s) (map car (rows s "select title from song order by pos")))

(test "a list that a trigger keeps in order: what is written is never the row that has another's place then"
  (on-both
    (lambda (s)
      (make-list! s)
      (fill-list! s)
      (for-each
        (lambda (make)
          (let ([answer (save! s (add s "song" '("list" . 1) '("pos" . 2) '("title" . "NEW")) (make (seen s "song" 1 3)))])
            (check-equal? '(altered ("title")) (kind answer))
            (check-equal? '("three" "two") (let ([a (car (altered-found answer))]) (map (lambda (row) (snapshot-value row 2)) (list (alteration-before a) (alteration-now a)))))
            (check-equal? '("one" "two" "three" "four") (titles s))))
        (list (lambda (row) (edit s row '("title" . "THREE"))) make-delete))
      ;; The other way round they are what was meant, and both are written
      ;; once the rows the trigger moves are agreed to.
      (let ([changes (list (make-delete (seen s "song" 1 3)) (add s "song" '("list" . 1) '("pos" . 2) '("title" . "NEW")))])
        (check-equal? 'outgrown (kind (apply save! s changes)))
        (check-equal? '("one" "two" "three" "four") (titles s))
        (check-equal? 'saved (kind (apply save-through! s changes))))
      (check-equal? '("one" "NEW" "two" "four") (titles s)))))

(test "a column set to its default does not hide that another row stands under the key"
  (run! pg "create table numbered_by (id int primary key, n int default 5, at timestamptz default now(), body text default 'x')")
  (run! lite "create table numbered_by (id integer primary key, n int default 5, at text default current_timestamp, body text default 'x')")
  (on-both
    (lambda (s)
      (fill-list! s)
      (let ([row (seen s "song" 1 3)])
        (check-equal? '(altered ("title")) (kind (save! s (edit s row '("title" . default)) (add s "song" '("list" . 1) '("pos" . 2) '("title" . "NEW")) (make-delete row))))
        (check-equal? '("one" "two" "three" "four") (titles s))
        (check-equal? 'saved (kind (save-through! s (edit s row '("title" . default)) (make-delete row))))
        (check-equal? '("one" "two" "four") (titles s)))
      (run! s (string-append "insert into numbered_by values (1, 1, null, '" (make-string 3000 #\y) "')"))
      (let ([row (seen s "numbered_by" 1)])
        (check-equal? 'saved (kind (save! s (edit s row '("n" . default) '("at" . default) '("body" . default)) (make-delete row))))))))

(test "PostgreSQL: a key that a trigger stores otherwise than typed is not taken as typed"
  (run! pg "create table page (slug text primary key, title text)" "insert into page values ('about', 'theirs'), ('about-us', 'mine')"
    "create function other_slug() returns trigger language plpgsql as $$begin while exists (select from page where slug = new.slug and slug <> old.slug) loop new.slug := new.slug || '-2'; end loop; return new; end$$"
    "create trigger u before update on page for each row execute function other_slug()")
  (let* ([row (seen pg "page" "about-us")] [move (edit pg row '("slug" . "about"))])
    ;; Nothing would tell which row is under the key once the trigger ran.
    (check-equal? 'alone (kind (save! pg move (edit pg row '("title" . "MINE")))))
    (check-equal? '(("slug" "about" "about-2")) (kind (save! pg move)))
    (check-equal? '(("about" "theirs") ("about-us" "mine")) (rows pg "select * from page order by slug"))
    (let ([agreed (change-accepting move "slug" "about-2")])
      (check-equal? (list (cons (change-id move) '("about-2"))) (saved-keys (save! pg agreed))))))

(test "a value that a new row passes on is what the row holds, not what it held before its triggers"
  (run! pg "create table invoice (id int generated always as identity (start with 7) primary key, number text unique)" "create table payment (id int generated always as identity primary key, invoice text)"
    "create function number_it() returns trigger language plpgsql as $$begin update invoice set number = 'INV-' || new.id where id = new.id; return null; end$$" "create trigger n after insert on invoice for each row execute function number_it()")
  (run! lite "create table invoice (id integer primary key, number text unique)" "create table payment (id integer primary key, invoice text)"
    "create trigger n after insert on invoice begin update invoice set number = 'INV-' || new.id where id = new.id; end")
  (on-both
    (lambda (s)
      (let* ([i (add s "invoice")] [payment (add s "payment" (cons "invoice" (make-given i "number")))])
        (check-equal? 'alone (kind (save! s i payment)))
        (check-equal? (table s '(0)) (rows s "select count(*) from invoice"))
        ;; By itself it is read whole once its triggers have run.
        (let* ([answer (save-through! s i)] [number (cdr (assoc "number" (cdr (assv (change-id i) (saved-added answer)))))])
          (check-equal? (list (list number)) (rows s "select number from invoice"))
          (check-equal? (list (list (string-append "INV-" (format "~a" (car (car (rows s "select id from invoice"))))))) (rows s "select number from invoice")))))))

(test "a dozen altered rows are one question, and what fails after them does not hide them"
  (on-both
    (lambda (s)
      (run! s "delete from i" "delete from o" "create table flat (id integer primary key check (id < 100))")
      (for-each (lambda (n) (run! s (format "insert into o (id, note, total) values (~a, '', 1)" n) (format "insert into i values (~a, ~a, 1)" n n))) (iota 12))
      (let* ([changes (append (map (lambda (n) (edit s (seen s "i" (+ n (if (postgres? s) 0 1))) '("price" . 2))) (iota 12)) (map (lambda (n) (edit s (seen s "o" (+ n (if (postgres? s) 0 1))) '("note" . "x"))) (iota 12)))]
             [answer (apply save! s (append changes (list (add s "flat" '("id" . 100)))))])
        (check-equal? 12 (length (altered-found answer)))
        (check-equal? 'other (kind (apply save! s (append (agreeing changes answer) (list (add s "flat" '("id" . 100)))))))
        ;; A failure leaves no numbers to ask of.
        (check-equal? 'saved (kind (apply save-through! s (agreeing changes answer))))
        (check-equal? (table s '(12)) (rows s "select count(*) from o where note = 'x' and total = 2"))))))

(test "a value that a trigger stores otherwise is shown both ways, and saved once that is agreed to"
  (run! pg "create table loud (id integer primary key, v text)"
    "create function louder() returns trigger language plpgsql as $$begin new.v := upper(new.v) || '!'; return new; end$$"
    "create trigger b before insert or update on loud for each row execute function louder()")
  (run! lite "create table loud (id integer primary key, v text)" "create trigger a after insert on loud begin update loud set v = upper(new.v) || '!' where id = new.id; end"
    "create trigger b after update on loud when new.v not like '%!' begin update loud set v = upper(new.v) || '!' where id = new.id; end")
  (on-both
    (lambda (s)
      (let ([c (add s "loud" '("id" . 1) '("v" . "a"))])
        (check-equal? '(("v" "a" "A!")) (kind (save-through! s c)))
        (check-equal? '() (rows s "select * from loud"))
        (check-equal? 'saved (kind (save-through! s (change-accepting c "v" "A!"))))
        (check-equal? '(("A!")) (rows s "select v from loud"))
        (check-equal? "b" (change-expected (change-with-wanted (change-accepting c "v" "A!") '(("v" . "b"))) "v"))))))

(test "a trigger that swallows a statement, or puts the row back, has it all undone"
  (run! pg "create table stubborn (id integer primary key, v text)" "create function veto() returns trigger language plpgsql as $$begin return null; end$$"
    "create function back() returns trigger language plpgsql as $$begin insert into stubborn values (old.id, old.v); return null; end$$"
    "insert into stubborn values (1, 'a')" "create trigger v before update or insert on stubborn for each row when (new.v = 'veto') execute function veto()" "create trigger back after delete on stubborn for each row execute function back()")
  (run! lite "create table stubborn (id integer primary key, v text)" "insert into stubborn values (1, 'a')"
    "create trigger v before update on stubborn when new.v = 'veto' begin select raise(ignore); end" "create trigger w before insert on stubborn when new.v = 'veto' begin select raise(ignore); end"
    "create trigger back after delete on stubborn begin insert into stubborn values (old.id, old.v); end")
  (on-both
    (lambda (s)
      (run! s "create table bystander (id integer primary key)")
      (for-each
        (lambda (c)
          (check-equal? 'rows (kind (save! s (add s "bystander" '("id" . 1)) c)))
          (check-equal? '() (rows s "select * from bystander")))
        (list (edit s (seen s "stubborn" 1) '("v" . "veto")) (add s "stubborn" '("id" . 2) '("v" . "veto")) (make-delete (seen s "stubborn" 1)))))))

(test "what waits for the end of the transaction refuses all of it"
  (run! pg "create table late (id integer primary key, other int references late deferrable initially deferred)")
  (run! lite "create table late (id integer primary key, other int references late deferrable initially deferred)")
  (on-both
    (lambda (s)
      (check-equal? 'saved (kind (save! s (add s "late" '("id" . 1) '("other" . 2)) (add s "late" '("id" . 2)))))
      (let ([answer (save! s (add s "late" '("id" . 3) '("other" . 9)))])
        (check-equal? '(other #f) (list (kind answer) (refusal-change answer))))
      (check-equal? 'idle (link-transaction (link s)))
      (check-equal? (table s '(2)) (rows s "select count(*) from late")))))

(test "PostgreSQL: what a trigger writes only at the end of the transaction is seen before it is committed"
  (run! pg "create table slow_to_tell (id int primary key, v text)" "insert into slow_to_tell values (1, 'a')"
    "create function tell() returns trigger language plpgsql as $$begin if new.v <> 'told' then update slow_to_tell set v = 'told' where id = new.id; end if; return null; end$$"
    "create constraint trigger t after update on slow_to_tell deferrable initially deferred for each row execute function tell()")
  (check-equal? '(("v" "b" "told")) (kind (save-through! pg (edit pg (seen pg "slow_to_tell" 1) '("v" . "b")))))
  (check-equal? '(("a")) (rows pg "select v from slow_to_tell")))

(test "SQLite: a conflict rule of the schema neither deletes another row nor writes a default for NULL"
  (run! lite "create table rep (id integer primary key, code text unique on conflict replace, n text not null on conflict replace default 'dflt')" "insert into rep values (1, 'a', 'n'), (2, 'b', 'n')")
  (for-each (lambda (c) (check-equal? 'other (kind (save! lite c))))
    (list (edit lite (seen lite "rep" 2) '("code" . "a")) (edit lite (seen lite "rep" 2) '("n" . #f)) (add lite "rep" '("code" . "a") '("n" . "x"))))
  (check-equal? '((1 "a" "n") (2 "b" "n")) (rows lite "select * from rep order by id")))

(define (edit-a-of s)
  (run! s "drop table if exists shape" "create table shape (id integer primary key, a text, b text)" "insert into shape values (1, 'a', 'b')")
  (edit s (seen s "shape" 1) '("a" . "x")))

(test "a table whose columns, types or key changed since it was read is a conflict, settled where the change still fits"
  (on-both
    (lambda (s)
      (define (after sql make)
        (run! s "drop table if exists shape" "create table shape (id integer primary key, a text, b text)" "insert into shape values (1, 'a', 'b')")
        (let ([c (make)]) (run! s sql) (let ([answer (save! s c)]) (check-equal? (list sql '(definition)) (list sql (kind answer))) (car (conflicts-found answer)))))
      (define (edit-a) (edit s (seen s "shape" 1) '("a" . "x")))
      (define (row) (rows s "select * from shape order by id"))
      (check-equal? 'saved (kind (save! s (keep-mine (after "alter table shape add column c text default 'c'" edit-a)))))
      (check-equal? (table s '(1 "x" "b" "c")) (row))
      (check-equal? 'saved (kind (save! s (keep-mine (after "alter table shape add column c text default 'c'" (lambda () (add s "shape" '("id" . 2))))))))
      (check-equal? (table s '(1 "a" "b" "c") '(2 #f #f "c")) (row))
      (check-raises failure? (keep-mine (after "alter table shape rename column a to z" edit-a)))
      (check-equal? 'saved (kind (save! s (keep-mine (after "alter table shape rename column b to z" (lambda () (make-delete (seen s "shape" 1))))))))
      (let ([c (edit-a-of s)]) (run! s "drop table shape") (check-equal? 'missing (kind (save! s c)))))))

(test "two columns that changed names are not taken for each other"
  (on-both
    (lambda (s)
      (let ([c (edit-a-of s)])
        (run! s "update shape set b = 'a'" "alter table shape rename column a to c" "alter table shape rename column b to a" "alter table shape rename column c to b")
        (check-equal? '(definition) (kind (save! s c)))))))

(test "a lock that another holds is told, and nothing is written"
  (on-both
    (lambda (s)
      (run! s "delete from three" "insert into three values (1, 'a'), (2, 'b')")
      (let ([a (edit s (seen s "three" 2) '("v" . "x"))] [b (edit s (seen s "three" 1) '("v" . "x"))])
        (run! s (choose s "begin" "begin immediate") "update three set v = 'held' where id = 1")
        (let ([answer (save! s a b)])
          (check-equal? 'locked (kind answer))
          (check-equal? (choose s b #f) (locked-change answer)))
        (run! s "rollback")
        (check-equal? (table s '(1 "a") '(2 "b")) (rows s "select * from three order by id"))))))

(test "PostgreSQL: another transaction that adds a row referring to this one does not hold up an edit"
  (run! pg "begin" "insert into ord values (77, 8)")
  (let ([c (edit pg (take-snapshot (read-row (link pg) (make-selection (relation pg "cust")) '("8")) 0) '("code" . #f))])
    ;; A unique column may be referred to, so changing it waits; id 8's name would not.
    (run! pg "rollback" "alter table cust add column name text" "begin" "insert into ord values (77, 8)")
    (check-equal? 'saved (kind (save! pg (edit pg (seen pg "cust" 8) '("name" . "x")))))
    (run! pg "rollback")))

(test "SQLite: a reader that keeps a commit from ending leaves nothing half done"
  (let ([c (edit lite (seen lite "three" 1) '("v" . "x"))])
    (run! lite "begin" "select * from three")
    (check-equal? 'locked (kind (save! lite c)))
    (check-equal? '(#f) (list (car (database-test/both:tickets))))
    (run! lite "commit")
    (check-equal? '((1 "a") (2 "b")) (rows lite "select * from three order by id"))
    (check-equal? 'saved (kind (save! lite c)))))

(test "a trigger on the table does not make a long save ask more of each row"
  (run! pg "create table logged (id int primary key, v int)" "create table log (n int)" "create function log_it() returns trigger language plpgsql as $$begin insert into log values (1); return null; end$$"
    "create trigger l after update on logged for each row execute function log_it()" "insert into logged select g, 0 from generate_series(1, 60) g")
  (run! lite "create table logged (id integer primary key, v int)" "create table log (n int)" "create trigger l after update on logged begin insert into log values (1); end"
    "with recursive g(i) as (select 1 union all select i + 1 from g where i < 60) insert into logged select i, 0 from g")
  (on-both
    (lambda (s)
      (define (statements n)
        (let* ([sent 0] [changes (map (lambda (i) (edit s (seen s "logged" (+ i 1)) '("v" . 1))) (iota n))]
               [measured (outgrown-measured (apply save! s changes))]
               [link (database-test/wrapped:link-around s (lambda (h sql run) (set! sent (+ sent 1)) (run)))])
          (check-equal? 'saved (kind (save-changes link changes (lambda (t) (void)) measured)))
          (link-close! link)
          sent))
      (let* ([one (statements 1)] [ten (statements 10)])
        (run! s "update logged set v = 0")
        (check-equal? (* 30 (/ (- ten one) 9)) (- (statements 40) ten))))))

(test "SQLite: a conflict rule that the table was given since a change was made is a conflict"
  (define (make! rule)
    (run! lite "drop table if exists ruled_since" (string-append "create table ruled_since (id integer primary key, code text unique" rule ")") "insert into ruled_since values (1, 'a'), (2, 'b')"))
  (make! "")
  (let ([changes (list (edit lite (seen lite "ruled_since" 2) '("code" . "a")) (add lite "ruled_since" '("code" . "a")))])
    (make! " on conflict replace")
    (for-each
      (lambda (c)
        (let ([answer (save! lite c)])
          (check-equal? '(definition) (kind answer))
          (check-equal? 'other (kind (save! lite (keep-mine (car (conflicts-found answer))))))))
      changes)
    (check-equal? '((1 "a") (2 "b")) (rows lite "select * from ruled_since order by id"))))
