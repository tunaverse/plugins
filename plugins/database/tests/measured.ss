#!tuna
(import (tuna) (test) (database driver) (database catalogue) (database changes) (database writing) (database measured)
        (database-test server) (database-test both))

(define sides (list (database-test/both:make-side! 'postgres "measured") (database-test/both:make-side! 'sqlite "measured")))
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

(define (from first last) (map (lambda (i) (+ first i)) (iota (+ 1 (- last first)))))

(define (refused-alone? answer)
  (and (refusal? answer) (eq? 'alone (kind answer))))

(define (through s changes)
  (let ([answer (apply save! s changes)])
    (if (saved? answer) answer (apply save-agreed! s (measured answer) (database-test/both:shown s changes)))))

(define (on-both proc) (for-each proc sides))
(define (own s value) (database-test/both:own s value))
(define (table s . values) (map (lambda (row) (map (lambda (v) (own s v)) row)) values))
(define (one s sql) (car (car (rows s sql))))

(define (of-table name tallies)
  (map cdr (filter (lambda (t) (string=? name (car t))) (counted tallies))))

(define (measured answer)
  (cond
    [(outgrown? answer) (outgrown-measured answer)]
    [(and (altered? answer) (altered-outgrown answer)) (outgrown-measured (altered-outgrown answer))]
    [(and (differences? answer) (differences-outgrown answer)) (outgrown-measured (differences-outgrown answer))]
    [else '()]))

(define (list-of-songs! s)
  ;; Without a rowid SQLite's rows are known by their keys, as PostgreSQL's.
  (run! s "drop table if exists comment" "drop table if exists song" (string-append "create table song (pos int primary key, title text)" (if (postgres? s) "" " without rowid"))
    "create table comment (id integer primary key, song int references song on delete cascade on update cascade, n int)")
  (if (postgres? s)
      (run! s "create or replace function make_room() returns trigger language plpgsql as $$begin update song set pos = pos + 1001 where pos >= new.pos; update song set pos = pos - 1000 where pos > 1000; return new; end$$"
        "create trigger r before insert on song for each row execute function make_room()")
      (run! s "create trigger r before insert on song begin update song set pos = pos + 1001 where pos >= new.pos; update song set pos = pos - 1000 where pos > 1000; end")))

(test "a row that takes another's key in the save and looks like it does not take that one's rows unshown"
  (on-both
    (lambda (s)
      (list-of-songs! s)
      (run! s "insert into song values (1, 'one')" "insert into song values (2, 'Intro')" "insert into song values (3, 'Intro')")
      (for-each (lambda (n) (run! s (format "insert into comment values (~a, 2, 0)" n))) (from 1 20))
      (let* ([changes (list (add s "song" '("pos" . 2) '("title" . "NEW")) (make-delete (seen s "song" 3)))]
             [answer (apply save! s changes)])
        (check (refused-alone? answer))
        (check-equal? (own s 20) (one s "select count(*) from comment"))))))

(test "rows that exchange their keys do not take each other's rows unshown"
  (on-both
    (lambda (s)
      (run! s "drop table if exists part" "drop table if exists line" "drop table if exists purchase"
        "create table purchase (id int primary key)" (string-append "create table line (purchase int references purchase on update cascade, n int, primary key (purchase, n))" (if (postgres? s) "" " without rowid"))
        "create table part (id integer primary key, purchase int, n int, foreign key (purchase, n) references line on delete cascade on update cascade)"
        "insert into purchase values (1), (2)" "insert into line values (1, 1), (2, 1)")
      (for-each (lambda (n) (run! s (format "insert into part values (~a, 2, 1)" n))) (from 1 20))
      (let ([answer (save! s (edit s (seen s "purchase" 1) '("id" . 9)) (edit s (seen s "purchase" 2) '("id" . 1)) (make-delete (seen s "line" 1 1)))])
        (check (not (saved? answer)))
        (check-equal? (own s 20) (one s "select count(*) from part"))))))

(test "rows that a trigger moves to a row about to be deleted are not taken with it unshown"
  (on-both
    (lambda (s)
      (run! s "drop table if exists product" "drop table if exists category" "create table category (id int primary key, archived int)"
        "create table product (id integer primary key, category int references category on delete cascade)"
        "insert into category values (1, 0), (2, 0)")
      (for-each (lambda (n) (run! s (format "insert into product values (~a, ~a)" n (if (<= n 3) 1 2)))) (from 1 20))
      (if (postgres? s)
          (run! s "create or replace function archive() returns trigger language plpgsql as $$begin update product set category = 1 where category = new.id; return null; end$$"
            "create trigger a after update on category for each row when (new.archived = 1) execute function archive()")
          (run! s "create trigger a after update on category when new.archived = 1 begin update product set category = 1 where category = new.id; end"))
      (let* ([changes (list (edit s (seen s "category" 2) '("archived" . 1)) (make-delete (seen s "category" 1)))]
             [answer (through s changes)])
        (check (refused-alone? answer))
        (check-equal? (own s 20) (one s "select count(*) from product"))))))

(test "rows added after the count that a deletion sets to NULL or a key change rekeys are measured, steps down"
  (on-both
    (lambda (s)
      (run! s "drop table if exists memo" "drop table if exists bill" "drop table if exists client" "create table client (id int primary key)"
        "create table bill (id int primary key, client int references client on delete cascade)"
        "create table memo (id integer primary key, bill int references bill on delete set null)"
        "insert into client values (1)" "insert into bill values (1, 1)" "insert into memo values (1, 1)")
      (let* ([changes (database-test/both:shown s (list (make-delete (seen s "client" 1))))])
        (for-each (lambda (n) (run! s (format "insert into memo values (~a, 1)" n))) (from 2 21))
        (let ([answer (apply save! s changes)])
          (check-equal? '((update 21)) (of-table "memo" (measured answer)))
          (check-equal? (own s 0) (one s "select count(*) from memo where bill is null")))))))

(define (renumbered! s)
  (run! s "drop table if exists remark" "drop table if exists item" (string-append "create table item (pos int primary key, title text)" (if (postgres? s) "" " without rowid"))
    "create table remark (id integer primary key, item int references item on delete cascade on update cascade)")
  (if (postgres? s)
      (run! s "create or replace function after_move() returns trigger language plpgsql as $$begin if pg_trigger_depth() = 1 then update item set pos = pos - 1 where pos <= new.pos and pos > old.pos and title <> new.title; end if; return null; end$$"
        "create trigger m after update of pos on item for each row execute function after_move()")
      (run! s "create trigger m after update of pos on item begin update item set pos = pos - 1 where pos <= new.pos and pos > old.pos and title <> new.title; end")))

(test "a change that sets a key of a table with triggers is saved alone"
  (on-both
    (lambda (s)
      (renumbered! s)
      (run! s "insert into item values (1, 'a')" "insert into item values (5, 'b')")
      (let* ([move (edit s (seen s "item" 1) '("pos" . 3))] [other (edit s (seen s "item" 5) '("title" . "c"))]
             [answer (save! s move other)])
        (check-equal? 'alone (kind answer))
        (check (eq? (change-id move) (change-id (refusal-change answer))))
        (check-equal? (own s 1) (one s "select pos from item where title = 'a'"))
        (check-equal? 'saved (kind (save-through! s move)))
        (check-equal? (own s 3) (one s "select pos from item where title = 'a'"))))))

(test "a row saved alone that a trigger moves from its key is written, and its place is said not to be known"
  (run! pg "create table stamped_id (id int primary key, v text)" "insert into stamped_id values (1, 'a')"
    "create function far() returns trigger language plpgsql as $$begin if pg_trigger_depth() = 1 then update stamped_id set id = id + 100 where id = new.id; end if; return null; end$$"
    "create trigger f after update on stamped_id for each row execute function far()")
  (run! lite "create table stamped_id (id integer primary key, v text)" "insert into stamped_id values (1, 'a')"
    "create trigger f after update on stamped_id begin update stamped_id set id = id + 100 where id = new.id; end")
  (on-both
    (lambda (s)
      (let* ([c (edit s (seen s "stamped_id" 1) '("id" . 2))] [answer (save-through! s c)])
        (check-equal? 'saved (kind answer))
        (check-equal? (list (change-id c)) (saved-unplaced answer))
        (check-equal? (own s 102) (one s "select id from stamped_id"))))))

(test "a new row whose value is passed on is saved first where a trigger names that value or runs after it"
  (on-both
    (lambda (s)
      (list-of-songs! s)
      (run! s "drop table if exists play" "create table play (id integer primary key, pos int)")
      (let* ([first (add s "song" '("pos" . 1) '("title" . "first"))] [second (add s "song" '("pos" . 1) '("title" . "second"))]
             [play (add s "play" (cons "pos" (make-given first "pos")))])
        ;; A trigger that runs before the row and names pos moves the rows
        ;; already there.
        (check-equal? 'alone (kind (save! s first second play)))
        (check-equal? (own s 0) (one s "select count(*) from song"))
        (check-equal? 'saved (kind (save-through! s first))))))
  (run! pg "create table stamped_order (id int generated always as identity primary key, at timestamptz)" "create table order_line (id int generated always as identity primary key, purchase int)"
    "create function stamp_order() returns trigger language plpgsql as $$begin new.at := now(); return new; end$$" "create trigger s before insert on stamped_order for each row execute function stamp_order()")
  (let ([o (add pg "stamped_order")])
    (check-equal? 'saved (kind (save! pg o (add pg "order_line" (cons "purchase" (make-given o "id"))))))))

(test "a deferred constraint trigger keeps a passed value from being read before it runs"
  (run! pg "create table numbered (id int generated always as identity primary key, number int)" "create table paid (id int generated always as identity primary key, number int)"
    "create function give_number() returns trigger language plpgsql as $$begin update numbered set number = 100 + id where id = new.id; return null; end$$"
    "create constraint trigger n after insert on numbered deferrable initially deferred for each row execute function give_number()")
  (let ([n (add pg "numbered")])
    (check-equal? 'alone (kind (save! pg n (add pg "paid" (cons "number" (make-given n "number"))))))
    (let ([answer (save-through! pg n)])
      (check-equal? (one pg "select (id + 100)::text from numbered") (cdr (assoc "number" (cdr (assv (change-id n) (saved-added answer)))))))))

(test "what a save writes to a virtual table is not counted, and its index is named"
  (run! lite "create table page (id integer primary key, body text)" "create virtual table page_index using fts5(body, content='page', content_rowid='id')"
    "create trigger i after insert on page begin insert into page_index (rowid, body) values (new.id, new.body); end")
  (let ([answer (save! lite (add lite "page" '("body" . "words")))])
    (check-equal? 'saved (kind answer))
    (check-equal? '("page_index") (saved-indexes answer))))

(test "PostgreSQL: a table that a trigger empties or a foreign table that it writes cannot be measured, and nothing is written"
  (run! pg "create table kept (id int primary key)" "create table emptied (n int)" "insert into emptied values (1), (2)"
    "create function empty_it() returns trigger language plpgsql as $$begin truncate emptied; return null; end$$" "create trigger t after insert on kept for each row execute function empty_it()"
    "create extension postgres_fdw"
    (format "create server itself foreign data wrapper postgres_fdw options (host '~a', dbname 'measured', port '5432')" database-test/server:folder)
    "create user mapping for current_user server itself options (user 'tester')"
    "create table far_target (n int)" "create foreign table far (n int) server itself options (table_name 'far_target')"
    "create table sent (id int primary key)" "create function send_it() returns trigger language plpgsql as $$begin insert into far values (new.id); return null; end$$"
    "create trigger f after insert on sent for each row execute function send_it()")
  (for-each
    (lambda (name words)
      (let ([answer (save! pg (add pg name '("id" . 1)))])
        (check-equal? 'unmeasured (kind answer))
        (check-equal? words (failure-message (refusal-failure answer)))))
    '("kept" "sent")
    (list "The save emptied, altered or dropped emptied, whose rows are then not counted"
          "The save writes to far, a table on another server, whose rows are not counted"))
  (check-equal? '(("2" "0" "0")) (rows pg "select (select count(*) from emptied), (select count(*) from kept), (select count(*) from far_target)")))


(test "keys that are exchanged by hand are changed alone, so that no deletion takes the other row"
  (on-both
    (lambda (s)
      (run! s "drop table if exists part" "drop table if exists line" "drop table if exists purchase"
        "create table purchase (id int primary key)" (string-append "create table line (purchase int references purchase on update cascade on delete cascade, n int, primary key (purchase, n))" (if (postgres? s) "" " without rowid"))
        "create table part (id integer primary key, purchase int, n int, what text, foreign key (purchase, n) references line on delete cascade on update cascade)"
        "insert into purchase values (1), (2)" "insert into line values (1, 1), (2, 1)" "insert into part values (1, 1, 1, 'one'), (2, 2, 1, 'two')")
      (for-each
        (lambda (changes)
          (check (refused-alone? (apply save! s changes)))
          (check-equal? (table s '(1 "one") '(2 "two")) (rows s "select purchase, what from part order by id")))
        (list
          (list (edit s (seen s "purchase" 1) '("id" . 9)) (edit s (seen s "purchase" 2) '("id" . 1)) (make-delete (seen s "line" 1 1)))
          (list (make-delete (seen s "purchase" 1)) (edit s (seen s "purchase" 2) '("id" . 1)) (make-delete (seen s "line" 1 1))))))))

(test "a row that looks as it was after the save has written it is not written to without its own save"
  (on-both
    (lambda (s)
      (list-of-songs! s)
      (run! s "insert into song values (1, 'Intro')" "insert into song values (2, 'Intro')" "insert into song values (3, 'Intro')"
        "insert into comment values (1, 2, 0)" "insert into comment values (2, 3, 0)")
      (let ([changes (list (add s "song" '("pos" . 2) '("title" . "NEW")) (make-delete (seen s "song" 3)))])
        ;; Numbers agreed to say nothing of which row is which.
        (check (refused-alone? (through s changes)))
        (check-equal? (table s '(1 2) '(2 3)) (rows s "select id, song from comment order by id"))))))

(test "a deletion does not take rows that the save wrote or added without its own save"
  (on-both
    (lambda (s)
      (for-each
        (lambda (body)
          (run! s "drop table if exists product" "drop table if exists category" "create table category (id int primary key, archived int)"
            "create table product (id integer primary key, category int references category on delete cascade)"
            "insert into category values (1, 0), (2, 0)" "insert into product values (1, 1), (2, 2)")
          (if (postgres? s)
              (run! s (format "create or replace function archive() returns trigger language plpgsql as $$begin ~a; return null; end$$" body)
                "create trigger a after update on category for each row when (new.archived = 1) execute function archive()")
              (run! s (format "create trigger a after update on category when new.archived = 1 begin ~a; end" body)))
          (let ([changes (list (edit s (seen s "category" 2) '("archived" . 1)) (make-delete (seen s "category" 1)))])
            (check (refused-alone? (through s changes)))
            (check-equal? (table s '(2)) (rows s "select count(*) from category"))))
        '("update product set category = 1 where category = new.id" "insert into product values (9, 1)")))))

(test "where what a deletion takes cannot be followed to the end, it is saved alone"
  (on-both
    (lambda (s)
      (run! s "drop table if exists tree" "drop table if exists other" "create table tree (id integer primary key, up int references tree on delete cascade)" "create table other (id integer primary key, v text)" "insert into other values (1, 'a')"
        "with recursive g(i) as (select 1 union all select i + 1 from g where i < 15) insert into tree select i, nullif(i - 1, 0) from g")
      (let ([changes (list (edit s (seen s "other" 1) '("v" . "b")) (make-delete (seen s "tree" 1)))])
        (check (refused-alone? (through s changes)))))))

(test "a column of any key is changed alone, trigger or none"
  (on-both
    (lambda (s)
      (run! s "drop table if exists coded" "create table coded (id int primary key, code text unique, v text)" "insert into coded values (1, 'a', ''), (2, 'b', '')")
      (check (refused-alone? (save! s (edit s (seen s "coded" 1) '("code" . "c")) (edit s (seen s "coded" 2) '("v" . "x")))))
      (check-equal? 'saved (kind (save! s (edit s (seen s "coded" 1) '("code" . "c"))))))))

(define (tickets! s)
  (run! s "drop table if exists note" "drop table if exists ticket"
    "create table ticket (pos int not null primary key, number int unique, kind text)"
    "create table note (id integer primary key, ticket int references ticket (number), body text)"
    "insert into ticket values (5, 105, 'bug'), (6, 106, 'bug')")
  (if (postgres? s)
      (run! s "drop sequence if exists tn" "create sequence tn start 200"
        "create or replace function compact() returns trigger language plpgsql as $$begin update ticket set number = nextval('tn') where pos = new.pos; update ticket set pos = -x.r from (select pos p, row_number() over (order by pos) r from ticket) x where pos = x.p; update ticket set pos = -pos where pos < 0; return null; end$$"
        "create trigger c after insert on ticket for each row execute function compact()")
      (run! s "create trigger c after insert on ticket begin update ticket set number = 200 where pos = new.pos; update ticket set pos = -x.r from (select pos p, row_number() over (order by pos) r from ticket) x where pos = x.p; update ticket set pos = -pos where pos < 0; end")))

(test "nothing is filled in from a new row whose table the save wrote besides"
  (on-both
    (lambda (s)
      (tickets! s)
      (let* ([t (add s "ticket" '("pos" . 2) '("kind" . "bug"))] [answer (through s (list t))])
        (check-equal? 'saved (kind answer))
        (check-equal? '() (saved-added answer))))))

(test "a table that only bears the name of a search index's own is counted"
  (run! lite "create table topic (id integer primary key, name text)" "insert into topic values (1, 'x')"
    "create table docs_content (id integer primary key, body text)" "insert into docs_content values (1, 'alpha'), (2, 'beta')"
    "create virtual table docs using fts5(body, content='docs_content', content_rowid='id')"
    "create table notes_docsize (id integer primary key)" "insert into notes_docsize values (1)"
    "create virtual table notes using fts5(body, columnsize=0)"
    "create trigger purge after update on topic begin delete from docs_content; delete from notes_docsize; end")
  (let ([answer (save! lite (edit lite (seen lite "topic" 1) '("name" . "y")))])
    (check-equal? 'outgrown (kind answer))
    (check-equal? '(((delete 2)) ((delete 1))) (list (of-table "docs_content" (measured answer)) (of-table "notes_docsize" (measured answer))))))

(test "which tables a virtual table made for itself is asked of SQLite"
  (for-each
    (lambda (virtual borne)
      (run! lite "drop table if exists topic" "drop table if exists finds" (string-append "drop table if exists " borne)
        "create table topic (id integer primary key, name text)" "insert into topic values (1, 'x')"
        (string-append "create table " borne " (id integer primary key)") (string-append "insert into " borne " values (1)")
        (string-append "create virtual table finds using " virtual)
        (string-append "create trigger purge after update on topic begin delete from " borne "; end"))
      (let ([answer (save! lite (edit lite (seen lite "topic" 1) '("name" . "y")))])
        (check-equal? (list virtual 'outgrown) (list virtual (kind answer)))
        (check-equal? '((delete 1)) (of-table borne (measured answer))))
      ;; An FTS3 index that is dropped takes any table of such a name along.
      (run! lite "drop trigger purge" (string-append "drop table " borne) "drop table finds"))
    '("fts3(body)" "fts3(body)" "fts4(body, matchinfo=fts3)" "fts4(body, matchinfo=\"fts3\")" "fts5(body, columnsize='0')" "fts5(body, columnsize = 0)")
    '("finds_stat" "finds_findsize" "finds_findsize" "finds_findsize" "finds_findsize" "finds_findsize")))

(test "a save that writes an index as the index does is not asked about"
  (for-each
    (lambda (virtual)
      (run! lite "drop table if exists finds" "drop table if exists topic"
        "create table topic (id integer primary key, name text)" "insert into topic values (1, 'x')"
        (string-append "create virtual table finds using " virtual)
        "create trigger kept after update on topic begin insert into finds(rowid, name) values (new.id + 1, new.name); end")
      (let ([answer (save! lite (edit lite (seen lite "topic" 1) '("name" . "y")))])
        (check-equal? (list virtual 'saved) (list virtual (kind answer))))
      (run! lite "drop table finds"))
    '("fts3(name)" "fts4(name)" "fts4(content=topic, name)" "fts5(name)" "fts5(name, content='')")))
