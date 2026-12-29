#!tuna
(import (tuna) (test) (property) (test-runner) (database driver) (database catalogue) (database pages) (database changes) (database reached) (database writing) (database measured)
        (database-test server) (database-test both) (database-test wrapped))

(define sides (list (database-test/both:make-side! 'postgres "rivals") (database-test/both:make-side! 'sqlite "rivals")))
(define postgres? database-test/both:postgres?)
(define run! database-test/both:run!)
(define rows database-test/both:rows)
(define kind database-test/both:kind)
(define other database-test/both:side-other)

;; mark names a row for good, whatever its key becomes.
(define tables '("customer" "purchase" "line"))
(define shared
  '("create table customer (id integer primary key, code text unique, up int references customer on delete set null on update set null, mark text)"
    "create table purchase (id integer primary key, customer int references customer on delete cascade on update cascade, note text default 'd', total int, mark text)"
    "create table line (purchase int not null references purchase on delete cascade on update cascade, n int not null, price int, mark text, primary key (purchase, n))"
    "create table log (what text, mark text)"))

(define (make-schema! s)
  (apply run! s shared)
  (if (postgres? s)
      (run! s "create function add_up() returns trigger language plpgsql as $$begin update purchase set total = (select sum(price) from line where purchase = new.purchase) where id = new.purchase; return null; end$$"
        "create function louder() returns trigger language plpgsql as $$begin if new.note = 'loud' then new.note := 'LOUD'; end if; return new; end$$"
        "create trigger a after update of price on line for each row execute function add_up()" "create trigger b before update on purchase for each row execute function louder()"
        "create function make_room() returns trigger language plpgsql as $$begin update line set n = n + 101 where purchase = new.purchase and n >= new.n; update line set n = n - 100 where purchase = new.purchase and n > 100; return new; end$$"
        "create trigger c before insert on line for each row execute function make_room()"
        "create function write_down() returns trigger language plpgsql as $$begin insert into log values (tg_op, old.mark); return null; end$$"
        "create trigger d after update or delete on customer for each row execute function write_down()" "create trigger e after delete on purchase for each row execute function write_down()"
        "set lock_timeout = '10ms'")
      (run! s "create trigger a after update of price on line begin update purchase set total = (select sum(price) from line where purchase = new.purchase) where id = new.purchase; end"
        "create trigger b after update of note on purchase when new.note = 'loud' begin update purchase set note = 'LOUD' where id = new.id; end"
        "create trigger c before insert on line begin update line set n = n + 101 where purchase = new.purchase and n >= new.n; update line set n = n - 100 where purchase = new.purchase and n > 100; end"
        "create trigger d1 after update on customer begin insert into log values ('UPDATE', old.mark); end" "create trigger d2 after delete on customer begin insert into log values ('DELETE', old.mark); end"
        "create trigger e after delete on purchase begin insert into log values ('DELETE', old.mark); end"
        "pragma busy_timeout = 1")))

(for-each make-schema! sides)

(define (fill! s)
  (run! s "delete from customer" "delete from purchase" "delete from log" "insert into customer values (1, 'a', null, 'c1'), (2, 'b', 1, 'c2'), (3, 'c', null, 'c3')" "insert into purchase values (1, 1, 'x', 3, 'p1'), (2, 1, null, 7, 'p2'), (3, 2, 'y', 0, 'p3')"
    "insert into line values (1, 1, 1, 'l11')" "insert into line values (1, 2, 2, 'l12')" "insert into line values (2, 1, 7, 'l21')" "insert into line values (3, 1, 0, 'l31')"))

(define keys '(("customer" (1) (2) (3)) ("purchase" (1) (2) (3)) ("line" (1 1) (1 2) (2 1) (3 1))))

(define rows-filled (apply append (map (lambda (t) (map (lambda (key) (list (car t) key)) (cdr t))) keys)))

(define (dump s) (map (lambda (t) (rows s (string-append "select * from " t " order by 1, 2"))) (append tables '("log"))))

(define code (element-of '("z" "a" "b" "c" #f)))
(define id (integer-in 1 5))
(define note (element-of '("n" "loud" "" #f default)))
(define number (integer-in 0 9))

(define (setter table)
  (define (to n column v) (cons n (tuple (constant column) v)))
  (cond
    [(string=? table "customer") (weighted (to 2 "code" code) (to 2 "up" (integer-in 1 3)) (to 1 "id" id))]
    [(string=? table "purchase") (weighted (to 4 "note" note) (to 2 "customer" (integer-in 1 3)) (to 2 "total" number) (to 1 "id" id))]
    [else (weighted (to 4 "price" number) (to 1 "n" id) (to 1 "purchase" (integer-in 1 3)))]))

(define (row-act table)
  (weighted (cons 4 (lambda () (list 'edit table (draw (element-of (cdr (assoc table keys)))) (draw (list-of (setter table) 1 2)))))
            (cons 1 (lambda () (list 'delete table (draw (element-of (cdr (assoc table keys)))))))))
(define an-act
  (weighted (cons 3 (lambda () (draw (row-act (draw (element-of '("purchase" "customer" "line")))))))
            (cons 1 (tuple (constant 'family) code note number))
            (cons 1 (tuple (constant 'order) id note))
            (cons 1 (tuple (constant 'both) (element-of (cdr (assoc "line" keys))) number note))
            (cons 1 (tuple (constant 'line) (integer-in 1 3) (integer-in 1 2) number))))

(define (literal v) (cond [(not v) "null"] [(string? v) (format "'~a'" v)] [else (format "~a" v)]))
(define (where table key) (if (string=? table "line") (format "purchase = ~a and n = ~a" (car key) (cadr key)) (format "id = ~a" (car key))))

(define marks 0)
(define (fresh-mark) (set! marks (+ marks 1)) (format "'r~a'" marks))

(define (rival-sql act acts)
  (case (car act)
    [(same)
     (let ([same (find (lambda (a) (memq (car a) '(edit delete))) acts)])
       (if same
           (format "update ~a set ~a where ~a" (cadr same) (cdr (assoc (cadr same) '(("customer" . "code = 'r'") ("purchase" . "note = 'r'") ("line" . "price = 77")))) (where (cadr same) (caddr same)))
           "select 1"))]
    [(both) (rival-sql (list 'edit "line" (cadr act) (list (list "price" (caddr act)))) acts)]
    [(below)
     (let ([gone (find (lambda (a) (and (eq? 'delete (car a)) (member (cadr a) '("customer" "purchase")))) acts)])
       (cond
         [(not gone) "select 1"]
         [(string=? "customer" (cadr gone)) (format "insert into purchase (id, customer, mark) values (6, ~a, ~a)" (car (caddr gone)) (fresh-mark))]
         [else (format "insert into line (purchase, n, mark) values (~a, 5, ~a)" (car (caddr gone)) (fresh-mark))]))]
    [(edit) (format "update ~a set ~a = ~a where ~a" (cadr act) (car (car (cadddr act))) (literal (cadr (car (cadddr act)))) (where (cadr act) (caddr act)))]
    [(delete) (format "delete from ~a where ~a" (cadr act) (where (cadr act) (caddr act)))]
    [(family) (format "insert into customer (id, code, mark) values (~a, ~a, ~a)" (+ 4 (cadddr act)) (literal (cadr act)) (fresh-mark))]
    [(line) (format "insert into line (purchase, n, price, mark) values (~a, ~a, ~a, ~a)" (cadr act) (caddr act) (cadddr act) (fresh-mark))]
    [else (format "insert into purchase (id, customer, note, mark) values (~a, ~a, ~a, ~a)" (+ 4 (cadr act)) (cadr act) (literal (caddr act)) (fresh-mark))]))

(define (each-once pairs)
  (let loop ([pairs pairs] [found '()])
    (cond [(null? pairs) (reverse found)] [(assoc (caar pairs) found) (loop (cdr pairs) found)] [else (loop (cdr pairs) (cons (car pairs) found))])))

(define (own s v) (database-test/both:own s v))

(define (changes-of s relations snapshots act)
  (define (relation name) (cdr (assoc name relations)))
  (define (wanted pairs) (map (lambda (p) (cons (car p) (own s (cadr p)))) (each-once pairs)))
  (case (car act)
    [(edit) (list (make-edit (cdr (assoc (list (cadr act) (caddr act)) snapshots)) (wanted (cadddr act))))]
    [(delete) (list (make-delete (cdr (assoc (list (cadr act) (caddr act)) snapshots))))]
    [(family)
     (let* ([c (make-add (relation "customer") (wanted (list (list "id" 8) (list "code" (cadr act)))))]
            [p (make-add (relation "purchase") (list (cons "id" (own s 9)) (cons "customer" (make-given c "id")) (cons "note" (caddr act))))])
       (list c p (make-add (relation "line") (list (cons "purchase" (make-given p "id")) (cons "n" (own s 1)) (cons "price" (own s (cadddr act)))))))]
    ;; An order's line and the order, whose total a trigger writes between.
    [(both)
     (append (changes-of s relations snapshots (list 'edit "line" (cadr act) (list (list "price" (caddr act)))))
       (changes-of s relations snapshots (list 'edit "purchase" (list (caadr act)) (list (list "note" (cadddr act))))))]
    [(line) (list (make-add (relation "line") (wanted (list (list "purchase" (cadr act)) (list "n" (caddr act)) (list "price" (cadddr act))))))]
    [else (list (make-add (relation "purchase") (wanted (list (list "id" 7) (list "customer" (cadr act)) (list "note" (caddr act))))))]))

(define (only-possible changes)
  (let loop ([changes changes] [kept '()])
    (cond [(null? changes) (reverse kept)] [(changes-problem (reverse (cons (car changes) kept))) (loop (cdr changes) kept)] [else (loop (cdr changes) (cons (car changes) kept))])))

(define dialects (map (lambda (s) (cons s (link-dialect (other s)))) sides))

(define (by-the-text s before changes)
  (define (load! table found)
    (for-each (lambda (r) (run! s (format "insert into ~a values (~a)" table (apply string-append (cdr (apply append (map (lambda (v) (list ", " (if (and (postgres? s) v) (format "'~a'" v) (literal v)))) r)))))))
      found))
  (define (text c)
    (let-values ([(sql givens) (change-text (cdr (assq s dialects)) changes c)])
      ;; The ids of a new customer and his order are 8 and 9.
      (if (null? givens) sql (replaced sql (if (string=? "purchase" (relation-name (change-relation c))) "8" "9")))))
  (run! s "begin")
  (if (postgres? s) (run! s "set local session_replication_role = replica") (run! s "pragma defer_foreign_keys = on"))
  (run! s "delete from line" "delete from purchase" "delete from customer" "delete from log")
  (for-each load! (append tables '("log")) before)
  (run! s (if (postgres? s) "set local session_replication_role = origin" "pragma defer_foreign_keys = off"))
  (let ([after (guard (c [(failure? c) #f]) (for-each (lambda (c) (run! s (text c))) changes) (dump s))])
    (run! s "rollback")
    after))

(define (replaced sql id)
  (let loop ([i 0])
    (if (and (char=? #\$ (string-ref sql i)) (char=? #\1 (string-ref sql (+ i 1))))
        (string-append (substring sql 0 i) id (substring sql (+ i 2) (string-length sql)))
        (loop (+ i 1)))))

(define (starts-with? start s) (and (<= (string-length start) (string-length s)) (string=? start (substring s 0 (string-length start)))))

(define answers (make-hashtable equal-hash equal?))
(define (count! s what) (hashtable-update! answers (cons (database-test/both:side-name s) what) (lambda (n) (+ n 1)) 0))

(define (row-of r rows) (assoc (car r) rows))

(define (row-in dumped row)
  (let ([key (cadr row)])
    (let find ([tables tables] [dumped dumped])
      (if (string=? (car tables) (car row))
          (exists (lambda (r) (and (equal? key (list-head r (length key))) r)) (car dumped))
          (find (cdr tables) (cdr dumped))))))

(define (shown-values changes keys)
  (let loop ([changes changes] [found '()])
    (if (null? changes)
        found
        (let* ([c (car changes)] [relation (change-relation c)] [key (assq (change-id c) keys)])
          (loop (cdr changes)
            (if key
                (fold-left
                  (lambda (found w)
                    (let* ([cell (list (relation-name relation) (cdr key) (relation-column-index relation (car w)))]
                           [others (remp (lambda (f) (equal? cell (car f))) found)])
                      ;; A default shows no value, and hides an earlier one.
                      (if (eq? 'default (cdr w)) others (cons (cons cell (cdr w)) others))))
                  found (remp (lambda (w) (given? (cdr w))) (change-wanted c)))
                found))))))

;; A row's keys may have changed, and values that triggers write.
(define (done-to-its-row? changes now c)
  (let* ([seen (change-seen c)] [relation (change-relation c)] [last (fx- (vector-length (relation-columns relation)) 1)]
         [row (let find ([names tables] [dumped now])
                (if (string=? (car names) (relation-name relation))
                    (exists (lambda (r) (and (equal? (snapshot-value seen last) (list-ref r last)) r)) (car dumped))
                    (find (cdr names) (cdr dumped))))]
         [later (cdr (memq c changes))])
    (cond
      [(eq? 'delete (change-kind c)) (not row)]
      [(exists (lambda (l) (eq? (change-seen l) seen)) later) #t]
      [else
       (for-all
         (lambda (w) (or (not (member (car w) '("price" "code"))) (and row (equal? (cdr w) (list-ref row (relation-column-index relation (car w)))))))
         (change-wanted c))])))

(define (shown-tallies changes)
  (apply append
    (map (lambda (c)
           (cons (make-tally (cons "" (relation-name (change-relation c))) (case (change-kind c) [(add) 'insert] [(edit) 'update] [else 'delete]) 1)
             (if (change-reached c) (reached-tallies (change-reached c)) '())))
      changes)))

(define (allowed-rows allowed table action)
  (apply + (map (lambda (t) (if (and (string=? table (cdr (tally-table t))) (eq? action (tally-action t))) (tally-rows t) 0)) allowed)))

(define (check-within before now allowed)
  (define (marked rows) (filter values (map (lambda (r) (let ([m (list-ref r (- (length r) 1))]) (and m (cons m r)))) rows)))
  (for-each
    (lambda (table was is)
      (let* ([old (marked was)] [new (marked is)]
             [deleted (length (remp (lambda (r) (assoc (car r) new)) old))]
             [updated (length (filter (lambda (r) (let ([other (assoc (car r) new)]) (and other (not (equal? r other))))) old))]
             [inserted (+ (- (length is) (length was)) deleted)])
        (check-equal? (list table #t #t #t)
          (list table (<= deleted (allowed-rows allowed table 'delete)) (<= updated (allowed-rows allowed table 'update)) (<= inserted (allowed-rows allowed table 'insert))))))
    tables (list-head before 3) (list-head now 3))
  (check-compare <= (- (length (list-ref now 3)) (length (list-ref before 3))) (allowed-rows allowed "log" 'insert)))

(define (check-written s before now changes allowed answer)
  (check-equal? (by-the-text s before changes) now)
  (check-within before now allowed)
  (for-each
    (lambda (cell) (check-equal? (cdr cell) (list-ref (row-in now (car cell)) (caddar cell))))
    (shown-values changes (saved-keys answer))))

(define (agreeing changes answer)
  (map (lambda (c)
         (let ([a (find (lambda (a) (eq? (change-id c) (change-id (alteration-change a)))) (altered-found answer))])
           (if a (change-agreeing c a) c)))
    changes))

(property-cases 200)

(for-each
  (lambda (s)
    (test (format "~a: whatever another client does meanwhile, a save writes all that its text says upon what is there, or nothing" (database-test/both:side-name s))
      (let* ([at-statement void] [sent 0]
             [link (database-test/wrapped:link-around s (lambda (h sql run) (set! sent (+ sent 1)) (at-statement sent sql) (run)))]
             [relations (map (lambda (t) (cons t (database-test/both:relation s t))) tables)])
        (define (look row)
          (cons row (take-snapshot (read-row (other s) (make-selection (cdr (assoc (car row) relations))) (map (lambda (v) (own s v)) (cadr row))) 0)))
        (check-property ([acts (list-of an-act 1 5)] [rival (list-of (tuple (weighted (cons 2 (constant 0)) (cons 2 (constant 'write)) (cons 1 (integer-in 1 60)))
                                                                        (weighted (cons 2 an-act) (cons 1 (constant '(same))) (cons 1 (constant '(below))))) 0 3)])
          (fill! s)
          (let* ([filled (dump s)] [snapshots (map look rows-filled)]
                 [changes (only-possible (apply append (map (lambda (act) (changes-of s relations snapshots act)) acts)))]
                 [changes (map (lambda (c) (change-showing c (read-reached (other s) changes c))) changes)]
                 [committed filled])
            (define (rival-at! n)
              (for-each
                (lambda (r)
                  (when (eqv? n (car r))
                    (guard (c [(failure? c) (void)]) (run! s (rival-sql (cadr r) acts)))
                    (set! committed (dump s))))
                rival))
            (set! sent 0)
            (rival-at! 0)
            (set! at-statement
              (let ([written? #f])
                (lambda (n sql)
                  (rival-at! n)
                  (when (and (not written?) (exists (lambda (word) (starts-with? word sql)) '("update " "insert " "delete ")))
                    (set! written? #t)
                    (rival-at! 'write)))))
            (let* ([answer (save-changes link changes (lambda (t) (void)))] [now (dump s)] [short (kind answer)])
              (define (agreed! again measured)
                (let ([answer (save-changes link again (lambda (t) (void)) measured)])
                  (check (not (altered? answer)))
                  (if (saved? answer)
                      (begin
                        (count! s 'agreed)
                        (check-written s committed (dump s) again (or measured (shown-tallies again)) answer))
                      (check-equal? committed (dump s)))))
              (set! at-statement (lambda (n sql) (void)))
              (count! s (if (pair? short) (cond [(altered? answer) 'altered] [(pair? (car short)) 'differences] [else 'conflicts]) short))
              (check-equal? 'idle (link-transaction link))
              (cond
                [(saved? answer)
                 (check-written s committed now changes (shown-tallies changes) answer)
                 (for-each (lambda (c) (when (change-seen c) (check (done-to-its-row? changes now c)))) changes)
                 (for-each
                   (lambda (c)
                     (when (change-seen c)
                       (let ([row (car (find (lambda (e) (eq? (cdr e) (change-seen c))) snapshots))])
                         (define own-row (list (car row) (map (lambda (v) (own s v)) (cadr row))))
                         (check-equal? (row-in filled own-row) (row-in committed own-row)))))
                   changes)
                 (unless (exists (lambda (c) (assoc "id" (change-wanted c))) (filter change-seen changes))
                   (for-each
                     (lambda (table was before after)
                       (for-each
                         (lambda (r) (unless (or (row-of r was) (row-of r after)) (check-equal? (list table 'kept r) 'gone)))
                         before))
                     '("customer" "purchase") (list-head filled 2) (list-head committed 2) (list-head now 2)))]
                [(altered? answer)
                 (check-equal? committed now)
                 (agreed! (agreeing changes answer) (and (altered-outgrown answer) (outgrown-measured (altered-outgrown answer))))]
                [(outgrown? answer)
                 (check-equal? committed now)
                 (agreed! changes (outgrown-measured answer))]
                [else
                 (check-equal? committed now)
                 (when (eq? short 'other) (check-equal? #f (by-the-text s now changes)))
                 (when (null? rival) (check (not (conflicts? answer))))]))))
        (link-close! link))
      (check-compare < 50 (apply + (map (lambda (what) (hashtable-ref answers (cons (database-test/both:side-name s) what) 0)) '(saved agreed))))
      (for-each (lambda (what) (check-compare < 0 (hashtable-ref answers (cons (database-test/both:side-name s) what) 0))) '(conflicts other altered outgrown agreed))))
  sides)

(test "of two that count up in one row at once neither loses a step of the other's"
  (for-each
    (lambda (s)
      (define steps 200)
      (define done? #f)
      (define taken 0)
      (run! s "create table counter (id integer primary key, n int, other int)" "insert into counter values (1, 0, 0)" (if (postgres? s) "set lock_timeout = '5s'" "pragma busy_timeout = 5000"))
      ;; Without it one who reads can be kept out by two who write in turn.
      (unless (postgres? s) (run! s "pragma journal_mode = wal"))
      (let ([rival (if (postgres? s) (database-test/server:open-postgres "rivals" 'sql) (database-test/server:open-sqlite (database-test/both:side-file s) 'sql))])
        (define (step!)
          (let* ([row (database-test/both:seen s "counter" 1)] [n (snapshot-value row 1)])
            (when (saved? (database-test/both:save! s (database-test/both:edit s row (cons "n" (+ 1 (if (string? n) (string->number n) n))))))
              (set! taken (+ taken 1)))))
        (fork-task
          (lambda (restore)
            (do ([i 0 (+ i 1)]) ((= i steps)) (link-run rival "update counter set n = n + 1, other = other + 1"))
            (set! done? #t)))
        (let loop () (step!) (unless done? (loop)))
        (step!)
        (check-equal? (list (list (own s (+ steps taken)) (own s steps))) (rows s "select n, other from counter"))
        (link-close! rival)))
    sides))
