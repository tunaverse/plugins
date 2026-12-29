#!tuna
(import (tuna) (test) (test-runner) (timers) (database driver) (database catalogue) (database pages) (database changes) (database writing)
        (database definitions) (database connections) (database session) (database saving) (database-test server) (database-test both) (database-test wrapped))

(define pg (database-test/both:make-side! 'postgres "loss"))
(define lite (database-test/both:make-side! 'sqlite "loss"))
(define postgres? database-test/both:postgres?)
(define run! database-test/both:run!)
(define rows database-test/both:rows)
(define seen database-test/both:seen)
(define edit database-test/both:edit)
(define add database-test/both:add)
(define kind database-test/both:kind)

(define (on-both proc) (proc pg) (proc lite))

(define part database-test/wrapped:part)
(define settings database-test/wrapped:settings)

(define (lost) (raise (failure-of 'lost #f "cut" #f #f #f)))

(define (cut-link s n how)
  (let* ([driver (database-test/wrapped:driver s)] [sent 0])
    (define (cut! h) ((part driver 'abandon) h) ((part driver 'close) h))
    (define (end-process! h)
      (let ([process (cdr (assq 'process ((part driver 'about) h)))])
        (run! s (format "select pg_terminate_backend(~a)" process))
        (test-runner:wait-until (lambda () (null? (rows s (format "select 1 from pg_stat_activity where pid = ~a" process)))))))
    (database-test/wrapped:link-around s
      (lambda (h sql run)
        (set! sent (+ sent 1))
        (cond
          [(not (= sent n)) (run)]
          [(eq? how 'before) (cut! h) (lost)]
          [(eq? how 'after) (guard (c [(error? c) (void)]) (run)) (cut! h) (lost)]
          [else (end-process! h) (run)])))))

(define lite-tables
  '("create table customer (id integer primary key, name text)" "create table purchase (id integer primary key, customer int references customer)" "create table stock (id integer primary key, n int)"))

(define (contents s) (rows s "select (select count(*) from customer), (select count(*) from purchase), (select max(n) from stock where id = 1), (select count(*) from stock)"))

(define (start-again! s)
  (run! s "delete from purchase" "delete from customer" "delete from stock" "insert into stock values (1, 0), (2, 0)")
  (let* ([c (add s "customer" '("name" . "Duarte"))])
    (list c (add s "purchase" (cons "customer" (make-given c "id"))) (edit s (seen s "stock" 1) '("n" . 5)) (make-delete (seen s "stock" 2)))))

(define (settled s ticket)
  (let ([link (if (postgres? s) (database-test/server:open-postgres "loss" 'lookup) (database-test/server:open-sqlite (database-test/both:side-file s) 'lookup))])
    (let ([found (let loop () (let ([w (was-written link ticket)]) (if (eq? w 'running) (loop) w)))])
      (link-close! link)
      found)))

(test "a connection cut at any statement of a save leaves all of it or nothing, and which it was is known"
  (run! pg "create table customer (id int generated always as identity primary key, name text)" "create table purchase (id int generated always as identity primary key, customer int references customer)" "create table stock (id int primary key, n int)")
  (apply run! lite lite-tables)
  (on-both
    (lambda (s)
      (define nothing (begin (start-again! s) (contents s)))
      (define everything (map (lambda (row) (map (lambda (n) (database-test/both:own s n)) row)) '((1 1 5 1))))
      (for-each
        (lambda (how)
          (define outcomes
            (let loop ([n 1] [outcomes '()])
              (let* ([changes (start-again! s)] [ticket #f] [link (cut-link s n how)]
                     [answer (guard (c [(and (failure? c) (eq? 'lost (failure-kind c))) 'lost]) (save-changes link changes (lambda (t) (set! ticket t))))])
                (cond
                  [(eq? answer 'lost)
                   (let ([known (if ticket (settled s ticket) 'not-written)])
                     (check-equal? (list how n (if (eq? known 'written) everything nothing)) (list how n (contents s)))
                     (loop (+ n 1) (cons known outcomes)))]
                  [else
                   (check-equal? 'saved (kind answer))
                   (link-close! link)
                   (reverse outcomes)]))))
          (check-compare < 15 (length outcomes))
          ;; Only the last statement, once it has run, writes anything.
          (check-equal? (if (eq? how 'after) 'written 'not-written) (car (reverse outcomes)))
          (check (not (memq 'written (cdr (reverse outcomes))))))
        (if (postgres? s) '(before after terminated) '(before after))))))

(test "a save that is stopped at any of its statements has written nothing, and one that was not has written all"
  (on-both
    (lambda (s)
      (let next ([n 1])
        (let* ([changes (start-again! s)] [nothing (contents s)] [sent 0] [request #f] [ticket #f] [link #f] [stopped? #f])
          (set! link
            (database-test/wrapped:link-around s
              (lambda (h sql run)
                (set! sent (+ sent 1))
                (when (and request (= sent n))
                  (set! stopped? #t)
                  (fork-task (lambda (restore) (link-interrupt! link request)))
                  (timers:sleep 1/1000))
                (run))))
          (set! sent 0)
          (set! request (link-begin! link))
          (let ([answer (guard (c [(and (failure? c) (eq? 'interrupted (failure-kind c))) 'interrupted]) (save-changes link changes (lambda (t) (set! ticket t))))])
            (link-end! link)
            (check-equal? 'idle (link-transaction link))
            (link-close! link)
            (cond
              [(eq? answer 'interrupted)
               (check-equal? (list n #f nothing) (list n ticket (contents s)))
               (next (+ n 1))]
              [else
               (check-equal? 'saved (kind answer))
               (check (not (equal? nothing (contents s))))
               (when stopped? (next (+ n 1)))])))))))

(define (link-with s word instead)
  (database-test/wrapped:link-around s (lambda (h sql run) (if (string=? sql word) (instead h run) (run)))))

(test "a COMMIT that is answered with ROLLBACK wrote nothing"
  (let* ([changes (start-again! pg)] [nothing (contents pg)] [notes '()]
         [link (link-with pg "commit" (lambda (h run) ((part (database-test/wrapped:driver pg) 'run) h "rollback" '() (lambda (rows) #t) void)))]
         [answer (save-changes link changes (lambda (t) (set! notes (cons (ticket? t) notes))))])
    (check-equal? '(other (#f #t)) (list (kind answer) notes))
    (check-equal? nothing (contents pg))
    (link-close! link)))

(test "SQLite: a COMMIT that fails with the transaction ended leaves it open, and the file says whether it was written"
  (for-each
    (lambda (word expected)
      (let* ([changes (start-again! lite)]
             [link (link-with lite "commit"
                     (lambda (h run)
                       ((part (database-test/wrapped:driver lite) 'run) h word '() (lambda (rows) #t) void)
                       (raise (failure-of 'other 1290 "disk I/O error" #f #f #f))))]
             [answer (save-changes link changes (lambda (t) (void)))])
        (check-equal? 'unsure (kind answer))
        (check-equal? expected (was-written link (unsure-ticket answer)))
        (run! lite "update stock set n = 50 where id = 1")
        (check-equal? 'unclear (was-written link (unsure-ticket answer)))
        (run! lite "alter table stock rename to shelf")
        (check-equal? 'unclear (was-written link (unsure-ticket answer)))
        (run! lite "alter table shelf rename to stock")
        (link-close! link)))
    '("commit" "rollback") '(written not-written)))

(test "SQLite: a trigger that ends the transaction leaves nothing of it"
  (run! lite "create table ending (id integer primary key)" "create trigger e before insert on ending when new.id = 2 begin select raise(rollback, 'no more'); end")
  (let ([answer (database-test/both:save! lite (add lite "ending" '("id" . 1)) (add lite "ending" '("id" . 2)))])
    (check-equal? '(other "no more") (list (kind answer) (failure-message (refusal-failure answer)))))
  (check-equal? '() (rows lite "select * from ending")))

;; The ticket of a save that was cut off before its COMMIT, so wrote nothing.
(define (cut-before-commit changes)
  (let ([ticket #f])
    (guard (c [(failure? c) (void)])
      (save-changes (cut-link pg 1000 'before) changes (lambda (t) (when t (set! ticket t) (lost)))))
    ticket))

(define (renumbered ticket number started)
  (let ([rtd (record-rtd ticket)])
    (apply (record-constructor (make-record-constructor-descriptor rtd #f #f))
      number (map (lambda (i) (if (and (= i 3) started) started ((record-accessor rtd i) ticket))) '(1 2 3 4 5)))))

(test "a number that the server gave to another transaction since is not taken for ours"
  (let ([ticket (cut-before-commit (start-again! pg))])
    (run! pg "insert into stock values (77, 0)")
    (let* ([other (vector-ref (car (link-query (database-test/both:side-other pg) "select xmin::text from stock where id = 77")) 0)]
           [with-number (lambda (number started) (renumbered ticket number started))])
      (check-equal? 'not-written (settled pg ticket))
      (check-equal? 'unclear (settled pg (with-number other #f)))
      (check-equal? 'not-written (settled pg (with-number "99999999" #f)))
      (check-equal? 'unclear (settled pg (with-number other "2020-01-01")))
      (check-equal? 'not-written (settled pg (with-number "99999999" "2020-01-01")))
      (run! pg "update stock set n = 77 where id = 1" "delete from stock where id = 77")
      (check-equal? 'unclear (settled pg (with-number (caar (rows pg "select xmin::text from stock where id = 1")) #f))))))

(test "a committed number is not believed while a row is neither as the changes left it nor as before"
  (run! pg "delete from stock" "insert into stock values (1, 0), (2, 0)")
  (let ([ticket (cut-before-commit (list (edit pg (seen pg "stock" 1) '("n" . 5)) (make-delete (seen pg "stock" 2))))])
    (run! pg "begin" "update stock set n = 77 where id = 1" "delete from stock where id = 2" "commit")
    (check-equal? 'unclear (settled pg (renumbered ticket (caar (rows pg "select xmin::text from stock where id = 1")) #f)))))

(test "SQLite: a row deleted and another given its number are told apart when nothing was written"
  (run! lite "delete from stock" "insert into stock values (1, 0), (2, 7)")
  (let* ([changes (list (make-delete (seen lite "stock" 2)) (add lite "stock" '("n" . 8)))])
    (for-each
      (lambda (word expected)
        (let* ([link (link-with lite "commit"
                       (lambda (h run) ((part (database-test/wrapped:driver lite) 'run) h word '() (lambda (rows) #t) void) (raise (failure-of 'other 13 "database or disk is full" #f #f #f))))]
               [answer (save-changes link changes (lambda (t) (void)))])
          (check-equal? expected (was-written link (unsure-ticket answer)))
          (link-close! link)))
      '("rollback" "commit") '(not-written written))))

(test "SQLite: a file that another takes the place of during a save is not said to have the changes"
  (define moved (database-test/both:make-side! 'sqlite "moved"))
  (define path (database-test/both:side-file moved))
  (define aside (string-append path ".aside"))
  (define (replace!) (rename-file path aside) (call-with-port (open-file-output-port path) (lambda (p) (put-bytevector p #vu8()))))
  (define (put-back!) (delete-file path) (rename-file aside path))
  (apply run! moved lite-tables)
  (for-each
    (lambda (word)
      (let* ([changes (start-again! moved)] [nothing (contents moved)]
             [link (link-with moved word (lambda (h run) (replace!) (run)))]
             [answer (guard (c [(and (failure? c) (eq? 'lost (failure-kind c))) 'lost]) (save-changes link changes (lambda (t) (void))))])
        (put-back!)
        (link-close! link)
        (cond
          [(string=? word "begin immediate") (check-equal? (list 'lost nothing) (list answer (contents moved)))]
          [(misplaced? answer) (check-equal? 3 (length (misplaced-keys answer))) (check (not (equal? nothing (contents moved))))]
          [else (check-equal? '(read-only #t) (list (kind answer) (equal? nothing (contents moved))))])))
    '("begin immediate" "commit"))
  (run! moved "pragma journal_mode = wal")
  (let* ([changes (start-again! moved)] [link (link-with moved "commit" (lambda (h run) (replace!) (run)))])
    (check-equal? 'misplaced (kind (save-changes link changes (lambda (t) (void)))))
    (put-back!)
    (link-close! link))
  (run! moved "pragma journal_mode = delete"))

(database/definitions:put! (database/definitions:make "pg" 'postgres (database-test/server:settings "loss") 'direct 'development 'file))
(database/definitions:put! (database/definitions:make "lite" 'sqlite (settings lite) 'direct #f 'ask))

(define (connection s) (database/connections:open (database/definitions:named (if (postgres? s) "pg" "lite"))))

(define (started s changes)
  (let* ([answers '()] [request (database/saving:start! (connection s) changes (lambda (answer) (set! answers (cons answer answers))))])
    (values request (lambda () (test-runner:wait-until (lambda () (pair? answers))) (check-equal? 1 (length answers)) (car answers)))))

(define (saved-now s changes) (let-values ([(request answer) (started s changes)]) (answer)))

(define (busy-with s sql) (test-runner:wait-until (lambda () (pair? (rows s sql)))))

(test "changes are saved through a connection, and their task may end meanwhile"
  (on-both
    (lambda (s)
      (let ([changes (start-again! s)] [answer #f])
        (join-task (spawn-task (lambda (restore) (database/saving:start! (connection s) changes (lambda (a) (set! answer a))))))
        (check (database/saving:under-way? (connection s)))
        (check-raises failure? (database/saving:start! (connection s) changes void))
        (test-runner:wait-until (lambda () answer))
        (check (not (database/saving:under-way? (connection s))))
        (check-equal? 'saved (kind answer))
        (check-equal? 1 (length (rows s "select * from customer")))
        (check-equal? 'ready (database/session:state (database/connections:rows (connection s))))))))

(test "whoever holds a lock is named, and as Tuna's own when it is"
  (on-both
    (lambda (s)
      (let ([own (database/connections:add-session! (connection s))] [hold (if (postgres? s) '("begin" "update stock set n = 9 where id = 1") '("begin immediate"))])
        (define changes (start-again! s))
        (database/session:call own #f (lambda (link tell) (for-each (lambda (sql) (link-run link sql)) hold)))
        (let ([answer (saved-now s changes)])
          (check-equal? 'locked (kind answer))
          (check-equal? (list own) (map database/saving:holder-session (locked-holders answer))))
        (database/session:call own #f (lambda (link tell) (link-run link "rollback")))
        (apply run! s hold)
        (let ([answer (saved-now s changes)])
          (check-equal? 'locked (kind answer))
          (check-equal? (if (postgres? s) (list #f (caar (rows s "select pg_backend_pid()"))) '())
            (if (null? (locked-holders answer)) '() (let ([h (car (locked-holders answer))]) (list (database/saving:holder-session h) (blocker-process (database/saving:holder-blocker h)))))))
        (run! s "rollback")
        (database/connections:close-session! (connection s) own)
        (check-equal? 'saved (kind (saved-now s changes)))))))

(test "a save that is stopped, or whose connection is lost, before it commits has written nothing"
  (for-each
    (lambda (stop!)
      (define changes (start-again! pg))
      (run! pg "begin" "update stock set n = 9 where id = 1")
      (let-values ([(request answer) (started pg changes)])
        (busy-with pg "select 1 from pg_stat_activity where wait_event_type = 'Lock'")
        (stop! request)
        (check (database/saving:not-written? (answer))))
      (run! pg "rollback")
      (database/connections:reopen! (connection pg))
      (check-equal? '(("0")) (rows pg "select count(*) from customer"))
      (check-equal? 'saved (kind (saved-now pg changes))))
    (list
      (lambda (request) (database/session:cancel! request))
      (lambda (request) (database/session:abandon! (database/connections:rows (connection pg))))
      (lambda (request) (run! pg "select pg_terminate_backend(pid) from pg_stat_activity where wait_event_type = 'Lock'")))))

(test "a connection lost while the server commits leaves it unknown until the server is asked, and then nothing is written twice"
  (let ([changes (start-again! pg)] [waiting "select pid from pg_stat_activity where wait_event = 'SyncRep'"])
    (run! pg "set synchronous_commit = off" "alter system set synchronous_standby_names = 'nobody'" "select pg_reload_conf()")
    (busy-with pg "select 1 from pg_settings where name = 'synchronous_standby_names' and setting = 'nobody'")
    (let-values ([(request answer) (started pg changes)])
      (busy-with pg waiting)
      (database/session:abandon! (database/connections:rows (connection pg)))
      (let ([a (answer)])
        (check (database/saving:unknown? a))
        (check-equal? (database/saving:unknown-ticket a) (database/saving:open-question (connection pg)))
        (check-raises failure? (database/saving:start! (connection pg) changes void))
        (check-raises failure? (database/saving:go-on! (connection pg)))
        (check-equal? 'running (database/saving:written (connection pg)))
        (check-equal? '(("0")) (rows pg "select count(*) from customer"))
        (run! pg "select pg_terminate_backend(pid) from pg_stat_activity where wait_event = 'SyncRep'")
        (test-runner:wait-until (lambda () (null? (rows pg waiting))))
        (check-raises failure? (database/saving:go-on! (connection pg)))
        (check-equal? 'written (database/saving:written (connection pg)))
        (check-equal? #f (database/saving:open-question (connection pg)))
        (check-equal? '(("1")) (rows pg "select count(*) from customer"))
        (check-equal? 3 (length (ticket-keys (database/saving:unknown-ticket a))))))
    (run! pg "alter system reset synchronous_standby_names" "select pg_reload_conf()")
    (busy-with pg "select 1 from pg_settings where name = 'synchronous_standby_names' and setting = ''")
    (database/connections:reopen! (connection pg))))

(test "a read-only connection takes no save"
  (on-both
    (lambda (s)
      (define changes (start-again! s))
      (database/connections:set-read-only! (connection s) #t)
      (check-raises failure? (database/saving:start! (connection s) changes void))
      (database/connections:set-read-only! (connection s) #f)
      (check-equal? 'saved (kind (saved-now s changes))))))

(test "a save that waited while the connection became read-only writes nothing"
  (define changes (start-again! pg))
  (let ([c (connection pg)] [go? #f])
    (database/session:start! (database/connections:rows c) #f (lambda (link tell) (link-run link "select pg_sleep(0.3)")) (lambda (how detail) (void)))
    (let-values ([(request answer) (started pg changes)])
      (database/connections:set-read-only! c #t)
      (let ([a (answer)])
        (check (database/saving:not-written? a))
        (check-equal? 'read-only (failure-kind (database/saving:not-written-why a)))))
    (check-equal? '(("0")) (rows pg "select count(*) from customer"))
    (database/connections:set-read-only! c #f)))

(define (left-unknown changes)
  (run! pg "set synchronous_commit = off" "alter system set synchronous_standby_names = 'nobody'" "select pg_reload_conf()")
  (busy-with pg "select 1 from pg_settings where name = 'synchronous_standby_names' and setting = 'nobody'")
  (let-values ([(request answer) (started pg changes)])
    (busy-with pg "select 1 from pg_stat_activity where wait_event = 'SyncRep'")
    (database/session:abandon! (database/connections:rows (connection pg)))
    (check (database/saving:unknown? (answer))))
  (run! pg "select pg_terminate_backend(pid) from pg_stat_activity where wait_event = 'SyncRep'" "alter system reset synchronous_standby_names" "select pg_reload_conf()")
  (busy-with pg "select 1 from pg_settings where name = 'synchronous_standby_names' and setting = ''"))

(test "nobody goes on without knowing while the server is being asked"
  (let ([changes (start-again! pg)] [c (connection pg)] [asking? #f])
    (left-unknown changes)
    (database/session:start! (database/connections:lookups c) #f (lambda (link tell) (link-run link "select pg_sleep(0.3)")) (lambda (how detail) (void)))
    (let ([asking (spawn-task (lambda (restore) (set! asking? #t) (database/saving:written c)))])
      (test-runner:wait-until (lambda () asking?))
      (check-raises failure? (database/saving:go-on! c))
      (check-equal? '(returned (written)) (call-with-values (lambda () (join-task asking)) list)))
    (database/connections:reopen! c)))

(test "the user can go on without knowing, once it was asked and could not be told, or could not be asked"
  (let ([changes (start-again! pg)] [c (connection pg)])
    (left-unknown changes)
    (run! pg "update customer set name = 'x'" "update purchase set customer = null" "update stock set n = n + 1" "insert into stock values (2, 9)")
    (test-runner:wait-until (lambda () (not (eq? 'running (database/saving:written c)))))
    (database/connections:reopen! c)
    (check-raises failure? (database/saving:start! c changes (lambda (answer) (void))))
    (check-equal? 'unclear (database/saving:go-on! c))
    (check-equal? '(changed changed) (kind (saved-now pg changes))))
  (let ([changes (start-again! pg)] [c (connection pg)])
    (left-unknown changes)
    (database-test/server:stop-postgres!)
    (check-raises (lambda (x) #t) (database/saving:written c))
    (check-equal? 'unasked (database/saving:go-on! c))))
