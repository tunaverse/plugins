#!tuna
(import (tuna) (test) (test-runner) (hooks) (timers) (processes) (database driver) (database rows) (database postgres) (database sqlite)
        (database session) (database-test server))

(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database busy" "\\c busy" )
(database-test/server:psql "busy" "create table slow (id int primary key, n int)" "insert into slow select i, 0 from generate_series(1, 40) i")
(define file (string-append (getenv "HOME") "/busy.db"))
(database-test/server:make-sqlite! file "create table t (id integer primary key, n integer)" "insert into t values (1, 0)")

(define (postgres-session . idle)
  (apply database/session:make "busy" postgres-driver
    (lambda (failure) (and (not failure) (make-opening (database-test/server:settings "busy") 'sql #f #f))) idle))

(define (sqlite-session)
  (database/session:make "file" sqlite-driver (lambda (failure) (make-opening (list (cons "path" file)) 'rows #f #f))))

(define (on-both proc) (let ([p (postgres-session)] [s (sqlite-session)]) (proc p) (proc s) (for-each database/session:close! (list p s))))

(define (endless s)
  (if (string=? "busy" (database/session:name s)) "select pg_sleep(600)" "with recursive n(i) as (values (1) union all select i + 1 from n) select count(*) from n"))

(define (running sql) (lambda (link tell) (link-run link sql)))

(define (seconds thunk)
  (let ([start (current-time 'time-monotonic)])
    (thunk)
    (let ([d (time-difference (current-time 'time-monotonic) start)]) (+ (time-second d) (/ (time-nanosecond d) 1e9)))))

(define (started s key work . on-part)
  (let ([ending #f])
    (let ([request (apply database/session:start! s key work (lambda (how detail) (set! ending (list how detail))) on-part)])
      (values request (lambda () (test-runner:wait-until (lambda () ending)) ending)))))

(define (state-is s state) (test-runner:wait-until (lambda () (eq? state (database/session:state s))) (lambda () (database/session:state s))))

(define (one-value s sql) (database/session:call s #f (lambda (link tell) (vector-ref (car (link-query link sql)) 0))))

(test "a request's values and conditions come back to the task that made it"
  (on-both
    (lambda (s)
      (check-equal? 'closed (database/session:state s))
      (check-equal? '(1 2) (let-values ([(a b) (database/session:call s #f (lambda (link tell) (values 1 2)))]) (list a b)))
      (check-equal? 'ready (database/session:state s))
      (check-equal? 'missing-table
        (guard (c [(failure? c) 'missing-table]) (database/session:call s #f (running "select * from nowhere"))))
      (check-equal? 'ready (database/session:state s))
      (check (assq 'version (database/session:about s)))
      (check-raises (lambda (c) (equal? 'mine c)) (database/session:call s #f (lambda (link tell) (raise 'mine)))))))

(test "what is received comes on the main thread as whoever asked, after its parts, in order"
  (on-both
    (lambda (s)
      (let* ([seen '()] [owners '()] [main (get-thread-id)])
        (define (note! v) (set! seen (cons v seen)) (set! owners (cons (list (current-owner) (eqv? main (get-thread-id))) owners)))
        (let-values ([(request ending)
                      (call-as-owner '(someone)
                        (lambda () (started s #f (lambda (link tell) (for-each tell (iota 40)) 'done) note!)))])
          (check-equal? '(returned (done)) (ending))
          (check-equal? (iota 40) (reverse seen))
          (check (for-all (lambda (o) (equal? '((someone) #t) o)) owners)))))))

(test "work waits while its parts are on their way, so a long result does not pile up"
  (let* ([s (postgres-session)] [sent 0] [received 0] [most 0])
    (let-values ([(request ending)
                  (started s #f
                    (lambda (link tell)
                      (link-run link "select g, repeat('x', 100) from generate_series(1, 40000) g"
                        (lambda (rows) (set! sent (+ sent 1)) (set! most (max most (- sent received))) (tell rows))))
                    (lambda (rows) (set! received (+ received 1))))])
      (check-equal? 'returned (car (ending)))
      (check-equal? '(200 200) (list sent received))
      (check-compare <= most 10))
    (database/session:close! s)))

(test "a newer request of a kind takes the place of an older one, running or waiting; others go on"
  (on-both
    (lambda (s)
      (let*-values ([(a a-ended) (started s 'page (running (endless s)))] [(b b-ended) (started s 'page (running (endless s)))]
                    [(other other-ended) (started s 'other (lambda (link tell) 'other))] [(c c-ended) (started s 'page (lambda (link tell) 'last))])
        (check-equal? '(cancelled replaced) (a-ended))
        (check-equal? '(cancelled replaced) (b-ended))
        (check-equal? '(returned (other)) (other-ended))
        (check-equal? '(returned (last)) (c-ended))))))

(test "a running request is stopped when asked, says so meanwhile, and leaves the connection as it was"
  (on-both
    (lambda (s)
      (let-values ([(request ending) (started s #f (running (endless s)))])
        (state-is s 'busy)
        (check (time? (database/session:since s)))
        (check-compare < (seconds (lambda ()
                                    (database/session:cancel! request)
                                    (check (database/session:stopping? s))
                                    (check-equal? '(cancelled stopped) (ending))))
          5)
        (check-equal? '(ready #f) (list (database/session:state s) (database/session:stopping? s)))
        (one-value s "select 1")))))

(test "work of several statements stops between them too, and cleans up after itself"
  (on-both
    (lambda (s)
      (let-values ([(request ending)
                    (started s #f
                      (lambda (link tell)
                        (link-run link "begin")
                        (dynamic-wind
                          void
                          (lambda () (let loop () (link-run link "select 1") (loop)))
                          (lambda () (link-run-uncancelled link "rollback")))))])
        (state-is s 'busy)
        (database/session:cancel! request)
        (check-equal? '(cancelled stopped) (ending))
        (check-equal? 'idle (database/session:call s #f (lambda (link tell) (link-transaction link))))))))

(test "a stop never reaches the request after the one it was for"
  (on-both
    (lambda (s)
      (do ([i 0 (+ i 1)]) ((= i 150))
        (let-values ([(first first-ended) (started s #f (running "select 1"))]
                     [(second second-ended) (started s #f (lambda (link tell) (link-run link "select 2") (link-run link "select 3") 'whole))])
          (when (odd? i) (timers:sleep 0.0005))
          (database/session:cancel! first)
          (check (memq (car (first-ended)) '(returned cancelled)))
          (check-equal? '(returned (whole)) (second-ended)))))))

(test "a quit of the task that waits stops its request"
  (on-both
    (lambda (s)
      (let ([task (spawn-task (lambda (restore) (restore (lambda () (database/session:call s #f (running (endless s)))))))])
        (state-is s 'busy)
        (cancel-task task 'quit)
        (let-values ([(how detail) (join-task task)]) (check-equal? '(cancelled quit) (list how detail)))
        (state-is s 'ready)))))

(define (recording-states s thunk)
  (let ([states '()])
    (define (note! session) (when (eq? session s) (set! states (cons (database/session:state s) states))))
    (hooks:add! database/session:changed note!)
    (thunk)
    (test-runner:wait-for-batch)
    (hooks:remove! database/session:changed note!)
    (reverse states)))

(test "work that leaves a transaction behind does not hold up the next, where the session is not for typed SQL"
  (let ([p (database/session:make "rows" postgres-driver (lambda (failure) (make-opening (database-test/server:settings "busy") 'rows #f #f)))] [s (sqlite-session)] [sql (postgres-session)])
    (for-each
      (lambda (session)
        (check-raises failure? (database/session:call session #f (lambda (link tell) (link-run link "begin") (link-run link "select nonsense from nowhere"))))
        (check-equal? "1" (format "~a" (one-value session "select 1")))
        (check-equal? 'idle (database/session:call session #f (lambda (link tell) (link-transaction link)))))
      (list p s))
    (check-raises failure? (database/session:call sql #f (lambda (link tell) (link-run link "begin") (link-run link "select nonsense from nowhere"))))
    (check-equal? 'failed (database/session:call sql #f (lambda (link tell) (link-transaction link))))
    (for-each database/session:close! (list p s sql))))

(test "given up as its statement starts, a session is lost all the same"
  (on-both
    (lambda (s)
      (do ([i 0 (+ i 1)]) ((= i (if (string=? "file" (database/session:name s)) 300 20)))
        (one-value s "select 1")
        (let-values ([(request ending) (started s #f (running (endless s)))])
          (state-is s 'busy)
          (when (odd? i) (timers:sleep 0.0002))
          (check-compare < (seconds (lambda () (database/session:abandon! s) (state-is s 'lost))) 2)
          (check-equal? 'lost (car (ending))))
        (database/session:reopen! s)))))

(define (watched-file name) (let ([path (string-append (getenv "HOME") "/" name)]) (database-test/server:make-sqlite! path "create table t (x)" "insert into t values (1)") path))

(define (file-session path . idle)
  (apply database/session:make path sqlite-driver (lambda (failure) (make-opening (list (cons "path" path)) 'rows #f #f)) idle))

(define (reads-of s) (one-value s "select count(*) from t"))

(define (ended-with s) (let-values ([(request ending) (started s #f (running "select 1"))]) (let ([e (ending)]) (if (failure? (cadr e)) (list (car e) (failure-message (cadr e))) e))))

(test "a file replaced or deleted while it is open makes its session lost, at the next request or by itself"
  (let* ([path (watched-file "watched.db")] [other (watched-file "other.db")] [s (file-session path)] [idle (file-session path 1)])
    (database-test/server:make-sqlite! other "create table t (x)" "insert into t values (1), (2)")
    (check-equal? '(1 1) (map reads-of (list s idle)))
    (rename-file other path)
    (check-equal? (list 'lost (format "the file ~a was replaced by another" path)) (ended-with s))
    (state-is idle 'lost)
    (for-each database/session:reopen! (list s idle))
    (check-equal? '(2 2) (map reads-of (list s idle)))
    (delete-file path)
    (check-equal? (list 'lost (format "the file ~a is not there any more" path)) (ended-with s))
    (state-is idle 'lost)
    (database/session:reopen! s)
    (check-equal? (list 'lost (format "there is no file ~a" path)) (ended-with s))
    (check-equal? 'missing (failure-kind (database/session:why s)))
    (for-each database/session:close! (list s idle))))

(test "a file reached by a link is followed to where the link leads, then and later"
  (let* ([a (watched-file "a.db")] [b (watched-file "b.db")] [path (string-append (getenv "HOME") "/link.db")])
    (define (link-to! target) (processes:run "ln" (list "-sfn" target path)))
    (link-to! a)
    (let ([s (file-session path)])
      (check-equal? '(1 1) (list (reads-of s) (reads-of s)))
      (link-to! b)
      (check-equal? (format "the file ~a was replaced by another" path) (cadr (ended-with s)))
      (database/session:close! s))))

(test "another connection's change to a file is told once, and the session's own is not"
  (let* ([path (watched-file "shared.db")] [s (file-session path 1)] [writer (file-session path)] [told 0])
    (define (note! session) (when (eq? session s) (set! told (+ told 1))))
    (hooks:add! database/session:data-changed note!)
    (reads-of s)
    (database/session:call s #f (running "insert into t values (3)"))
    (reads-of s)
    (test-runner:wait-for-batch)
    (check-equal? 0 told)
    (database/session:call writer #f (running "insert into t values (4)"))
    (test-runner:wait-until (lambda () (= told 1)))
    (check-equal? 3 (reads-of s))
    (database/session:call writer #f (running "insert into t values (5)"))
    (reads-of s)
    (test-runner:wait-until (lambda () (= told 2)))
    (hooks:remove! database/session:data-changed note!)
    (for-each database/session:close! (list s writer))))

(define (backend s) (one-value s "select pg_backend_pid()"))

(define (terminate! pid) (database-test/server:psql "postgres" (format "select pg_terminate_backend(~a)" pid)))

(test "a connection lost while idle is noticed without a request, told once, and made again only when asked"
  (let* ([s (postgres-session 1)] [pid (backend s)])
    (database/session:call s #f (running "create temp table kept (x int)"))
    (let ([states (recording-states s (lambda () (terminate! pid) (state-is s 'lost)))])
      (check-equal? 1 (length (filter (lambda (state) (eq? state 'lost)) states))))
    (check-equal? 'lost (failure-kind (database/session:why s)))
    (check-equal? "terminating connection due to administrator command" (failure-message (database/session:why s)))
    (check-raises failure? (one-value s "select 1"))
    (database/session:reopen! s)
    (check-equal? "1" (one-value s "select 1"))
    (database/session:close! s)))

(test "a connection lost under a request ends it and those behind it, and is told once"
  (let* ([s (postgres-session)] [pid (backend s)] [first #f] [second #f])
    (let ([states (recording-states s
                    (lambda ()
                      (let-values ([(a a-ended) (started s #f (running "select pg_sleep(600)"))] [(b b-ended) (started s #f (running "select 1"))])
                        (terminate! pid)
                        (set! first (a-ended))
                        (set! second (b-ended)))))])
      (check-equal? '(lost lost) (list (car first) (car second)))
      (check-equal? 1 (length (filter (lambda (state) (eq? state 'lost)) states))))
    (database/session:close! s)))

(test "given up, a connection is lost at once, and what the server says after that is not waited for"
  (on-both
    (lambda (s)
      (let-values ([(request ending) (started s #f (running (endless s)))])
        (state-is s 'busy)
        (database/session:abandon! s)
        (check-equal? 'lost (car (ending)))
        (state-is s 'lost)
        (database/session:reopen! s)
        (check-equal? "1" (format "~a" (one-value s "select 1")))))))

(test "a write whose session is closed is stopped at the server, and none of it stays"
  (let* ([s (postgres-session)] [pid (backend s)])
    (let-values ([(request ending) (started s #f (running "update slow set n = 1 where pg_sleep(0.05) is not null"))])
      (timers:sleep 0.4)
      (database/session:close! s)
      (check-equal? '(cancelled closed) (ending))
      (database/session:wait-closed s)
      (check-equal? "0\n" (database-test/server:psql "busy" (format "select count(*) from pg_stat_activity where pid = ~a" pid)))
      (check-equal? "0\n" (database-test/server:psql "busy" "select count(*) from slow where n = 1"))
      (check-equal? '(cancelled closed) (let-values ([(late late-ended) (started s #f (running "select 1"))]) (late-ended))))))

(define (signal! pid name) (processes:run "kill" (list (string-append "-" name) pid)))

(test "a server that does not answer holds closing up for two seconds, and the main thread not at all"
  (let* ([s (postgres-session)] [pid (backend s)])
    (let-values ([(request ending) (started s #f (running "select pg_sleep(600)"))])
      (state-is s 'busy)
      (signal! pid "STOP")
      (check-compare < (seconds (lambda () (database/session:close! s))) 0.1)
      (check-compare < (seconds (lambda () (database/session:wait-closed s))) 5)
      (check (memq (car (ending)) '(lost cancelled)))
      (signal! pid "KILL")
      (timers:sleep 0.5))))

(test "an idle session closes when it holds nothing, and opens again by itself"
  ;; The server starts anew after a backend is killed, and refuses until it has.
  (test-runner:wait-until (lambda () (guard (c [(error? c) #f]) (string=? "1\n" (database-test/server:psql "busy" "select 1")))))
  (let ([s (postgres-session 1)])
    (define (count-backends) (database-test/server:psql "postgres" "select count(*) from pg_stat_activity where datname = 'busy'"))
    (one-value s "select 1")
    (check-equal? "1\n" (count-backends))
    (state-is s 'closed)
    (test-runner:wait-until (lambda () (string=? "0\n" (count-backends))))
    (for-each
      (lambda (making ending)
        (database/session:call s #f (running making))
        (timers:sleep 2.5)
        (check-equal? (list making 'ready) (list making (database/session:state s)))
        (database/session:call s #f (running ending))
        (state-is s 'closed))
      '("begin" "create temp table held (x int)" "set work_mem = '77MB'" "listen something" "select pg_advisory_lock(7)" "prepare q as select 1")
      '("rollback" "drop table held" "set work_mem to default" "unlisten *" "select pg_advisory_unlock(7)" "deallocate q"))
    (database/session:close! s)))

(test "the main thread goes on while a session connects, runs and stops"
  (let* ([s (postgres-session)] [longest 0] [going? #t]
         [ticker (spawn-task (lambda (restore)
                               (let loop ([last (current-time 'time-monotonic)])
                                 (when going?
                                   (timers:sleep 0.005)
                                   (let ([now (current-time 'time-monotonic)])
                                     (set! longest (max longest (/ (time-nanosecond (time-difference now last)) 1e6)))
                                     (loop now))))))])
    (let-values ([(request ending) (started s #f (lambda (link tell) (link-query link "select repeat('x', 1000) from generate_series(1, 100000)") (link-run link "select pg_sleep(600)")))])
      (timers:sleep 1)
      (database/session:cancel! request)
      (ending))
    (set! going? #f)
    (join-task ticker)
    (check-compare < longest 200)
    (database/session:close! s)))

(test "the session that holds a lock another waits for can be told by its server process"
  (let ([holder (postgres-session)] [waiter (postgres-session)])
    (database/session:call holder #f (lambda (link tell) (link-run link "begin") (link-run link "update slow set n = 5 where id = 1")))
    (one-value waiter "select 1")
    (let-values ([(request ending) (started waiter #f (running "update slow set n = 6 where id = 1"))])
      (define (process s) (cdr (assq 'process (database/session:about s))))
      (define (blockers) (database-test/server:psql "busy" (format "select pg_blocking_pids(~a)" (process waiter))))
      (test-runner:wait-until (lambda () (string=? (format "{~a}\n" (process holder)) (blockers))) blockers)
      (database/session:cancel! request)
      (ending))
    (for-each database/session:close! (list holder waiter))))

(test "sessions that come and go leave no task and no connection behind"
  (define (backends) (database-test/server:psql "postgres" "select count(*) from pg_stat_activity where datname = 'busy'"))
  (test-runner:wait-until (lambda () (string=? "0\n" (backends))))
  (let ([before (length (live-tasks))])
    (do ([i 0 (+ i 1)]) ((= i 40))
      (let ([s (if (even? i) (postgres-session) (sqlite-session))])
        (database/session:start! s #f (running (endless s)) (lambda (how detail) (void)))
        (case (mod i 5) [(0) (void)] [(1) (timers:sleep 0.002)] [(2) (state-is s 'busy)] [(3) (state-is s 'busy) (database/session:stop! s)] [else (state-is s 'busy) (database/session:abandon! s)])
        (database/session:close! s)))
    (test-runner:wait-until (lambda () (<= (length (live-tasks)) before)) (lambda () (list before (length (live-tasks)))))
    (test-runner:wait-until (lambda () (string=? "0\n" (backends))) backends)))

(test "leaving Tuna ends its sessions, a running write among them"
  (let ([home (string-append (getenv "HOME") "/leaving")])
    (test-runner:make-home! home)
    (call-with-output-file (string-append home "/server") (lambda (p) (write database-test/server:folder p)))
    (let-values ([(status errors) (test-runner:run-file "sessions/leaving.ss" home)])
      (check-equal? '(0 "") (list status errors)))
    (check-equal? "0\n" (database-test/server:psql "postgres" "select count(*) from pg_stat_activity where datname = 'busy'"))
    (check-equal? "0\n" (database-test/server:psql "busy" "select count(*) from slow where n = 2"))))
