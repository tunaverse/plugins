#!tuna
(plugin (database-test relay))
(import (net) (net tcp) (net unix) (database-test server))

;; Stands between a client and the test's PostgreSQL. how is what happens
;; to the next statement with commit in it: it is passed on, or with answer
;; its answer is lost, with stall that is so and the client's connection
;; stays up, with last nothing is let through any more, with request it is
;; lost itself, and with both that is so and the server hears of nothing.
;; open? is whether anything is let through.
(define-record-type relay (sealed #t) (fields port socket (mutable how) (mutable open?)))

(define (%commits? bytes)
  (let* ([text (string->utf8 "commit")] [n (bytevector-length text)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (bytevector-length bytes))
           (or (let same ([j 0]) (or (fx= j n) (and (fx= (bytevector-u8-ref bytes (fx+ i j)) (bytevector-u8-ref text j)) (same (fx+ j 1))))) (loop (fx+ i 1)))))))

;; Each side can be the first to end.
(define (%shut! socket) (guard (c [#t (void)]) (socket-shutdown! socket)))

(define (%serve! r client)
  (let* ([server (unix-connect (string-append database-test/server:folder "/.s.PGSQL.5432"))] [cut? #f] [in (socket-input-port client)] [to-server (socket-output-port server)] [out (socket-output-port client)] [from-server (socket-input-port server)])
    (define (pass! bytes port) (put-bytevector port bytes) (flush-output-port port))
    (define back
      (fork-task
        (lambda (restore)
          (guard (c [(i/o-error? c) (void)])
            (let loop ()
              (let ([bytes (get-bytevector-some from-server)])
                (unless (eof-object? bytes) (unless cut? (pass! bytes out)) (loop)))))
          (%shut! client))))
    (guard (c [(i/o-error? c) (void)])
      (let loop ()
        (let ([bytes (get-bytevector-some in)])
          (cond
            [(or (eof-object? bytes) (not (relay-open? r))) (void)]
            [(and (relay-how r) (%commits? bytes))
             (let ([how (relay-how r)])
               (when (eq? how 'last) (relay-open?-set! r #f))
               (relay-how-set! r #f)
               (set! cut? #t)
               (when (memq how '(answer last)) (pass! bytes to-server) (socket-shutdown-output! server) (join-task back))
               (when (eq? how 'stall) (pass! bytes to-server) (get-bytevector-some in) (socket-shutdown-output! server) (join-task back))
               (%shut! client)
               (when (eq? how 'both) (get-bytevector-some from-server)))]
            [else (pass! bytes to-server) (loop)]))))
    (for-each (lambda (s) (%shut! s) (socket-close! s)) (list server client))))

(define (start-relay!)
  (let ([socket (tcp-listen "127.0.0.1" 0)])
    (let-values ([(host port) (tcp-socket-address socket)])
      (let ([r (make-relay port socket #f #t)])
        (fork-task
          (lambda (restore)
            (guard (c [(i/o-error? c) (void)])
              (let accept ()
                (let ([s (socket-accept socket)])
                  (if (relay-open? r) (fork-task (lambda (restore) (%serve! r s))) (socket-close! s))
                  (accept))))))
        r))))

(define (relay-settings r database)
  (list (cons "host" "127.0.0.1") (cons "port" (number->string (relay-port r))) (cons "user" "tester") (cons "dbname" database) (cons "sslmode" "disable") (cons "gssencmode" "disable")))

;; A thread that waits here holds up the end of the test.
(define (stop-relay! r) (socket-close! (relay-socket r)))
