#!tuna
(plugin (database-test listener))
(import (net) (net tcp))

;; got holds the user and the password of each it was given, asked how many
;; times it asked for one, and offered how many times it was itself asked
;; to encrypt.
(define-record-type listener (sealed #t) (fields port socket lock (mutable got) (mutable asked) (mutable offered)))

(define (%read-u32 port) (let ([b (get-bytevector-n port 4)]) (and (bytevector? b) (fx= 4 (bytevector-length b)) (bytevector-u32-ref b 0 (endianness big)))))

(define (%message type . parts)
  (let* ([body (apply append (map (lambda (p) (if (string? p) (append (bytevector->u8-list (string->utf8 p)) '(0)) p)) parts))] [size (make-bytevector 4)])
    (bytevector-u32-set! size 0 (fx+ 4 (length body)) (endianness big))
    (u8-list->bytevector (append (list (char->integer type)) (bytevector->u8-list size) body))))

(define (%texts bytes)
  (let loop ([bytes (bytevector->u8-list bytes)] [text '()] [texts '()])
    (cond
      [(null? bytes) (reverse texts)]
      [(fx= 0 (car bytes)) (loop (cdr bytes) '() (cons (utf8->string (u8-list->bytevector (reverse text))) texts))]
      [else (loop (cdr bytes) (cons (car bytes) text) texts)])))

(define (%serve! l in out)
  (define (say! bytes) (put-bytevector out bytes) (flush-output-port out))
  (let start ()
    (let* ([size (%read-u32 in)] [code (and size (%read-u32 in))])
      (cond
        [(not code) (void)]
        ;; It asks to encrypt first.
        [(fx= size 8) (with-mutex (listener-lock l) (listener-offered-set! l (fx+ 1 (listener-offered l)))) (say! (string->utf8 "N")) (start)]
        [(not (fx= 3 (fxsrl code 16))) (get-bytevector-n in (fx- size 8)) (say! (%message #\E '(83) "FATAL" '(67) "0A000" '(77) "protocol" '(0)))]
        [else
         (let* ([settings (%texts (get-bytevector-n in (fx- size 8)))] [user (cond [(member "user" settings) => cadr] [else #f])])
           (with-mutex (listener-lock l) (listener-asked-set! l (fx+ 1 (listener-asked l))))
           (say! (%message #\R '(0 0 0 3)))
           (when (eqv? (char->integer #\p) (get-u8 in))
             (let ([password (car (%texts (get-bytevector-n in (fx- (%read-u32 in) 4))))])
               (with-mutex (listener-lock l) (listener-got-set! l (append (listener-got l) (list (list user password)))))
               (say! (%message #\E '(83) "FATAL" '(67) "28P01" '(77) "wrong password" '(0))))))]))))

(define (listen!)
  (let ([socket (tcp-listen "127.0.0.1" 0)])
    (let-values ([(host port) (tcp-socket-address socket)])
      (let ([l (make-listener port socket (make-mutex) '() 0 0)])
        (fork-task
          (lambda (restore)
            (guard (c [(i/o-error? c) (void)])
              (let accept ()
                (let ([s (socket-accept socket)])
                  (fork-task
                    (lambda (restore)
                      (guard (c [(i/o-error? c) (void)]) (%serve! l (socket-input-port s) (socket-output-port s)))
                      (socket-close! s)))
                  (accept))))))
        l))))

(define (forget! l) (with-mutex (listener-lock l) (listener-got-set! l '()) (listener-asked-set! l 0) (listener-offered-set! l 0)))

;; A thread that waits here holds up the end of the test.
(define (close! l) (socket-close! (listener-socket l)))
