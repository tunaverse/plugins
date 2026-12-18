(define-values (libraries config record) (apply values (list-head (command-line-arguments) 3)))

(define mode (list-tail (command-line-arguments) 3))

(library-directories (call-with-input-file libraries read))

(import (json-rpc framing) (json-rpc) (json) (net) (net tcp))

;; Two servers of one name run at once, as one per module root, and one's
;; long line can be split by the other's writes, so each process, and each
;; connection to a listening one, claims a record of its own, numbered in
;; the order they start.
(define claiming (make-mutex))

(define (claim-record)
  (with-mutex claiming
    (let claim ([n 1])
      (let ([path (format "~a.~a" record n)])
        (guard (c [(i/o-file-already-exists-error? c) (claim (+ n 1))])
          (close-port (open-file-output-port path))
          path)))))

(define (settings)
  (if (file-exists? config) (call-with-input-file config read) '()))

(define (setting key default)
  (let ([e (assq key (settings))]) (if e (cdr e) default)))

(define (ref object key)
  (let ([pair (and (list? object) (assoc key object))]) (and pair (cdr pair))))

(define (frame-of message) (body->frame (json-rpc-message->bytevector message)))

(define (pause! s)
  (sleep (make-time 'time-duration (exact (floor (* 1000000000 (- s (floor s))))) (exact (floor s)))))

(define (serve in out end!)
  (define own-record (claim-record))
  (define (note! text)
    (call-with-port (open-file-output-port own-record (file-options no-fail no-truncate append)
                      (buffer-mode block) (native-transcoder))
      (lambda (p) (put-string p text) (newline p))))
  (define (write-bytes! bytes)
    (put-bytevector out bytes)
    (flush-output-port out))
  (define (send! message) (write-bytes! (frame-of message)))
  (define (read-message)
    (let ([body (read-frame in)])
      (and (not (eof-object? body))
           (begin
             (note! (utf8->string body))
             (bytevector->json-rpc-message body)))))
  ;; An answer held until the test releases it, so the test acts while
  ;; the request waits however slow the machine is.
  (define held '())
  (call/1cc
    (lambda (stop)
      (define (finish! status) (end! status) (stop (void)))
      (define (answer! id method)
        (let* ([found (assoc method (setting 'responses '()))] [result (if found (cdr found) 'null)])
          (cond
            [(and (pair? result) (eq? (car result) 'delay))
             (pause! (cadr result))
             (send! (make-json-rpc-response id (caddr result)))]
            [(and (pair? result) (eq? (car result) 'hold))
             (set! held (append held (list (list (cadr result) id (caddr result)))))]
            [(and (pair? result) (eq? (car result) 'hang-up))
             (let* ([frame (frame-of (make-json-rpc-response id 'null))] [half (make-bytevector (quotient (bytevector-length frame) 2))])
               (bytevector-copy! frame 0 half 0 (bytevector-length half))
               (write-bytes! half)
               (finish! 0))]
            [else (send! (make-json-rpc-response id result))])))
      (define (send-after! method)
        (let ([found (assoc method (setting 'after '()))])
          (when found
            (for-each (lambda (m) (send! (json->json-rpc-message m))) (cdr found)))))
      ;; The frames go out as one write, or a byte to a write, so the client
      ;; reads several messages in one piece, or one message in many.
      (define (send-frames! messages together?)
        (let ([bytes (call-with-bytevector-output-port
                       (lambda (p) (for-each (lambda (m) (put-bytevector p (frame-of (json->json-rpc-message m)))) messages)))])
          (if together?
              (write-bytes! bytes)
              (do ([i 0 (+ i 1)]) ((= i (bytevector-length bytes)))
                (write-bytes! (bytevector (bytevector-u8-ref bytes i)))))))
      (define (act! m)
        (cond
          [(json-rpc-request? m)
           (let ([id (json-rpc-request-id m)] [method (json-rpc-request-method m)])
             (cond
               ;; An initialize never answered leaves a test as long as it
               ;; needs while a connection initializes.
               [(and (string=? method "initialize") (setting 'unanswered-initialize #f)) (void)]
               [(string=? method "initialize")
                (let ([result (list (cons "capabilities" (setting 'capabilities '()))
                                    (cons "serverInfo" (list (cons "name" (setting 'name "fake")))))]
                      [key (setting 'held-initialize #f)])
                  (if key
                      (set! held (append held (list (list key id result))))
                      (send! (make-json-rpc-response id result))))]
               [(string=? method "fake/directory") (send! (make-json-rpc-response id (current-directory)))]
               [else (answer! id method)])
             (send-after! method))]
          [(json-rpc-notification? m)
           (let ([method (json-rpc-notification-method m)] [params (json-rpc-notification-params m)])
             (cond
               [(string=? method "exit") (finish! 0)]
               [(string=? method "fake/send") (send! (json->json-rpc-message (ref params "message")))]
               [(string=? method "fake/send-frames")
                (send-frames! (vector->list (ref params "messages")) (eq? (ref params "together") #t))]
               [(string=? method "fake/crash") (finish! 3)]
               [(string=? method "fake/release")
                (let-values ([(released kept) (partition (lambda (h) (equal? (car h) (ref params "key"))) held)])
                  (set! held kept)
                  (for-each (lambda (h) (send! (make-json-rpc-response (cadr h) (caddr h)))) released))]
               [(string=? method "fake/stderr")
                (put-string (current-error-port) (string-append (ref params "line") "\n"))
                (flush-output-port (current-error-port))]
               [else (send-after! method)]))]
          [else (void)]))
      (let loop ()
        (let ([m (read-message)])
          (if m
              (begin (act! m) (loop))
              ;; Recorded for a client by TCP, so a test knows that no
              ;; message the client sent before it closed is still to come.
              (unless (null? mode) (note! "{\"jsonrpc\":\"2.0\",\"method\":\"fake/ended\"}"))))))))

(define (say! text)
  (put-string (current-output-port) text)
  (newline (current-output-port))
  (flush-output-port (current-output-port)))

;; Ending a client's connection here is losing it there; the listener
;; serves on, as a server others share does.
(define (serve-socket s)
  (let ([in (socket-input-port s)] [out (socket-output-port s)])
    (guard (c [(i/o-error? c) (void)])
      (serve in out (lambda (status) (socket-shutdown! s))))
    (guard (c [(i/o-error? c) (clear-output-port out)]) (close-port out))
    (close-port in)
    (socket-close! s)))

;; The test that started this server ends it by closing its standard
;; input, as its Tuna's exit does too.
(define (serve-until-told listener)
  (fork-thread
    (lambda ()
      (let loop ()
        (let ([s (socket-accept listener)])
          (fork-thread (lambda () (serve-socket s)))
          (loop)))))
  (get-u8 (standard-input-port))
  (exit 0))

;; With every place in its backlog taken by a connection it never
;; accepts, the system drops the next one's handshake, so a client's
;; connect waits until its own deadline.
;; macOS's listen took 64 connections and more with a backlog of 0, so
;; the backlog is 1. A connect slowed by a loaded machine also times out,
;; so the queue counts as full only once it has taken the backlog, which
;; macOS takes exactly and Linux one past, and two connects in a row time
;; out.
(define backlog 1)

(define (fill-backlog host)
  (let ([listener (tcp-bind host 0)])
    (socket-listen! listener backlog)
    (let-values ([(address port) (tcp-socket-address listener)])
      (define (try) (guard (c [(socket-error? c) (socket-error-errno c)]) (tcp-connect host port 0.2)))
      (let ([held (let fill ([held '()] [tries 0])
                    (if (= tries 64)
                        (begin (say! "none") held)
                        (let ([s (try)])
                          (cond
                            [(socket? s) (fill (cons s held) (+ tries 1))]
                            [(not (eq? s 'etimedout)) (say! "none") held]
                            [(< (length held) backlog) (fill held (+ tries 1))]
                            [else
                             (let ([again (try)])
                               (cond
                                 [(socket? again) (fill (cons again held) (+ tries 1))]
                                 [(eq? again 'etimedout) (say! (number->string port)) held]
                                 [else (say! "none") held]))]))))])
        (get-u8 (standard-input-port))
        (for-each socket-close! (cons listener held))
        (exit 0)))))

(cond
  [(null? mode) (serve (standard-input-port) (standard-output-port) exit)]
  [(string=? (car mode) "listen")
   (let ([listener (guard (c [(socket-error? c) #f]) (tcp-listen (cadr mode) 0))])
     (if listener
         (let-values ([(address port) (tcp-socket-address listener)])
           (say! (number->string port))
           (serve-until-told listener))
         (say! "none")))]
  [(string=? (car mode) "full") (fill-backlog (cadr mode))])
