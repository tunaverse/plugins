#!tuna
(import (json) (haml)
        (only (host) af-inet sock-stream sol-socket so-reuseaddr so-nosigpipe msg-nosignal shut-rdwr eintr
              sockaddr-in-size sockaddr-in-length sockaddr-in-family sockaddr-in-family-size sockaddr-in-port
              sockaddr-in-addr))

;; The client's threads are its own, not those of the code that calls it,
;; so exit stops them after its exit action has shut its connections down.
(define %self (current-owner))

(define (%fork proc) (call-as-owner %self (lambda () (fork-task proc))))

;; The client works on threads of its own, since code on the main thread
;; must not wait on the network.
(module (request request-in-batch response-status response-header response-body open-page page-id page-sxml
         page-connect! page-close! page-send! page-send-numbered! send-items page-send-all! page-send-range!
         page-send-report! send-posts page-inputs note-inputs! page-seq
         page-confirm! page-applied-set! page-goodbye! page-next page-connect-and-next! heartbeats-seen
         occupy-port! unused-port target-port target-address source-address set-port-source! percent-encode-all
         flood auto-confirm open-raw-stream raw-stream-encoding raw-stream-next raw-stream-close!
         shut-down-connections! attribute children tagged)

  (define c-socket (begin (load-shared-object #f) (foreign-procedure "socket" (int int int) int)))
  (define c-connect (foreign-procedure __collect_safe "connect" (int u8* int) int))
  (define c-send (foreign-procedure __collect_safe __errno "send" (int u8* size_t int) ssize_t))
  (define c-recv (foreign-procedure __collect_safe __errno "recv" (int u8* size_t int) ssize_t))
  (define c-shutdown (foreign-procedure "shutdown" (int int) int))
  (define c-close (foreign-procedure "close" (int) int))

  ;; Waits on its own thread, so that the main thread goes on running
  ;; tasks; the value, or the raise, comes back in the task.
  (define (off-main-thread thunk)
    (suspend
      (lambda (resume)
        (%fork (lambda (restore) (resume (guard (e [#t (lambda () (raise e))])
                      (let ([v (thunk)]) (lambda () v)))))))))

  (define-record-type connection
    (fields fd buffer (mutable start) (mutable end)))

  (define target-port (make-thread-parameter #f))

  (define address-of
    (case-lambda
      [(port) (address-of "127.0.0.1" port)]
      [(host port)
       (let ([address (make-immobile-bytevector sockaddr-in-size 0)])
         (when sockaddr-in-length (bytevector-u8-set! address sockaddr-in-length sockaddr-in-size))
         (if (fx= sockaddr-in-family-size 1)
             (bytevector-u8-set! address sockaddr-in-family af-inet)
             (bytevector-u16-native-set! address sockaddr-in-family af-inet))
         (bytevector-u16-set! address sockaddr-in-port port (endianness big))
         (for-each (lambda (i part) (bytevector-u8-set! address (fx+ sockaddr-in-addr i) (string->number part)))
                   '(0 1 2 3) (split host #\.))
         address)]))

  (define target-address (make-thread-parameter "127.0.0.1"))

  (define source-address (make-thread-parameter #f))

  (define c-bind (foreign-procedure "bind" (int u8* int) int))
  (define c-listen (foreign-procedure "listen" (int int) int))

  (define c-setsockopt (foreign-procedure "setsockopt" (int int int u8* int) int))

  (define (set-option! fd option)
    (let ([one (make-bytevector 4 0)])
      (bytevector-s32-native-set! one 0 1)
      (c-setsockopt fd sol-socket option one 4)))

  (define (reuse-address! fd) (set-option! fd so-reuseaddr))

  ;; A send to a peer that has gone raises SIGPIPE, which would end the
  ;; test's Tuna, unless the send or, where sends cannot say so, the
  ;; socket says not to.
  (define (new-socket)
    (let ([fd (c-socket af-inet sock-stream 0)])
      (when so-nosigpipe (set-option! fd so-nosigpipe))
      fd))

  ;; Without SO_REUSEADDR the bind fails on a port that unused-port holds.
  (define (occupy-port! port)
    (let ([fd (new-socket)])
      (reuse-address! fd)
      (unless (and (fx= 0 (c-bind fd (address-of port) sockaddr-in-size)) (fx= 0 (c-listen fd 1)))
        (error 'http "cannot listen" port))
      fd))

  (define c-getsockname (foreign-procedure "getsockname" (int u8* u8*) int))

  ;; Asked of every address, so the port is free on 127.0.0.2 too, where
  ;; the proxy's tests listen. The socket stays bound, so that no other
  ;; process takes the port before Tuna listens on it; SO_REUSEADDR, which
  ;; Tuna's listener also sets, lets the two share it while this one does
  ;; not listen.
  (define (unused-port)
    (let ([fd (new-socket)] [address (address-of "0.0.0.0" 0)] [size (make-bytevector 4)])
      (bytevector-u32-native-set! size 0 sockaddr-in-size)
      (reuse-address! fd)
      (let ([found? (and (fx= 0 (c-bind fd address sockaddr-in-size)) (fx= 0 (c-getsockname fd address size)))])
        (unless found?
          (c-close fd)
          (error 'http "cannot find an unused port"))
        (bytevector-u16-ref address sockaddr-in-port (endianness big)))))

  ;; Read on the calling thread, since a thread starts without its
  ;; creator's parameter bindings.
  (define (server-port) (or (target-port) (port-source)))

  (define port-source #f)

  (define (set-port-source! source) (set! port-source source))

  (define connect
    (case-lambda
      [(port) (connect port "127.0.0.1" #f)]
      [(port to from)
       (let ([fd (new-socket)])
         (unless (or (not from) (fx= 0 (c-bind fd (address-of from 0) sockaddr-in-size)))
           (c-close fd)
           (error 'http "cannot bind" from))
         (connect-socket fd port to))]))

  (define (connect-socket fd port to)
    (let ([address (address-of to port)])
      (unless (fx= 0 (c-connect fd address sockaddr-in-size))
        (c-close fd)
        (error 'http "cannot connect" port))
      (let ([c (make-connection fd (make-immobile-bytevector 65536) 0 0)])
        (with-mutex open-connections-mutex (hashtable-set! open-connections c #t))
        c)))

  ;; A connection is closed under the mutex, so a shutdown never reaches
  ;; its descriptor once another file may have the same number.
  (define open-connections (make-eq-hashtable))
  (define open-connections-mutex (make-mutex))

  (define (close-connection! c)
    (with-mutex open-connections-mutex
      (hashtable-delete! open-connections c)
      (c-close (connection-fd c))))

  ;; A reader waits in recv, where no stop reaches it, and exit waits for
  ;; its thread; a shutdown ends the wait.
  (define (shut-down-connections!)
    (with-mutex open-connections-mutex
      (vector-for-each (lambda (c) (c-shutdown (connection-fd c) shut-rdwr)) (hashtable-keys open-connections))))

  ;; The bytes are copied to where the collector does not move them, since
  ;; send runs while collections go on.
  (define (send-all c bytes)
    (let loop ([at 0])
      (when (fx< at (bytevector-length bytes))
        (let ([chunk (make-immobile-bytevector (fx- (bytevector-length bytes) at))])
          (bytevector-copy! bytes at chunk 0 (bytevector-length chunk))
          (let-values ([(n errno) (c-send (connection-fd c) chunk (bytevector-length chunk) msg-nosignal)])
            (cond
              [(fx> n 0) (loop (fx+ at n))]
              [(fx= errno eintr) (loop at)]
              [else (error 'http "cannot send")]))))))

  ;; A signal to the process can end a wait in recv early.
  (define (fill! c)
    (let ([n (let retry ()
               (let-values ([(n errno) (c-recv (connection-fd c) (connection-buffer c) (bytevector-length (connection-buffer c)) 0)])
                 (if (and (fx< n 0) (fx= errno eintr)) (retry) n)))])
      (connection-start-set! c 0)
      (connection-end-set! c (fxmax n 0))
      (fx> n 0)))

  (define (read-u8 c)
    (if (or (fx< (connection-start c) (connection-end c)) (fill! c))
        (let ([b (bytevector-u8-ref (connection-buffer c) (connection-start c))])
          (connection-start-set! c (fx+ (connection-start c) 1))
          b)
        (eof-object)))

  (define (read-line c)
    (let loop ([bytes '()])
      (let ([b (read-u8 c)])
        (cond
          [(eof-object? b) (if (null? bytes) b (utf8->string (u8-list->bytevector (reverse bytes))))]
          [(fx= b 10)
           (utf8->string (u8-list->bytevector (reverse (if (and (pair? bytes) (fx= (car bytes) 13)) (cdr bytes) bytes))))]
          [else (loop (cons b bytes))]))))

  (define (read-bytes c n)
    (let ([out (make-bytevector n)])
      (let loop ([i 0])
        (if (fx= i n)
            out
            (let ([b (read-u8 c)])
              (if (eof-object? b)
                  (begin (bytevector-truncate! out i) out)
                  (begin (bytevector-u8-set! out i b) (loop (fx+ i 1)))))))))

  (define (read-head c)
    (let ([status-line (read-line c)])
      (if (eof-object? status-line)
          (values #f '())
          (let loop ([headers '()])
            (let ([line (read-line c)])
              (if (or (eof-object? line) (string=? line ""))
                  (values (string->number (substring status-line 9 12)) (reverse headers))
                  (let ([colon (let find ([i 0]) (if (char=? (string-ref line i) #\:) i (find (fx+ i 1))))])
                    (loop (cons (cons (string-downcase (substring line 0 colon))
                                      (string-trim (substring line (fx+ colon 1) (string-length line))))
                                headers)))))))))

  (define (string-trim s)
    (let loop ([i 0])
      (if (and (fx< i (string-length s)) (char=? (string-ref s i) #\space))
          (loop (fx+ i 1))
          (substring s i (string-length s)))))

  (define (header headers name)
    (let ([h (assoc name headers)])
      (and h (cdr h))))

  (define (read-chunks c each)
    (let loop ()
      (let ([line (read-line c)])
        (unless (eof-object? line)
          (let ([n (string->number (car (split line #\;)) 16)])
            (when (and n (fx> n 0))
              (each (read-bytes c n))
              (read-line c)
              (loop)))))))

  (define (split s char)
    (let loop ([i 0] [start 0] [parts '()])
      (cond
        [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
        [(char=? (string-ref s i) char) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
        [else (loop (fx+ i 1) start parts)])))

  (define (request-bytes port method path headers body)
    (request-bytes* port method path headers body #t))

  (define (request-bytes* port method path headers body close?)
    (let ([body (cond [(string? body) (string->utf8 body)] [body body] [else #vu8()])])
      (let-values ([(p extract) (open-bytevector-output-port)])
        (put-bytevector p (string->utf8
                            (string-append
                              method " " path " HTTP/1.1\r\n"
                              (if (assoc "host" headers) "" (format "host: 127.0.0.1:~a\r\n" port))
                              (apply string-append
                                (map (lambda (h) (string-append (car h) ": " (cdr h) "\r\n")) headers))
                              (format "content-length: ~a\r\n~a\r\n" (bytevector-length body)
                                (if close? "connection: close\r\n" "")))))
        (put-bytevector p body)
        (extract))))

  (define-record-type response
    (fields status headers body))

  (define (response-header r name) (header (response-headers r) name))

  ;; A whole response; for an event stream, what came before the server
  ;; ended it, since this client asks for no keep-alive.
  (define (exchange port to from method path headers body)
    (let ([c (connect port to from)])
      (send-all c (request-bytes port method path headers body))
      (let-values ([(status response-headers) (read-head c)])
        (let ([body (cond
                      [(memv status '(204 304)) #vu8()]
                      [(equal? (header response-headers "transfer-encoding") "chunked")
                       (let-values ([(p extract) (open-bytevector-output-port)])
                         (read-chunks c (lambda (bytes) (put-bytevector p bytes)))
                         (extract))]
                      [(header response-headers "content-length")
                       => (lambda (n) (read-bytes c (string->number n)))]
                      [else (read-bytes c 0)])])
          (close-connection! c)
          (make-response status response-headers body)))))

  (define (request method path headers body)
    (let ([port (server-port)] [to (target-address)] [from (source-address)])
      (off-main-thread
        (lambda () (exchange port to from method path headers body)))))

  ;; The main thread waits for the response, so the batch it is in cannot
  ;; end before the server has answered.
  (define (request-in-batch method path headers body)
    (exchange (server-port) (target-address) (source-address) method path headers body))

  (define (read-response-body c status response-headers)
    (cond
      [(memv status '(204 304)) #vu8()]
      [(header response-headers "content-length") => (lambda (n) (read-bytes c (string->number n)))]
      [else #vu8()]))

  ;; APPLIED is the number of the last screen the page said it applied,
  ;; which each of its posts carries, as a browser page's signal does.
  ;; SEQ and REPORTS are the last numbers the page gave an input and a
  ;; report, as a browser page's two counts are.
  (define-record-type page
    (fields id (mutable seq) (mutable reports) (mutable applied) mutex arrived (mutable events) (mutable stream)
            (mutable closed?) (mutable heartbeats) sxml (mutable inputs)))

  (define (open-page)
    (let* ([sxml (html->sxml (response-body (request "GET" "/" '() #f)))]
           [signals (string->json (attribute (car (tagged sxml 'body)) "data-signals"))])
      (make-page (cdr (assoc "client" signals)) 0 0 0 (make-mutex) (make-condition) '() #f #f 0 sxml #f)))

  (define (attributes element)
    (let ([rest (cdr element)])
      (if (and (pair? rest) (pair? (car rest)) (eq? (caar rest) '\x40;)) (cdar rest) '())))

  (define (children element)
    (let ([rest (cdr element)])
      (if (and (pair? rest) (pair? (car rest)) (eq? (caar rest) '\x40;)) (cdr rest) rest)))

  (define (attribute element name)
    (let ([a (find (lambda (a) (string=? (symbol->string (car a)) name)) (attributes element))])
      (and a (cadr a))))

  (define (tagged sxml name)
    (let walk ([node sxml])
      (if (pair? node)
          (let ([inner (apply append (map walk (children node)))])
            (if (eq? (car node) name) (cons node inner) inner))
          '())))

  (define (signals page)
    (json->string (list (cons "client" (page-id page)))))

  (define (applied-signals page)
    (json->string (list (cons "client" (page-id page)) (cons "applied" (page-applied page)))))

  ;; A post is (input N AFTER ITEM) or (report R AFTER ITEM).
  (define (post-signals page post)
    (let ([input? (eq? (car post) 'input)] [item (cadddr post)])
      (json->string (list (cons "client" (page-id page)) (cons "applied" (page-applied page))
                          (cons (if input? "event" "report") (append item (list (cons (if input? "n" "r") (cadr post)))))
                          (cons "after" (caddr post))))))

  (define (event-signals page n item)
    (post-signals page (list 'input n (page-reports page) item)))

  (define (percent-encode-all s)
    (apply string-append
      (map (lambda (b) (format "%~2,'0x" b)) (bytevector->u8-list (string->utf8 s)))))

  (define (event-reader page)
    (let ([type #f] [data '()] [partial ""])
      (define (line! line)
        (cond
          [(string=? line "")
           (when type
             (with-mutex (page-mutex page)
               (page-events-set! page (append (page-events page) (list (cons type (reverse data)))))
               (condition-broadcast (page-arrived page))))
           (set! type #f)
           (set! data '())]
          [(char=? (string-ref line 0) #\:)
           (with-mutex (page-mutex page)
             (page-heartbeats-set! page (fx+ (page-heartbeats page) 1)))]
          [(and (fx>= (string-length line) 7) (string=? (substring line 0 7) "event: "))
           (set! type (substring line 7 (string-length line)))]
          [(and (fx>= (string-length line) 6) (string=? (substring line 0 6) "data: "))
           (let* ([rest (substring line 6 (string-length line))]
                  [space (let find ([i 0]) (cond [(fx= i (string-length rest)) i] [(char=? (string-ref rest i) #\space) i] [else (find (fx+ i 1))]))])
             (set! data (cons (cons (substring rest 0 space)
                                    (if (fx< space (string-length rest)) (substring rest (fx+ space 1) (string-length rest)) ""))
                              data)))]
          [else (void)]))
      (lambda (bytes)
        (let ([lines (split (string-append partial (utf8->string bytes)) #\newline)])
          (let loop ([lines lines])
            (if (null? (cdr lines))
                (set! partial (car lines))
                (begin (line! (car lines)) (loop (cdr lines)))))))))

  ;; Waits on the network, so it runs off the main thread.
  (define (open-stream! page port)
    (let ([c (connect port)])
      (send-all c (request-bytes port "GET" (string-append "/screen?datastar=" (percent-encode-all (signals page)))
                    '() #f))
      (read-head c)
      (with-mutex (page-mutex page)
        (page-stream-set! page c)
        (page-closed?-set! page #f))
      (%fork (lambda (restore) (read-chunks c (event-reader page))
          (with-mutex (page-mutex page)
            (when (eq? (page-stream page) c)
              (page-closed?-set! page #t))
            (condition-broadcast (page-arrived page)))
          (close-connection! c)))
      (void)))

  ;; Its events arrive compressed, which this client cannot read, so only
  ;; the bytes of each chunk are counted.
  (define-record-type raw-stream
    (fields connection mutex arrived encoding (mutable sizes) (mutable closed?)))

  (define (open-raw-stream page headers)
    (let ([port (server-port)])
      (off-main-thread
        (lambda ()
          (let ([c (connect port)])
            (send-all c (request-bytes port "GET" (string-append "/screen?datastar=" (percent-encode-all (signals page)))
                          headers #f))
            (let-values ([(status response-headers) (read-head c)])
              (let ([s (make-raw-stream c (make-mutex) (make-condition) (header response-headers "content-encoding") '() #f)])
                (%fork (lambda (restore) (read-chunks c
                      (lambda (bytes)
                        (with-mutex (raw-stream-mutex s)
                          (raw-stream-sizes-set! s (cons (bytevector-length bytes) (raw-stream-sizes s)))
                          (condition-broadcast (raw-stream-arrived s)))))
                    (with-mutex (raw-stream-mutex s)
                      (raw-stream-closed?-set! s #t)
                      (condition-broadcast (raw-stream-arrived s)))
                    (close-connection! c)))
                s)))))))

  ;; A screen can come in several chunks, so its bytes are those of the
  ;; chunks that arrive until none has for a tenth of a second.
  (define (raw-stream-next s)
    (off-main-thread
      (lambda ()
        (with-mutex (raw-stream-mutex s)
          (let ([until (seconds->time 5)])
            (let wait ()
              (when (and (null? (raw-stream-sizes s)) (not (raw-stream-closed? s))
                         (condition-wait (raw-stream-arrived s) (raw-stream-mutex s) until))
                (wait))))
          (let settle ()
            (let ([n (length (raw-stream-sizes s))])
              (condition-wait (raw-stream-arrived s) (raw-stream-mutex s) (seconds->time 0.1))
              (unless (fx= n (length (raw-stream-sizes s)))
                (settle))))
          (let ([total (apply + (raw-stream-sizes s))])
            (raw-stream-sizes-set! s '())
            total)))))

  (define (raw-stream-close! s)
    (c-shutdown (connection-fd (raw-stream-connection s)) shut-rdwr)
    (void))

  (define (page-connect! page)
    (let ([port (server-port)])
      (off-main-thread (lambda () (open-stream! page port)))))

  (define (seconds->time seconds)
    (let ([ns (exact (round (* seconds 1000000000)))])
      (add-duration (current-time 'time-utc)
        (make-time 'time-duration (remainder ns 1000000000) (quotient ns 1000000000)))))

  (define (take-event! page seconds)
    (let ([until (seconds->time seconds)])
      (with-mutex (page-mutex page)
        (let wait ()
          (cond
            [(pair? (page-events page))
             (let ([e (car (page-events page))])
               (page-events-set! page (cdr (page-events page)))
               e)]
            [(page-closed? page) 'closed]
            [(condition-wait (page-arrived page) (page-mutex page) until) (wait)]
            [else 'timeout])))))

  (define page-next
    (case-lambda
      [(page) (page-next page 5)]
      [(page seconds) (off-main-thread (lambda () (take-event! page seconds)))]))

  ;; Opens the stream and takes its first event on one thread, so that only
  ;; what the stream's opening makes Tuna do can send that event.
  (define (page-connect-and-next! page)
    (let ([port (server-port)])
      (off-main-thread
        (lambda ()
          (open-stream! page port)
          (take-event! page 5)))))

  (define (page-close! page)
    (let ([c (with-mutex (page-mutex page)
               (let ([c (page-stream page)])
                 (page-stream-set! page #f)
                 (page-closed?-set! page #t)
                 c))])
      (when c
        (c-shutdown (connection-fd c) shut-rdwr)
        (void))))

  (define (heartbeats-seen page)
    (with-mutex (page-mutex page) (page-heartbeats page)))

  (define (page-send-numbered! page seq item)
    (when (and (fixnum? seq) (fx> seq (page-seq page)))
      (page-seq-set! page seq))
    (response-status
      (request "POST" "/input" '(("content-type" . "application/json")) (event-signals page seq item))))

  (define (page-send! page item)
    (page-send-numbered! page (fx+ (page-seq page) 1) item))

  (define (item-bytes page seq item)
    (string->utf8 (event-signals page seq item)))

  ;; A report takes the page's next number, and says how many inputs the
  ;; page had given out.
  (define (page-send-report! page item)
    (page-reports-set! page (fx+ (page-reports page) 1))
    (response-status
      (request "POST" "/input" '(("content-type" . "application/json"))
        (post-signals page (list 'report (page-reports page) (page-seq page) item)))))

  ;; Posts sent one after another from one thread, on one connection, so
  ;; that the main thread runs none of this form's code meanwhile.
  (define (send-posts page posts)
    (for-each
      (lambda (post)
        (when (fixnum? (cadr post))
          (if (eq? (car post) 'input)
              (page-seq-set! page (fxmax (cadr post) (page-seq page)))
              (page-reports-set! page (fxmax (cadr post) (page-reports page))))))
      posts)
    (let ([port (server-port)] [bodies (map (lambda (post) (string->utf8 (post-signals page post))) posts)])
      (off-main-thread
        (lambda ()
          (let ([c (connect port)])
            (let ([statuses
                   (let loop ([bodies bodies])
                     (if (null? bodies)
                         '()
                         (begin
                           (send-all c (request-bytes* port "POST" "/input" '(("content-type" . "application/json"))
                                         (car bodies) #f))
                           (let-values ([(status headers) (read-head c)])
                             (read-response-body c status headers)
                             (cons status (loop (cdr bodies)))))))])
              (close-connection! c)
              statuses))))))

  ;; The page's count of inputs is left to the caller, who may send a
  ;; number again or one that is no number.
  (define (send-items page numbered)
    (let ([seq (page-seq page)])
      (let ([statuses (send-posts page (map (lambda (n) (list 'input (car n) (page-reports page) (cdr n))) numbered))])
        (page-seq-set! page seq)
        statuses)))

  ;; What the last screen taken told of the page's inputs: the input up
  ;; to which all have ended, and the runs it told of, each its first,
  ;; its last and its outcome.
  (define (note-inputs! page e)
    (when (pair? e)
      (let ([text (let ([d (assoc "elements" (cdr e))]) (and d (cdr d)))])
        (when text
          (let ([mains (tagged (html->sxml text) 'main)])
            (when (pair? mains)
              (let ([told (string->json (attribute (car mains) "data-inputs"))])
                (page-inputs-set! page
                  (list (vector-ref told 0)
                        (map (lambda (r) (list (vector-ref r 0) (vector-ref r 1) (string->symbol (vector-ref r 2))))
                             (vector->list (vector-ref told 1)))))))))))
    e)

  (define (number-items! page items)
    (let ([first (fx+ (page-seq page) 1)])
      (page-seq-set! page (fx+ (page-seq page) (length items)))
      (map (lambda (i item) (cons (fx+ first i) item)) (iota (length items)) items)))

  (define (page-send-all! page items)
    (send-items page (number-items! page items)))

  (define (page-send-range! page from to item)
    (page-seq-set! page (fxmax (page-seq page) to))
    (let ([statuses (send-items page (map (lambda (i) (cons (fx+ from i) item)) (iota (fx+ (fx- to from) 1))))])
      (length statuses)))

  ;; Each page's items 1 to n, from several threads at once, each sending
  ;; every third item on a connection of its own, in windows of five sent
  ;; in reverse, so that items arrive out of order and interleaved.
  (define (flood pages n)
    (for-each (lambda (page) (page-seq-set! page (fxmax n (page-seq page)))) pages)
    (let ([port (server-port)] [threads 3])
      (off-main-thread
        (lambda ()
          (let ([m (make-mutex)] [done (make-condition)] [running 0])
            (for-each
              (lambda (page)
                (do ([k 0 (fx+ k 1)]) ((fx= k threads))
                  (let ([numbers (filter (lambda (i) (fx= (fxmod i threads) k)) (map 1+ (iota n)))])
                    (with-mutex m (set! running (fx+ running 1)))
                    (%fork (lambda (restore) (let ([c (connect port)])
                          (for-each
                            (lambda (seq)
                              (send-all c (request-bytes* port "POST" "/input" '()
                                            (item-bytes page seq '(("type" . "flood"))) #f))
                              (let-values ([(status headers) (read-head c)])
                                (read-response-body c status headers)))
                            (windows-reversed numbers 5))
                          (close-connection! c))
                        (with-mutex m
                          (set! running (fx- running 1))
                          (condition-signal done)))))))
              pages)
            (with-mutex m
              (let wait () (unless (fx= running 0) (condition-wait done m) (wait)))))))))

  (define (windows-reversed numbers size)
    (if (null? numbers)
        '()
        (let ([k (fxmin size (length numbers))])
          (append (reverse (list-head numbers k)) (windows-reversed (list-tail numbers k) size)))))

  (define (call-number element)
    (let ([id (and (pair? element) (eq? (car element) 'div) (attribute element "id"))] [prefix "tuna-call-"])
      (and id (fx> (string-length id) (string-length prefix))
           (string=? prefix (substring id 0 (string-length prefix)))
           (string->number (substring id (string-length prefix) (string-length id))))))

  ;; As a browser page does, it applies each screen, runs each call the
  ;; first screen to draw it brings, and says so.
  (define (auto-confirm page)
    (let ([port (server-port)] [seen '()] [m (make-mutex)] [ran 0])
      (define (post! signals)
        (let ([c (connect port)])
          (send-all c (request-bytes port "POST" "/input" '(("content-type" . "application/json")) signals))
          (read-head c)
          (close-connection! c)))
      (%fork (lambda (restore) (let loop ()
            (let ([e (take-event! page 10)])
              (when (pair? e)
                (let ([shown (show e)])
                  (when (eq? (car shown) 'screen)
                    (with-mutex m (set! seen (cons (cons (cadr shown) (cadddr shown)) seen)))
                    (page-applied-set! page (cadr shown))
                    (post! (applied-signals page))
                    (for-each
                      (lambda (n)
                        (when (fx> n ran)
                          (set! ran n)
                          (page-reports-set! page (fx+ (page-reports page) 1))
                          (post! (post-signals page
                                   (list 'report (page-reports page) (page-seq page)
                                         (list '("type" . "ran") (cons "call" n)))))))
                      (filter values (map call-number (cadddr shown)))))
                  (loop)))))))
      (lambda () (with-mutex m (reverse seen)))))

  ;; As a screen's own post does, it carries no event.
  (define (page-confirm! page n)
    (page-applied-set! page n)
    (response-status
      (request "POST" "/input" '(("content-type" . "application/json")) (applied-signals page))))

  (define (page-goodbye! page)
    (response-status (request "POST" "/goodbye" '() (signals page)))))

(define get
  (case-lambda
    [(path) (request "GET" path '() #f)]
    [(path headers) (request "GET" path headers #f)]))

(define (post path headers body) (request "POST" path headers body))

(define (post-in-batch path headers body) (request-in-batch "POST" path headers body))

(define (status r) (response-status r))

(define (header r name) (response-header r name))

(define (body r) (utf8->string (response-body r)))

(define (page) (open-page))

(define (page-markup p) (page-sxml p))

(define (id p) (page-id p))

(define (connect! p) (page-connect! p))

(define (connect-and-next! p) (show (note-inputs! p (page-connect-and-next! p))))

(define (close! p) (page-close! p))

(define (open-raw! p headers) (open-raw-stream p headers))

(define (raw-encoding s) (raw-stream-encoding s))

(define (raw-next s) (raw-stream-next s))

(define (close-raw! s) (raw-stream-close! s))

(define (send! p item) (page-send! p item))

(define (send-numbered! p seq item) (page-send-numbered! p seq item))

(define (send-all! p items) (page-send-all! p items))

(define (send-numbered-all! p numbered) (send-items p numbered))

(define (send-range! p from to item) (page-send-range! p from to item))

(define (send-report! p item) (page-send-report! p item))

(define (send-posts! p posts) (send-posts p posts))

;; What the last screen taken told of the page's inputs, as the input up
;; to which all have ended and the runs after it and of the recent ones
;; refused or discarded, each (first last outcome).
(define (outcomes p) (page-inputs p))

;; Whether the last screen taken left an input the page has sent
;; unended, as one behind a command that waits.
(define (held? p)
  (let ([told (page-inputs p)])
    (and told
         (let loop ([n (fx+ (car told) 1)] [runs (cadr told)])
           (cond
             [(fx> n (page-seq p)) #f]
             [(null? runs) #t]
             [(fx< (cadar runs) n) (loop n (cdr runs))]
             [(fx<= (caar runs) n) (loop (fx+ (cadar runs) 1) (cdr runs))]
             [else #t])))))

(define (occupy! port) (occupy-port! port))

(define (free-port) (unused-port))

(define (encode s) (percent-encode-all s))

(define (on-port port thunk) (parameterize ([target-port port]) (thunk)))

(define (to-address address thunk) (parameterize ([target-address address]) (thunk)))

(define (from-address address thunk) (parameterize ([source-address address]) (thunk)))

(define (url-port url)
  (string->number (substring url (string-length "http://127.0.0.1:") (fx- (string-length url) 1))))

;; The client follows the server through a procedure of no arguments
;; giving its URL, so that it need not import the plugin it tests.
(define (use-url! source) (set-port-source! (lambda () (let ([url (source)]) (and url (url-port url))))))

(define (flood! pages n) (flood pages n))

(define (auto-confirm! p) (auto-confirm p))

(define (confirm! p n) (page-confirm! p n))

(define (applied! p n) (page-applied-set! p n))

(define (goodbye! p) (page-goodbye! p))

(define (heartbeats p) (heartbeats-seen p))

(define next
  (case-lambda
    [(p) (show (note-inputs! p (page-next p)))]
    [(p seconds) (show (note-inputs! p (page-next p seconds)))]))

(define (elements-named sxml name) (tagged sxml name))

(define (element-attribute element name) (attribute element name))

(define (element-text element)
  (let walk ([node element])
    (cond
      [(string? node) node]
      [(pair? node) (apply string-append (map walk (children node)))]
      [else ""])))

(define (head-files)
  (let ([head (car (tagged (html->sxml (response-body (request "GET" "/" '() #f))) 'head))])
    (filter (lambda (path) (and path (fx> (string-length path) 7) (string=? "/files/" (substring path 0 7))))
            (map (lambda (e) (and (pair? e) (or (attribute e "href") (attribute e "src")))) (children head)))))

;; Takes events in the order they came, which a list of calls to next
;; would not, since Chez evaluates arguments in any order.
(define (take p n)
  (if (fx= n 0)
      '()
      (let ([e (next p)])
        (cons e (take p (fx- n 1))))))

(define (show e)
  (if (symbol? e)
      e
      (let* ([data (cdr e)]
             [field (lambda (name) (let ([d (assoc name data)]) (and d (cdr d))))]
             [sxml (let ([text (field "elements")]) (if text (html->sxml text) '(*TOP*)))]
             [first (and (pair? (cdr sxml)) (pair? (cadr sxml)) (cadr sxml))])
        (cond
          [(and first (eq? (car first) 'main) (attribute first "data-count"))
           (list 'screen (string->number (attribute first "data-count")) (vector-ref (string->json (attribute first "data-inputs")) 0)
                 (children first))]
          [(and first (eq? (car first) 'script) (equal? (field "selector") "body"))
           (list 'script (element-text first))]
          [else (list 'patch (field "selector") (field "mode") sxml)]))))

(on-exit shut-down-connections!)
