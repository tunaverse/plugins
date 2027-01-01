#!tuna
(plugin (health receiver))
(import (health store) (except (h2o) files) (digest) (sqlite) (hooks) (options) (tables))

;; A server of its own, not a route of web's: whoever may post there can
;; drive Tuna. Nothing here returns data.

(define %self (current-owner))

(define-record-type (%source %make-source source?)
  (sealed #t)
  (fields (immutable name source-name) (immutable app source-app) (immutable read source-read) (immutable link source-link)))

(define (source name app read link)
  "Makes a source of deliveries called NAME, whose app is looked up as APP. READ is called off the main thread with the bytes of a payload whose signature is right, and returns a health/store:delivery. LINK is called with an address and a secret and returns a link that pairs the source's app."
  (unless (and (string? name) (string? app) (procedure? read) (procedure? link))
    (assertion-violation 'health/receiver:source "not two names and two procedures" name app read link))
  (%make-source name app read link))

(tables:define-table sources "Maps a path, such as /life-dashboard, to the health/receiver:source that reads what is posted there.")

;; A table outlives its plugin evaluated again, which would otherwise lose
;; the server that holds the port.
(tables:define-table %running)

(tables:define-table %refusals)

(define-condition-type &refused &error %make-refused refused?)

(define (refuse why)
  "Raises what answers a payload that will never be accepted. WHY must hold nothing of the payload."
  (raise (condition (%make-refused) (make-message-condition why))))

(define %most-bytes (* 32 1024 1024))

;; A body is held before its signature can be checked, so senders at once
;; would else take as much memory as they like.
(define %most-held (* 64 1024 1024))

(define %held 0)
(define %held-mutex (make-mutex))

;; A body that trickles in would keep its worker, and its share, for good.
(define %most-seconds 120)

;; Each worker reads one body, and waits for a slow sender's.
(define %workers 16)

(define (%hold! n)
  (with-mutex %held-mutex
    (and (<= (+ %held n) %most-held)
         (begin (set! %held (+ %held n)) #t))))

(define (%release! n)
  (with-mutex %held-mutex (set! %held (- %held n))))

(define (%now) (time-second (current-time 'time-monotonic)))

;; 503 is what the app takes as not delivered, and sends again.
(define (%busy) (%reply 503 "Service Unavailable\n"))

(define (%declared-length request)
  (let* ([said (request-header request "content-length")]
         [n (and said (string->number said 10))])
    (if (and (fixnum? n) (fx<= 0 n %most-bytes)) n %most-bytes)))

(define (%call-with-body request proc)
  "Calls PROC with the body of REQUEST and returns its answer, or answers 503 where there is no room for the body or it takes too long to come."
  (let* ([port (request-body-port request)] [end (+ (%now) %most-seconds)]
         ;; The whole of it is counted before any is read, so that what
         ;; there is no room for takes no memory.
         [length (%declared-length request)]
         [held (if (%hold! length) length 0)])
    (if (< held length)
        (%busy)
        (dynamic-wind
          void
          (lambda ()
            (let ([body (make-bytevector length)])
              (let read ([at 0])
                (let ([part (get-bytevector-some port)])
                  (cond
                    [(eof-object? part)
                     ;; A body in chunks declares no length.
                     (proc (if (= at length) body (let ([whole (make-bytevector at)]) (bytevector-copy! body 0 whole 0 at) whole)))]
                    [(> (%now) end) (%busy)]
                    [else
                     (bytevector-copy! part 0 body at (bytevector-length part))
                     (read (+ at (bytevector-length part)))])))))
          (lambda ()
            (%release! held)
            (set! held 0))))))

(define (%tell text)
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (report (condition (make-warning) (make-who-condition 'health) (make-message-condition text))))))))

(define (%hex bytes)
  (let-values ([(out take) (open-string-output-port)])
    (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bytes)) (take))
      (let ([byte (bytevector-u8-ref bytes i)])
        (put-char out (string-ref "0123456789abcdef" (fxsrl byte 4)))
        (put-char out (string-ref "0123456789abcdef" (fxand byte 15)))))))

(define (signature key bytes)
  "Returns the X-Signature header value of BYTES under KEY: sha256= and the HMAC-SHA256 in hex."
  (string-append "sha256=" (%hex (hmac sha256 key bytes))))

;; Each comparison takes the same time wherever the two differ.
(define (%signer path body given)
  (let ([given (string->utf8 given)])
    (find (lambda (phone)
            (digest=? given (string->utf8 (signature (string->utf8 (health/store:phone-secret phone)) body))))
      (health/store:source-phones path))))

(define (%reply status text)
  (response status '(("content-type" . "text/plain; charset=utf-8")) text))

(define (%take path src phone body given)
  ;; What a condition holds may be health data, so none is shown.
  (guard (c [(refused? c) (%reply 400 "Bad Request\n")]
            [(sqlite-error? c)
             (%tell (format "A delivery could not be stored: SQLite error ~a" (sqlite-error-code c)))
             (%reply 503 "Service Unavailable\n")]
            [(not (warning-only? c))
             (%tell "A delivery could not be stored")
             (%reply 500 "Internal Server Error\n")])
    (let ([delivery (call-as-owner (tables:owner sources path) (lambda () ((source-read src) body)))])
      (health/store:deliver! (health/store:phone-id phone) body delivery)
      (let ([answer (health/store:delivery-answer delivery)])
        (if answer
            (response 200 '(("content-type" . "application/json"))
              (answer (health/store:phone-secret phone) given))
            (response 204 '() ""))))))

(hooks:define-hook refused "Called on the main thread after a delivery is refused for its signature, once a minute at most for one path and reason.")

(define (%refuse-unsigned! path why)
  (let ([now (time-second (current-time 'time-utc))])
    (call-as-owner %self
      (lambda ()
        (spawn-task
          (lambda (restore)
            (let ([before (tables:ref %refusals path #f)])
              (tables:set! %refusals path (cons now why))
              ;; Anyone can post what is refused, as often as they like.
              (unless (and before (eq? (cdr before) why) (= (quotient (car before) 60) (quotient now 60)))
                (refused)))))))))

(define (last-refusal path)
  "Returns the time in seconds and the reason, unsigned or mismatch, of the last delivery to PATH refused for its signature since Tuna started, as a pair, or #f."
  (tables:ref %refusals path #f))

(define (%answer request)
  (let* ([path (request-path request)] [src (tables:ref sources path #f)])
    (cond
      [(not src) (%reply 404 "Not Found\n")]
      [(not (string=? (request-method request) "POST")) (%reply 405 "Method Not Allowed\n")]
      [(let ([encoding (request-header request "content-encoding")])
         (and encoding (not (string-ci=? encoding "identity"))))
       (%reply 415 "Unsupported Media Type\n")]
      [(request-header request "x-signature")
       => (lambda (given)
            (%call-with-body request
              (lambda (body)
                (let ([phone (%signer path body given)])
                  (if phone
                      (%take path src phone body given)
                      (%unauthorized! path 'mismatch))))))]
      ;; Before the body is read.
      [else (%unauthorized! path 'unsigned)])))

(define (%unauthorized! path why)
  (%refuse-unsigned! path why)
  (%reply 401 "Unauthorized\n"))

(define (%handle request)
  (call-as-owner %self
    (lambda ()
      ;; A sender that goes before its body is whole is nobody to tell of.
      (guard (c [(i/o-read-error? c) (%reply 400 "Bad Request\n")]
                [(not (warning-only? c))
                 (%tell "A request to the health receiver failed")
                 (%reply 500 "Internal Server Error\n")])
        (%answer request)))))

(define (%host address port)
  (if (memv #\: (string->list address))
      (format "[~a]:~a" address port)
      (format "~a:~a" address port)))

(define (listening)
  "Returns the address and port the receiver listens on, as text, or #f."
  (cond [(tables:ref %running 'server #f) => cdr] [else #f]))

(define (stop!)
  "Stops the receiver, once what it is storing is stored."
  (let ([running (tables:ref %running 'server #f)])
    (when running
      (tables:set! %running 'server #f)
      (server-stop! (car running)))))

(define (listen!)
  "Listens on health/receiver:address and health/receiver:port, in place of what listened before. A failure is reported."
  (stop!)
  (let ([on (%host (address) (port))])
    (guard (c [(not (warning-only? c)) (%tell (format "Cannot listen on ~a: is another program using it?" on))])
      (tables:set! %running 'server
        (cons (start-server
                (list (http-listener (address) (port)))
                (list (make-host (list on) (list (route "/" (streaming-handler %handle)))))
                (server-options [workers %workers] [max-request-body-size %most-bytes]
                  [on-error (lambda (c) (%tell "The health receiver's server failed on a request"))]))
          on)))))

(define (url path)
  "Returns the address a phone posts to for the source at PATH."
  (let ([public (public-address)])
    (if public
        (let trim ([end (string-length public)])
          (if (and (> end 0) (char=? (string-ref public (- end 1)) #\/))
              (trim (- end 1))
              (string-append (substring public 0 end) path)))
        (string-append "http://" (%host (address) (port)) path))))

(define (%moved)
  (when (tables:ref %running 'server #f)
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (listen!)))))))

(options:define-option address "127.0.0.1" string?
  "The numeric address the health receiver listens on. A phone reaches 127.0.0.1 only through a proxy."
  (lambda (v) (%moved)))

(options:define-option port 8737 (lambda (v) (and (fixnum? v) (fx<= 1 v 65535)))
  "The port the health receiver listens on."
  (lambda (v) (%moved)))

(options:define-option public-address #f
  (lambda (v) (or (not v) (and (string? v) (> (string-length v) 0))))
  "The address a phone reaches the health receiver by, such as \"https://health.example.org\", when that is not its own address and port.")

;; Listening starts after the batch this plugin loads in, when init.ss's
;; settings are made, and only once a phone is paired.
(when (or (tables:ref %running 'server #f) (health/store:paired?))
  (spawn-task (lambda (restore) (listen!))))

(on-exit (lambda () (stop!)))
