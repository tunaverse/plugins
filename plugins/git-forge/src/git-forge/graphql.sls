#!tuna
(plugin (git-forge graphql))
(import (git-forge failure) (libcurl) (url) (json))

(define %most-bytes (* 32 1024 1024))

(define (%lowercase-header response name)
  (let ([v (http-response-header response name)])
    (and v (string-downcase v))))

(define (%starts-with? s prefix)
  (and (fx>= (string-length s) (string-length prefix))
       (string=? (substring s 0 (string-length prefix)) prefix)))

(define (%contains? s part)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i 0])
      (and (fx<= (fx+ i m) n) (or (string=? part (substring s i (fx+ i m))) (loop (fx+ i 1)))))))

;; The token goes over HTTPS only, or to this computer over plain HTTP, where
;; no proxy would be handed it.
(define (%token-may-go? address)
  (let* ([u (string->url address)]
         [host (and (url-host u) (host->string (url-host u)))])
    (and host
         (string=? "" (url-username u))
         (string=? "" (url-password u))
         (or (string=? "https" (url-scheme u))
             (and (string=? "http" (url-scheme u))
                  (member host '("127.0.0.1" "localhost" "[::1]"))
                  (not (getenv "http_proxy")) (not (getenv "ALL_PROXY")) (not (getenv "all_proxy")))))))

(define (make-client)
  "Returns a client for the requests of one read, closed with close-client!."
  (make-http-client (http-options [connect-timeout 30000] [idle-timeout 60000] [timeout 60000] [max-redirects 0])))

(define (close-client! client) (http-client-close! client))

(define (%no-connection? c)
  (memq (http-error-code c) '(couldnt-resolve-proxy couldnt-resolve-host couldnt-connect ssl-connect-error)))

;; A condition of libcurl holds the request's headers, the token among them,
;; so none is passed on. LOST is called for a failure after which the request
;; may have reached the host, and raises what says so.
(define (%send client address token host body lost)
  (unless (%token-may-go? address)
    (git-forge/failure:fail 'insecure (string-append "The token for " host " goes over HTTPS only")))
  (guard (c [(git-forge/failure:failure? c) (raise c)]
            [(http-timeout? c) (lost 'slow (string-append host " did not answer in time"))]
            [(http-error? c)
             (cond
               [(memq (http-error-code c) '(peer-failed-verification ssl-connect-error ssl-cacert-badfile ssl-issuer-error))
                (git-forge/failure:fail 'certificate (string-append "The certificate of " host " is not trusted"))]
               [(%no-connection? c) (git-forge/failure:fail 'offline (string-append host " cannot be reached"))]
               [else (lost 'offline (string-append host " cannot be reached"))])]
            [(and (serious-condition? c) (not (cancelled? c)))
             (lost 'offline (string-append host " cannot be reached"))])
    (call-with-http-response client "POST" address
      (list (cons "Authorization" (string-append "bearer " token))
            '("User-Agent" . "Tuna")
            '("Content-Type" . "application/json"))
      body
      (lambda (response port)
        (let-values ([(out take) (open-bytevector-output-port)])
          (let loop ([size 0])
            (let ([piece (get-bytevector-some port)])
              (if (eof-object? piece)
                  (values response (take))
                  (let ([size (fx+ size (bytevector-length piece))])
                    (when (fx> size %most-bytes)
                      (git-forge/failure:fail 'server (string-append host " sent more than is read")))
                    (put-bytevector out piece)
                    (loop size))))))))))

(define (%member object key)
  (and (pair? object)
       (let ([entry (assoc key object)])
         (and entry (not (eq? (cdr entry) 'null)) (cdr entry)))))

(define (%number text)
  (and text (let ([n (string->number text 10)]) (and (integer? n) (exact? n) n))))

(define (%sso-link response)
  (let ([header (http-response-header response "x-github-sso")])
    (and header
         (let loop ([i 0])
           (cond
             [(fx> (fx+ i 4) (string-length header)) #f]
             [(string=? "url=" (substring header i (fx+ i 4))) (substring header (fx+ i 4) (string-length header))]
             [else (loop (fx+ i 1))])))))

(define (%fail-single-sign-on host link)
  (git-forge/failure:fail 'single-sign-on
    (string-append host " wants single sign-on for this organisation" (if link (string-append ": " link) ""))
    link))

(define (%clock seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (let ([two (lambda (n) (if (< n 10) (string-append "0" (number->string n)) (number->string n)))])
      (string-append (two (date-hour d)) ":" (two (date-minute d))))))

(define (%fail-rate-limit host reset)
  (git-forge/failure:fail 'rate-limit
    (string-append host "'s rate limit is used up" (if reset (string-append " until " (%clock reset)) ""))
    reset))

(define (%limit-reset response)
  (let ([after (%number (http-response-header response "retry-after"))])
    (if after
        (+ after (time-second (current-time 'time-utc)))
        (%number (http-response-header response "x-ratelimit-reset")))))

(define (%limited? response words)
  (or (equal? (http-response-header response "x-ratelimit-remaining") "0")
      (http-response-header response "retry-after")
      (and words (%contains? (string-downcase words) "rate limit"))))

(define (%answer bytes)
  (guard (c [(json-error? c) #f])
    (bytevector->json bytes)))

(define (%refused host status response bytes)
  (let* ([answer (%answer bytes)]
         [words (%member answer "message")]
         [sso (%lowercase-header response "x-github-sso")])
    (cond
      [(= status 401) (git-forge/failure:fail 'token-refused (string-append host " refused the token gh holds; sign in again with: gh auth login"))]
      [(and sso (%starts-with? sso "required")) (%fail-single-sign-on host (%sso-link response))]
      [(and (memv status '(403 429)) (%limited? response words)) (%fail-rate-limit host (%limit-reset response))]
      [else
       (git-forge/failure:fail 'server
         (string-append host " answered with an error (HTTP " (number->string status)
                        (if words (string-append ": " words) "") ")"))])))

(define (%check-errors host response errors data)
  (let* ([types (map (lambda (e) (or (%member e "type") "")) errors)]
         [message (or (%member (car errors) "message") "an error without words")]
         [sso (%lowercase-header response "x-github-sso")])
    (cond
      [(member "RATE_LIMITED" types) (%fail-rate-limit host (%limit-reset response))]
      [(or (and sso (%starts-with? sso "required")) (%contains? message "SAML")) (%fail-single-sign-on host (%sso-link response))]
      [(member "NOT_FOUND" types) (git-forge/failure:fail 'not-found (string-append host ": " message))]
      [data (git-forge/failure:fail 'partial (string-append host " gave only part of the answer: " message))]
      [else (git-forge/failure:fail 'server (string-append host ": " message))])))

(define (query client address token host text variables)
  "Sends the GraphQL query TEXT with VARIABLES, an alist, to ADDRESS, the API of HOST, and returns its data and whether single sign-on left some of it out."
  (let-values ([(response bytes)
                (%send client address token host
                  (json->bytevector (list (cons "query" text) (cons "variables" variables)))
                  git-forge/failure:fail)])
    (let ([status (http-response-status response)])
      (unless (= status 200) (%refused host status response bytes))
      (let* ([answer (%answer bytes)]
             [data (%member answer "data")]
             [errors (%member answer "errors")]
             [sso (%lowercase-header response "x-github-sso")])
        (unless answer (git-forge/failure:fail 'server (string-append host " sent an answer that cannot be read")))
        (when (and errors (fx> (vector-length errors) 0))
          (%check-errors host response (vector->list errors) data))
        (unless data (git-forge/failure:fail 'server (string-append host " sent no data")))
        (values data (and sso (%starts-with? sso "partial-results") #t))))))

;; GitHub's words for what it did not do; an error without one of them, such
;; as its own time limit, may have struck after the write.
(define %refusals '("UNPROCESSABLE" "FORBIDDEN" "NOT_FOUND" "INSUFFICIENT_SCOPES"))

(define (%unclear kind message)
  (git-forge/failure:fail 'unclear message))

;; A client of its own, so a connection used before is not one libcurl finds
;; dead and sends the write a second time on.
(define (mutate address token host text variables name)
  "Sends the GraphQL mutation TEXT, whose field is NAME, once. Returns when the answer says it was done; else raises a failure of kind unclear when HOST may have done it, and of another kind when it has not."
  (let ([client (make-client)])
    (dynamic-wind
      void
      (lambda ()
        (let-values ([(response bytes)
                      (%send client address token host
                        (json->bytevector (list (cons "query" text) (cons "variables" variables)))
                        %unclear)])
          (let ([status (http-response-status response)])
            (cond
              [(= status 200) (%check-written host response (%answer bytes) name)]
              [(and (<= 400 status 499) (not (= status 408))) (%refused host status response bytes)]
              [else (%unclear 'server (string-append host " answered with an error (HTTP " (number->string status) ")"))]))))
      (lambda () (close-client! client)))))

(define (%check-written host response answer name)
  (unless answer
    (%unclear 'server (string-append host " sent an answer that cannot be read")))
  (unless (%member (%member answer "data") name)
    (let ([errors (vector->list (or (%member answer "errors") '#()))])
      (when (null? errors)
        (%unclear 'server (string-append host " sent no data")))
      (let ([types (map (lambda (e) (%member e "type")) errors)]
            [message (string-append host ": " (or (%member (car errors) "message") "an error without words"))])
        (cond
          [(member "RATE_LIMITED" types) (%fail-rate-limit host (%limit-reset response))]
          ;; A mutation whose variables are wrong is not run, and its
          ;; answer has no data at all.
          [(or (not (assoc "data" answer)) (for-all (lambda (type) (member type %refusals)) types))
           (git-forge/failure:fail 'refused message)]
          [else (%unclear 'server message)])))))
