#!tuna
(plugin (activities-garmin requests))
(import (libcurl) (json))

;; Every procedure that sends a request blocks, and is called on a thread of
;; its own.

;; KIND is refused (the key itself), wait (Garmin asked to, SECONDS long or
;; #f), offline, fault (Garmin failed, or answered nonsense) or item (it
;; refused what was asked for). TEXT holds no word of the server's, which
;; could hold the key.
(define-condition-type &garmin-failure &error %make-failure failure?
  (kind failure-kind)
  (text failure-text)
  (seconds failure-seconds))

(define (%fail kind text . seconds)
  (raise (%make-failure kind text (and (pair? seconds) (car seconds)))))

(define-record-type (%connection %make-connection connection?)
  (nongenerative)
  (sealed #t)
  (fields base key client canceller (mutable token)))

(define (%loopback? host) (and (member host '("127.0.0.1" "localhost" "[::1]")) #t))

(define (%index-of text char)
  (let loop ([i 0])
    (cond [(fx= i (string-length text)) #f]
          [(char=? char (string-ref text i)) i]
          [else (loop (fx+ i 1))])))

(define (%starts-with? text start)
  (let ([n (string-length start)])
    (and (fx>= (string-length text) n) (string=? start (substring text 0 n)))))

;; Splits "host" or "host:port" into the two, or returns #f.
(define (%host-and-port text)
  (let* ([bracket (and (%starts-with? text "[") (%index-of text #\]))]
         [colon (if bracket
                    (and (fx< (fx+ bracket 1) (string-length text)) (fx+ bracket 1))
                    (%index-of text #\:))]
         [host (if bracket (substring text 0 (fx+ bracket 1)) (if colon (substring text 0 colon) text))]
         [port (and colon (substring text (fx+ colon 1) (string-length text)))])
    (and (or (not bracket) (not colon) (char=? #\: (string-ref text colon)))
         (or (not port) (and (< 0 (string-length port) 6) (for-all char-numeric? (string->list port))))
         (or (equal? host "[::1]")
             (and (< 0 (string-length host))
                  (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\. #\-))))
                    (string->list host))))
         (cons host port))))

(define (base-url host)
  "Returns the address requests go to for the host option HOST, or #f when it is no host: plain HTTP is allowed to this computer only."
  (and (string? host)
       (let* ([plain? (%starts-with? host "http://")]
              [rest (cond
                      [plain? (substring host 7 (string-length host))]
                      [(%starts-with? host "https://") (substring host 8 (string-length host))]
                      [else host])]
              [parts (%host-and-port rest)])
         (and parts
              (or (not plain?)
                  ;; A proxy would be handed the key of a plain request.
                  (and (%loopback? (car parts))
                       (not (getenv "http_proxy"))
                       (not (getenv "ALL_PROXY"))
                       (not (getenv "all_proxy"))))
              (string-append (if plain? "http://" "https://") rest)))))

(define (key-page base)
  "Returns the address of the page where a key is made, for the server at BASE."
  (let ([n (string-length base)])
    (if (and (> n 3) (string=? ".cn" (substring base (- n 3) n)))
        "https://connect.garmin.cn/app/settings/personalApiToken"
        "https://connect.garmin.com/app/settings/personalApiToken")))

(define (make-connection base key)
  "Returns a connection to the server at BASE, a value of base-url, with the key KEY."
  (let ([canceller (make-http-canceller)])
    (%make-connection base key
      (make-http-client
        (http-options [connect-timeout 30000] [idle-timeout 60000] [timeout 600000]
                      [max-redirects 0] [canceller canceller]))
      canceller #f)))

(define (cancel! c)
  "Ends the requests of the connection C, from any thread."
  (http-cancel! (%connection-canceller c)))

(define (close! c)
  "Closes the connection C, ending its requests."
  (http-client-close! (%connection-client c)))

(define %most-bytes (* 300 1024 1024))

;; What libcurl raises of a request holds its headers, so no condition of its
;; leaves here.
(define (%send c method path headers)
  (guard (f [(failure? f) (raise f)]
            [(http-timeout? f) (%fail 'offline "Garmin does not answer")]
            [(http-cancelled? f) (%fail 'offline "the request was stopped")]
            [(http-error? f)
             (%fail 'offline
               (if (memq (http-error-code f) '(peer-failed-verification ssl-connect-error ssl-cacert-badfile ssl-issuer-error))
                   "Garmin's certificate cannot be verified"
                   "Garmin cannot be reached"))]
            [(serious-condition? f) (%fail 'offline "Garmin cannot be reached")])
    (call-with-http-response (%connection-client c) method (string-append (%connection-base c) path)
      (cons '("User-Agent" . "Tuna") headers) #f
      (lambda (response port)
        (let-values ([(out take) (open-bytevector-output-port)])
          (let loop ([size 0])
            (let ([piece (get-bytevector-some port)])
              (if (eof-object? piece)
                  (values (http-response-status response) response (take))
                  (let ([size (+ size (bytevector-length piece))])
                    (when (> size %most-bytes) (%fail 'item "the reply is larger than 300 MB"))
                    (put-bytevector out piece)
                    (loop size))))))))))

(define (%retry-after response)
  (let ([text (http-response-header response "retry-after")])
    (and text
         (< 0 (string-length text) 7)
         (for-all char-numeric? (string->list text))
         (string->number text))))

(define (%check-status status response)
  (cond
    [(memv status '(429 503))
     (%fail 'wait (if (= status 429) "Garmin asked to wait" "Garmin is not available") (%retry-after response))]
    [(>= status 500) (%fail 'fault (format "Garmin answered ~a" status))]
    [(<= 300 status 399) (%fail 'fault "Garmin answered with a redirect, which is not followed")]))

(define (%json bytes)
  (guard (f [#t (%fail 'fault "Garmin's answer cannot be read")])
    (bytevector->json bytes)))

(define (%header-safe? text)
  (and (< 0 (string-length text) 16384)
       (for-all (lambda (c) (char<? #\space c #\delete)) (string->list text))))

;; The token comes as JSON or, by one report, as the bare text.
(define (%token-of bytes)
  (let* ([text (guard (f [#t ""]) (utf8->string bytes))]
         [n (string-length text)]
         [start (let loop ([i 0]) (if (and (< i n) (char-whitespace? (string-ref text i))) (loop (+ i 1)) i))]
         [end (let loop ([i n]) (if (and (> i start) (char-whitespace? (string-ref text (- i 1)))) (loop (- i 1)) i))]
         [text (substring text start end)])
    (cond
      [(%starts-with? text "{")
       (let ([object (%json bytes)])
         (exists (lambda (name)
                   (let ([found (and (list? object) (assoc name object))])
                     (and found (string? (cdr found)) (%header-safe? (cdr found)) (cdr found))))
           '("access_token" "accessToken" "token")))]
      [else
       (let ([text (if (and (> (string-length text) 1) (%starts-with? text "\""))
                       (substring text 1 (- (string-length text) 1))
                       text)])
         (and (%header-safe? text) (not (%starts-with? text "<")) text))])))

(define (token! c)
  "Gets a token of 24 hours for the connection's key."
  (%connection-token-set! c #f)
  (let-values ([(status response body)
                (%send c "POST" "/personalapitoken-service/personal-api/personal-api-key/token"
                  (list (cons "Authorization" (string-append "ApiKey " (%connection-key c)))))])
    (when (memv status '(400 401 403)) (%fail 'refused "Garmin refused the key"))
    (%check-status status response)
    (unless (= status 200) (%fail 'fault (format "Garmin answered ~a to the key" status)))
    (let ([token (%token-of body)])
      (unless token (%fail 'fault "Garmin's answer to the key holds no token"))
      (%connection-token-set! c token))))

;; Returns the status and the bytes, having got a new token once when the
;; one held was refused.
(define (%get c path)
  (define (attempt)
    (%send c "GET" path (list (cons "Authorization" (string-append "Bearer " (%connection-token c))))))
  (define fresh? (not (%connection-token c)))
  (when fresh? (token! c))
  (let loop ([retried? fresh?])
    (let-values ([(status response body) (attempt)])
      (cond
        [(and (= status 401) (not retried?))
         (token! c)
         (loop #t)]
        [(= status 401) (%fail 'fault "Garmin refused its own token")]
        [else
         (%check-status status response)
         (values status response body)]))))

(define (list-page c start limit since)
  "Returns the activities Garmin lists from the offset START, newest first, at most LIMIT of them, those of the local date SINCE, a string yyyy-MM-dd, and after, or all when SINCE is #f."
  (let-values ([(status response body)
                (%get c (string-append "/activitylist-service/activities/search/activities?start=" (number->string start)
                          "&limit=" (number->string limit)
                          (if since (string-append "&startDate=" since) "")))])
    (unless (= status 200) (%fail 'fault (format "Garmin answered ~a to the list" status)))
    (let ([found (%json body)])
      (unless (vector? found) (%fail 'fault "Garmin's list is no list"))
      (vector->list found))))

(define (download c id)
  "Returns the bytes Garmin gives for the file of the activity ID, or #f when it has none."
  (let-values ([(status response body) (%get c (format "/download-service/files/activity/~a" id))])
    (cond
      [(memv status '(204 404)) #f]
      [(= status 200)
       (let ([type (http-response-header response "content-type")])
         (when (and type (%starts-with? (string-downcase type) "text/html"))
           (%fail 'fault "Garmin answered with a web page")))
       (and (> (bytevector-length body) 0) body)]
      [else (%fail 'item (format "Garmin answered ~a" status))])))

;; Chez writes a record's fields, which here are secrets.
(record-writer (record-type-descriptor %connection)
  (lambda (r port write) (put-string port "#<garmin connection>")))
