#!tuna
(plugin browse-url)
(import (web) (native) (commands) (ask) (buffers) (document) (views) (tables)
        (prefix (only (url) string->url url-scheme url-host host->string) url:))

(tables:define-table handlers
  "Maps a scheme, in lower case without its colon, to a procedure of an address and a client or #f, which browse-url:open calls for an address of that scheme in place of opening it in a browser. An entry for file, or whose value is not a procedure, opens nothing.")

;; A file: address names a file on Tuna's machine, which the browser may
;; not be on, and openable? cannot tell a mail's link from a file's own,
;; so no entry opens one.
(define (%handler-entry? entry)
  (and (string? (car entry)) (not (string=? (car entry) "file")) (procedure? (cdr entry))))

(define (%openable-schemes)
  (cons* "http" "https" "mailto" (map car (filter %handler-entry? (tables:entries handlers)))))

;; The text may be anyone's, as a program's output in a terminal is, so
;; only the schemes Tuna or a plugin answers for open. The address is
;; read as the browser reads it, since window.open throws on an address
;; it cannot parse and the page would then say nothing.
(define (%openable-scheme v)
  (and (string? v)
       (let ([u (url:string->url v)])
         (and u (let ([scheme (url:url-scheme u)]) (and (member scheme (%openable-schemes)) scheme))))))

(define (openable? v) (and (%openable-scheme v) #t))

(define (url-host v)
  (and (string? v)
       (let ([u (url:string->url v)])
         (and u (member (url:url-scheme u) '("http" "https")) (url:host->string (url:url-host u))))))

(define (%offered-url)
  (let* ([v (views:current)] [b (and v (views:buffer v))])
    (and b
         (let ([doc (buffers:document b)] [p (views:point v)] [m (views:mark v)])
           (if (and m (not (fx= m p)))
               (document:text doc (fxmin m p) (fxmax m p))
               (let-values ([(start end) (url-at b p)])
                 (and start (document:text doc start end))))))))

(commands:define-command (open [url (ask:line "URL: " (%offered-url))] [client (web:current-client)])
  "Opens URL, an address browse-url:openable? accepts, by its scheme's procedure in browse-url:handlers, else in the default browser when CLIENT's page is in an app that opens links, else in a new tab of CLIENT's browser; asked for, it offers the region's text, else the address at point."
  (unless (string? url)
    (assertion-violation 'browse-url:open "not a string" url))
  (unless (or (not client) (web:client? client))
    (assertion-violation 'browse-url:open "not a client" client))
  (let ([scheme (%openable-scheme url)])
    ;; The address is an irritant, not part of the message, since it may be
    ;; of any length and hold controls that reorder the text after them.
    (unless scheme
      (error 'browse-url:open "Tuna does not open this kind of address" url))
    (let ([handler (tables:ref handlers scheme #f)])
      (cond
        [(procedure? handler) (call-as-owner (tables:owner handlers scheme) (lambda () (handler url client) (void)))]
        [(and client (native:can? client (native:ability open-url)))
         (native:tell! client (native:ability open-url) (list (cons "url" url)))]
        [client (web:call-page! client "tunaOpen" url)]
        [else (assertion-violation 'browse-url:open "no browser to open it in" url)]))))

(define (open-private url client)
  "Opens URL, an address that holds a secret, such as the state of a sign-in, as browse-url:open does, for a caller that offers a link of its own: no error or warning of Tuna's names URL, and a tab that the browser blocks is told without it."
  (unless (web:client? client)
    (assertion-violation 'browse-url:open-private "not a client" client))
  (let ([scheme (%openable-scheme url)])
    (unless scheme
      (error 'browse-url:open-private "Tuna does not open this kind of address"))
    (let ([handler (tables:ref handlers scheme #f)])
      (cond
        [(procedure? handler) (call-as-owner (tables:owner handlers scheme) (lambda () (handler url client) (void)))]
        [(native:can? client (native:ability open-url))
         (native:tell! client (native:ability open-url) (list (cons "url" url)))]
        [else (web:call-page! client "tunaOpenPrivate" url)]))))

;; The page gives the path its address, since a proxy may stand between
;; and only the page knows the origin its browser reached Tuna by.
(define (open-published path client)
  (unless (web:published? path)
    (assertion-violation 'browse-url:open-published "not a path web:publish! returned, or one withdrawn" path))
  (unless (web:client? client)
    (assertion-violation 'browse-url:open-published "not a client" client))
  (web:call-page! client "tunaOpenPublished"
    (list (cons "path" path) (cons "app" (native:can? client (native:ability open-url))))))

;; A URL ends where Emacs's thing-at-point-url-path-regexp ends it. In
;; prose a URL is often followed by punctuation, or closed by a bracket
;; that opened before it, which are not part of it.
(define (%url-char? c)
  (and (char? c) (not (char-whitespace? c)) (not (memv c '(#\" #\' #\< #\> #\[ #\] #\^ #\` #\{ #\} #\|)))))

(define (%prefix-ci-at? prefix s start)
  (let ([n (string-length prefix)])
    (and (fx<= (fx+ start n) (string-length s)) (string-ci=? prefix (substring s start (fx+ start n))))))

;; As in Emacs's thing-at-point--bounds-of-well-formed-url, so that hotel:5
;; holds no tel: address.
(define (%word-start? s i)
  (or (fx= i 0)
      (let ([c (string-ref s (fx- i 1))])
        (not (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9))))))

(define (url-at buffer position)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'browse-url:url-at "not a buffer" buffer))
  (let* ([doc (buffers:document buffer)] [n (document:length doc)])
    (unless (and (fixnum? position) (fx<= 0 position n))
      (assertion-violation 'browse-url:url-at "not a position in the buffer" position))
    (let* ([run-start (let loop ([p position]) (if (and (fx> p 0) (%url-char? (document:token doc (fx- p 1)))) (loop (fx- p 1)) p))]
           [run-end (let loop ([p position]) (if (and (fx< p n) (%url-char? (document:token doc p))) (loop (fx+ p 1)) p))]
           [run (document:text doc run-start run-end)]
           [at (fx- position run-start)]
           [prefixes (map (lambda (scheme) (string-append scheme ":")) (%openable-schemes))]
           [start (let loop ([i at])
                    (cond
                      [(fx< i 0) #f]
                      [(and (%word-start? run i) (exists (lambda (prefix) (%prefix-ci-at? prefix run i)) prefixes)) i]
                      [else (loop (fx- i 1))]))])
      (if start
          (let* ([opened? (exists (lambda (c) (char=? c #\()) (string->list (substring run start (string-length run))))]
                 [end (let loop ([e (string-length run)])
                        (if (and (fx> e start)
                                 (or (memv (string-ref run (fx- e 1)) '(#\. #\, #\; #\: #\! #\?))
                                     (and (char=? (string-ref run (fx- e 1)) #\)) (not opened?))))
                            (loop (fx- e 1))
                            e))])
            (if (and (fx<= start at) (fx<= at end) (openable? (substring run start end)))
                (values (fx+ run-start start) (fx+ run-start end))
                (values #f #f)))
          (values #f #f)))))

;; A browser may open a tab only soon after the user's click or key, and
;; Safari and Firefox count the round trip to Tuna as too late.
(define (%warn message)
  (raise-continuable (condition (make-warning) (make-message-condition message))))

(define (%blocked client item)
  (let ([url (cdr (or (assoc "url" item) '(#f . #f)))])
    (cond
      [(assoc "private" item) (%warn "The browser blocked the new tab; open the address by its link")]
      [(string? url) (%warn (format "The browser blocked the new tab for ~a" url))]
      [else (assertion-violation 'browse-url "not a browse-url item" item)])))

(tables:set! web:scripts 'browse-url "browse-url/browse-url.js")
(tables:set! web:input-handlers "browse-url" %blocked)

(tables:set! commands:command-modes open #t)
