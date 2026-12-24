(library (mail servers)
  (export look-up-servers
          server make-server server? server-host server-port server-security server-user server-login
          make-finding finding? finding-receiving finding-sending finding-takes-password? finding-named-by finding-provider
          make-nothing-found nothing-found? nothing-found-offline? nothing-found-mail-host
          host-name? user-name? typed-server names-above
          read-configuration read-dns-answer type-mx type-srv fetch-configuration ask-dns)
  (import (chezscheme) (html read) (html tree) (libcurl))

  ;; user is a string, or whole or local-part, which part of the address
  ;; signs in.
  (define-record-type server
    (nongenerative) (sealed #t)
    (fields host port security user))

  (define (server-login server address)
    (let ([user (server-user server)])
      (case user
        [(whole) address]
        [(local-part) (car (split address #\@))]
        [else user])))

  ;; named-by is domain, list, or dns, which anyone on the way can forge.
  ;; provider is the domain above the mail host that was asked in place of
  ;; the address's own, or #f.
  (define-record-type finding
    (nongenerative) (sealed #t)
    (fields receiving sending takes-password? named-by provider))

  (define-record-type nothing-found
    (nongenerative) (sealed #t)
    (fields offline? mail-host))

  (define (split s separator)
    (let loop ([i 0] [start 0] [parts '()])
      (cond
        [(fx= i (string-length s)) (reverse (cons (substring s start i) parts))]
        [(char=? (string-ref s i) separator) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) parts))]
        [else (loop (fx+ i 1) start parts)])))

  (define (join parts) (fold-left (lambda (joined part) (string-append joined "." part)) (car parts) (cdr parts)))

  (define (trim s)
    (define (skip chars) (cond [(memp (lambda (c) (not (char-whitespace? c))) chars) => values] [else '()]))
    (list->string (reverse (skip (reverse (skip (string->list s)))))))

  ;; A host goes into three programs' files and names who gets the
  ;; password, so it is a name written in full: no address, no name of this
  ;; computer's alone, nothing a file could read as more than one word.
  (define (host-name? s)
    (and (string? s) (fx< 3 (string-length s) 254)
         (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\0 c #\9) (memv c '(#\- #\.)))) (string->list s))
         (let ([labels (split s #\.)])
           (and (pair? (cdr labels))
                (for-all (lambda (label) (and (fx< 0 (string-length label) 64) (not (char=? (string-ref label 0) #\-)))) labels)
                (exists (lambda (c) (char<=? #\a c #\z)) (string->list (car (last-pair labels))))))))

  (define (port-number? v) (and (fixnum? v) (fx<= 1 v 65535)))

  ;; It stands in the files of three programs, and curl parts it from the
  ;; password at a colon and from its options at a semicolon.
  (define (user-name? s)
    (and (string? s) (fx< 0 (string-length s) 255)
         (for-all (lambda (c) (and (char<? #\space c #\delete) (not (memv c '(#\" #\\ #\: #\; #\'))))) (string->list s))))

  (define (decimal s)
    (and (fx< 0 (string-length s) 6) (for-all (lambda (c) (char<=? #\0 c #\9)) (string->list s)) (string->number s 10)))

  (define (typed-server text sending? user)
    (let* ([parts (split (string-downcase (trim text)) #\:)] [host (car parts)]
           [port (cond [(null? (cdr parts)) (if sending? 465 993)] [(null? (cddr parts)) (decimal (cadr parts))] [else #f])])
      (and (host-name? host) (port-number? port)
           (make-server host port (if (and sending? (fx= port 587)) 'starttls 'tls) user))))

  (define (inside? host domain)
    (let ([n (string-length host)] [m (string-length domain)])
      (or (string=? host domain)
          (and (fx> n (fx+ m 1)) (string=? (string-append "." domain) (substring host (fx- n m 1) n))))))

  ;;; DNS

  (define type-mx 15)
  (define type-srv 33)

  (define most-pointers 20)
  (define longest-name 255)

  ;; An answer comes from whoever sent it first. A name in it may point back
  ;; into it, in a circle too; an index past its end raises by the
  ;; bytevector's own check.
  (define (read-dns-answer bytes type)
    (define who 'read-dns-answer)
    (define (u16 i) (bytevector-u16-ref bytes i (endianness big)))
    (define (name-at i)
      (let loop ([i i] [end #f] [labels '()] [size 0] [pointers 0])
        (let ([n (bytevector-u8-ref bytes i)])
          (cond
            [(fx= n 0) (values (if (null? labels) "." (join (reverse labels))) (or end (fx+ i 1)))]
            [(fx>= n 192)
             (when (fx= pointers most-pointers) (error who "a name that points on and on"))
             (loop (fxand (u16 i) #x3fff) (or end (fx+ i 2)) labels size (fx+ pointers 1))]
            [(fx> n 63) (error who "not a label")]
            [(fx> (fx+ size n 1) longest-name) (error who "a name that is too long")]
            [else
             (let ([label (make-bytevector n)])
               (bytevector-copy! bytes (fx+ i 1) label 0 n)
               (loop (fx+ i 1 n) end (cons (string-downcase (utf8->string label)) labels) (fx+ size n 1) pointers))]))))
    (define (record-at i)
      (if (fx= type type-mx)
          (let-values ([(host end) (name-at (fx+ i 2))]) (list (u16 i) host))
          (let-values ([(host end) (name-at (fx+ i 6))]) (list (u16 i) host (u16 (fx+ i 4))))))
    (let skip ([i 12] [questions (u16 4)])
      (if (fx> questions 0)
          (let-values ([(name end) (name-at i)]) (skip (fx+ end 4) (fx- questions 1)))
          (let loop ([i i] [answers (u16 6)] [records '()])
            (if (fx= answers 0)
                (list-sort (lambda (a b) (fx< (car a) (car b))) (reverse records))
                (let*-values ([(name i) (name-at i)] [(at) (fx+ i 10)])
                  (loop (fx+ at (u16 (fx+ i 8))) (fx- answers 1)
                        (if (fx= (u16 i) type) (cons (record-at at) records) records))))))))

  (define mac? (memq (machine-type) '(ta6osx tarm64osx)))

  ;; Loaded at the first question, so that a system without it reads mail
  ;; all the same.
  (define res-query
    (let ([found #f])
      (lambda arguments
        (unless found
          (load-shared-object (if mac? "libresolv.9.dylib" "libresolv.so.2"))
          (set! found
            (if mac?
                (foreign-procedure __collect_safe "res_9_query" (uptr int int uptr int) int)
                (foreign-procedure __collect_safe "res_query" (uptr int int uptr int) int))))
        (apply found arguments))))

  (define class-internet 1)
  (define largest-answer 4096)

  ;; The system's calls need not be safe on several threads.
  (define asking (make-mutex))

  (define (ask-dns name type)
    (let ([text (string->utf8 (string-append name "\x0;"))] [answer (make-bytevector largest-answer)])
      (lock-object text)
      (lock-object answer)
      (let ([size (with-mutex asking
                    (res-query (object->reference-address text) class-internet type (object->reference-address answer) largest-answer))])
        (unlock-object text)
        (unlock-object answer)
        (if (fx< size 12) '() (guard (c [(serious-condition? c) '()]) (read-dns-answer answer type))))))

  ;;; Files

  (define longest-file 100000)

  (define client #f)
  (define client-mutex (make-mutex))

  (define (http-client)
    (with-mutex client-mutex
      (unless client (set! client (make-http-client)))
      client))

  ;; A redirect, which could lead away from HTTPS, is not followed.
  (define fetch-configuration
    (case-lambda
      [(url) (fetch-configuration url #f)]
      [(url certificates)
       (guard (c [(http-error? c) (values #f #f)])
         (call-with-http-response (http-client) "GET" url '() #f
           (http-options [timeout 5000] [max-redirects 0] [ca-file certificates])
           (lambda (response body)
             (let ([bytes (get-bytevector-n body (fx+ longest-file 1))] [status (http-response-status response)])
               (values (and (eqv? status 200) (bytevector? bytes) (fx<= (bytevector-length bytes) longest-file) (utf8->string bytes))
                       status)))))]))

  (define (elements node name)
    (if (html-element? node)
        (let ([below (apply append (map (lambda (child) (elements child name)) (html-element-children node)))])
          (if (string=? (html-element-name node) name) (cons node below) below))
        '()))

  (define (text-of node)
    (cond
      [(html-text? node) (html-text-data node)]
      [(html-element? node) (apply string-append (map text-of (html-element-children node)))]
      [else ""]))

  (define (attribute node name)
    (let ([found (find (lambda (a) (string=? (html-attribute-name a) name)) (html-element-attributes node))])
      (and found (html-attribute-value found))))

  (define (field node name)
    (let ([found (elements node name)]) (if (null? found) "" (trim (text-of (car found))))))

  (define password-words '("password-cleartext" "plain" "password-encrypted" "secure"))

  ;; A user name the file writes out is nobody's here, so it stands for the
  ;; whole address.
  (define (server-in node type sockets)
    (let ([host (string-downcase (field node "hostname"))] [port (decimal (field node "port"))]
          [socket (assoc (string-upcase (field node "sockettype")) sockets)])
      (and (equal? (attribute node "type") type) (host-name? host) (port-number? port) socket
           (cons (exists (lambda (way) (and (member (trim (text-of way)) password-words) #t)) (elements node "authentication"))
                 (make-server host port (cdr socket)
                   (if (string=? (field node "username") "%EMAILLOCALPART%") 'local-part 'whole))))))

  ;; What nests deeper than a page may is no such file.
  (define (read-configuration text)
    (let* ([nodes (guard (c [(serious-condition? c) '()]) (html-document-children (read-html text)))]
           [servers (lambda (tag type sockets)
                      (filter values
                        (map (lambda (node) (server-in node type sockets)) (apply append (map (lambda (node) (elements node tag)) nodes)))))]
           [first-of (lambda (found) (or (find car found) (and (pair? found) (car found))))]
           [in (first-of (servers "incomingserver" "imap" '(("SSL" . tls))))]
           [out (first-of (servers "outgoingserver" "smtp" '(("SSL" . tls) ("STARTTLS" . starttls))))])
      (if (and in out)
          (values (and (car in) (car out)) (cdr in) (cdr out))
          (values #f #f #f))))

  ;;; Asking them all

  ;; What a source said: a finding, answered when it was reached and named no
  ;; servers, or silent.
  (define (from-file fetch url named-by provider)
    (let-values ([(text status) (fetch url)])
      (let-values ([(password? receiving sending) (if text (read-configuration text) (values #f #f #f))])
        (cond
          [receiving (make-finding receiving sending password? named-by provider)]
          [status 'answered]
          [else 'silent]))))

  ;; The port tells the encryption, whatever the record is called: a
  ;; provider's _submission record can name 465.
  (define (srv-server record security)
    (make-server (cadr record) (caddr record) (case (caddr record) [(465) 'tls] [(587) 'starttls] [else security]) 'whole))

  (define (from-srv query domain provider)
    (define (records service)
      (filter (lambda (r) (and (host-name? (cadr r)) (port-number? (caddr r))))
              (query (string-append service "._tcp." domain) type-srv)))
    (let* ([in (records "_imaps")] [tls-out (records "_submissions")]
           [out (if (null? tls-out) (records "_submission") tls-out)])
      (if (and (pair? in) (pair? out))
          (make-finding (srv-server (car in) 'tls) (srv-server (car out) (if (null? tls-out) 'starttls 'tls)) #t 'dns provider)
          'answered)))

  (define (file-sources fetch domain provider)
    (map (lambda (address named-by) (lambda () (from-file fetch (string-append "https://" address) named-by provider)))
         (list (format "autoconfig.~a/mail/config-v1.1.xml" domain)
               (format "~a/.well-known/autoconfig/mail/config-v1.1.xml" domain)
               (format "autoconfig.thunderbird.net/v1.1/~a" domain))
         '(domain domain list)))

  (define (takes-password? said) (and (finding? said) (finding-takes-password? said)))

  ;; A better source that has not answered is waited for; a worse one is not.
  (define (settled? all)
    (let loop ([all all])
      (or (null? all) (takes-password? (car all)) (and (car all) (loop (cdr all))))))

  (define (best all) (or (find takes-password? all) (find finding? all)))

  ;; A thread whose answer nobody waits for any more ends by itself.
  (define (ask-at-once groups enough? seconds)
    (let* ([mutex (make-mutex)] [changed (make-condition)] [count (apply + (map length groups))] [said (make-vector count #f)]
           [until (add-duration (current-time) (make-time 'time-duration 0 seconds))])
      (let loop ([groups groups] [i 0])
        (unless (null? groups)
          (let ([thunks (car groups)])
            (fork-thread
              (lambda ()
                (for-each
                  (lambda (thunk i)
                    (let ([answer (guard (c [(serious-condition? c) 'silent]) (thunk))])
                      (with-mutex mutex
                        (vector-set! said i answer)
                        (condition-signal changed))))
                  thunks (iota* i (length thunks)))))
            (loop (cdr groups) (fx+ i (length thunks))))))
      (with-mutex mutex
        (let wait ()
          (let ([now (vector->list said)])
            (if (or (enough? now) (not (condition-wait changed mutex until))) (vector->list said) (wait)))))))

  (define (iota* start n) (map (lambda (i) (fx+ start i)) (iota n)))

  ;; Never an ending that belongs to nobody, such as co.uk. One this rule
  ;; misses is asked as if it were a provider's, and is shown by its name.
  (define (names-above host)
    (let loop ([labels (cdr (split host #\.))] [names '()])
      (if (or (null? labels) (null? (cdr labels))
              (and (null? (cddr labels)) (fx= (string-length (cadr labels)) 2) (fx<= (string-length (car labels)) 3)))
          (filter host-name? (reverse names))
          (loop (cdr labels) (cons (join labels) names)))))

  (define seconds-a-round 5)

  ;; Of the address only the domain is asked about.
  (define look-up-servers
    (case-lambda
      [(domain deliver) (look-up-servers domain deliver fetch-configuration ask-dns)]
      [(domain deliver fetch query)
       (unless (host-name? domain) (assertion-violation 'look-up-servers "not a domain" domain))
       (unless (procedure? deliver) (assertion-violation 'look-up-servers "not a procedure" deliver))
       (fork-thread
         (lambda () (deliver (guard (c [(serious-condition? c) (make-nothing-found #f #f)]) (look-up domain fetch query)))))
       (void)]))

  ;; The questions to the system's DNS go one after another on one thread,
  ;; the mail host's first, since the second round needs it.
  (define (look-up domain fetch query)
    (define reached? #f)
    (define (note! said) (unless (memq said '(#f silent)) (set! reached? #t)))
    (define (ask names)
      (let* ([provider (lambda (name) (and (not (string=? name domain)) name))]
             [mail-host #f]
             [files (map (lambda (name) (file-sources fetch name (provider name))) names)]
             [records (map (lambda (name) (lambda () (from-srv query name (provider name)))) names)]
             [ask-mail-host (lambda ()
                              (let ([found (filter (lambda (r) (host-name? (cadr r))) (query domain type-mx))])
                                (set! mail-host (and (pair? found) (cadar found)))
                                'answered))]
             [first? (string=? (car names) domain)]
             [answers (ask-at-once
                        (append (map list (apply append files)) (list (if first? (cons ask-mail-host records) records)))
                        (lambda (all) (settled? (in-order all (length names) first?)))
                        seconds-a-round)]
             [ordered (in-order answers (length names) first?)])
        (for-each note! (map (lambda (n) (list-ref answers (fx+ (fx* n 3) 2))) (iota (length names))))
        (values (best ordered) mail-host)))
    (let-values ([(found mail-host) (ask (list domain))])
      (let* ([above (if (or found (not mail-host)) '() (remove domain (names-above mail-host)))]
             [names (if (null? above) '() (if (null? (cdr above)) above (list (car above) (car (last-pair above)))))])
        (let-values ([(found ignored) (if (null? names) (values found #f) (ask names))])
          (if found
              (vouched found domain)
              (make-nothing-found (not reached?) (and mail-host (inside? mail-host domain) mail-host)))))))

  ;; The answers stand as they were asked, every name's three files and then
  ;; the records; the best comes first when each name's own are together.
  (define (in-order answers names mail-host-asked?)
    (let ([records (list-tail answers (fx+ (fx* 3 names) (if mail-host-asked? 1 0)))])
      (apply append
        (map (lambda (n)
               (append (list-head (list-tail answers (fx* 3 n)) 3) (list (list-ref records n))))
             (iota names)))))

  ;; Hosts inside the address's own domain are its own to name, whoever
  ;; told of them: their certificates are for that domain.
  (define (vouched found domain)
    (if (and (inside? (server-host (finding-receiving found)) domain) (inside? (server-host (finding-sending found)) domain))
        (make-finding (finding-receiving found) (finding-sending found) (finding-takes-password? found) 'domain #f)
        found)))
