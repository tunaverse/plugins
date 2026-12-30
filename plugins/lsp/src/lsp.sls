#!tuna
(plugin lsp)
(import (plugins) (ui) (jsonrpc) (projects) (paths) (files) (indentation) (buffers) (document) (views) (layout) (languages) (modes) (commands) (keys) (ask) (faces)
        (completion) (xref) (diagnostics) (docs-at-point) (status-line) (web) (syntax) (outline) (folding) (jobs) (processes) (haml)
        (json-rpc) (rename (only (chezscheme) format) (format %fmt)) (hooks) (options) (tables) (timers)
        (only (net) socket? socket-receive socket-send socket-shutdown! socket-close! make-socket-cancellation socket-cancel!)
        (only (net tcp) tcp-connect) (only (host) host-real-path))

(define %self (current-owner))


(define-record-type (%server %make-server server?)
  (sealed #t)
  (fields command initialization-options configuration root ignored capabilities))

(define-enumeration %capability
  (completion hover signature-help definition declaration type-definition implementation references
   document-highlight document-symbol workspace-symbol code-action formatting range-formatting on-type-formatting rename
   diagnostics code-lens inlay-hint semantic-tokens save-edits folding-range)
  %capability-set)

(define-syntax capabilities
  (lambda (x)
    (syntax-case x ()
      [(_ name ...)
       (for-all (lambda (n)
                  (and (identifier? n)
                       (memq (syntax->datum n)
                             '(completion hover signature-help definition declaration type-definition implementation
                               references document-highlight document-symbol workspace-symbol code-action formatting
                               range-formatting on-type-formatting rename diagnostics code-lens inlay-hint
                               semantic-tokens save-edits folding-range))))
                #'(name ...))
       #'(%capability-set name ...)]
      [_ (syntax-violation 'lsp:capabilities "not a capability" x)])))

(define %no-capabilities (%capability-set))

(define-record-type (%tcp-contact %make-tcp-contact tcp-contact?)
  (sealed #t)
  (fields (immutable host tcp-contact-host) (immutable port tcp-contact-port)))

(define (make-tcp-contact host port)
  (unless (and (string? host) (fx> (string-length host) 0) (not (memv #\nul (string->list host))))
    (assertion-violation 'lsp:make-tcp-contact "not a nonempty host name or IP address without NUL" host))
  (unless (and (fixnum? port) (fx<= 1 port 65535))
    (assertion-violation 'lsp:make-tcp-contact "not a port number from 1 to 65535" port))
  (%make-tcp-contact (string->immutable-string host) port))

;; An IPv6 address holds colons, so it is bracketed, as in a URL, to keep
;; the port apart.
(define (tcp-contact->string contact)
  (unless (tcp-contact? contact)
    (assertion-violation 'lsp:tcp-contact->string "not a TCP contact" contact))
  (let ([host (tcp-contact-host contact)])
    (%fmt (if (memv #\: (string->list host)) "[~a]:~a" "~a:~a") host (tcp-contact-port contact))))

(define (%same-contact? a b)
  (if (and (tcp-contact? a) (tcp-contact? b))
      (and (string=? (tcp-contact-host a) (tcp-contact-host b)) (fx= (tcp-contact-port a) (tcp-contact-port b)))
      (equal? a b)))

(define (%contact-text contact)
  (if (tcp-contact? contact) (tcp-contact->string contact) (%join contact)))

(define (%check-and-make-server command initialization-options configuration root ignored caps)
  (define who 'lsp:server)
  (unless (or (procedure? command) (tcp-contact? command) (and (list? command) (pair? command) (for-all string? command)))
    (assertion-violation who "neither a program and its arguments, a TCP contact nor a procedure" command))
  (unless (or (procedure? root) (not root) (and (list? root) (for-all string? root)))
    (assertion-violation who "neither file names nor a procedure" root))
  (unless (and (enum-set? ignored) (enum-set-subset? ignored (enum-set-universe %no-capabilities)))
    (assertion-violation who "not a set of capabilities" ignored))
  (unless (or (procedure? caps) (list? caps))
    (assertion-violation who "not a JSON object" caps))
  (%make-server command initialization-options configuration root ignored caps))

(define-syntax server
  (lambda (x)
    (define (invalid c) (syntax-violation 'lsp:server "invalid clause" x c))
    (syntax-case x ()
      [(_ command clause ...)
       (let loop ([clauses #'(clause ...)] [given '()])
         (define (given-or n default) (let ([g (assq n given)]) (if g (cdr g) default)))
         (if (null? clauses)
             #`(%check-and-make-server command #,(given-or 'initialization-options #''())
                                       #,(given-or 'configuration #'#f) #,(given-or 'root #'#f)
                                       #,(given-or 'ignored-capabilities #'%no-capabilities)
                                       #,(given-or 'capabilities #''()))
             (let* ([c (car clauses)]
                    [n (syntax-case c () [(k . _) (identifier? #'k) (syntax->datum #'k)] [_ (invalid c)])])
               (when (assq n given)
                 (syntax-violation 'lsp:server "clause given twice" x c))
               (loop (cdr clauses)
                     (cons (case n
                             [(initialization-options configuration root ignored-capabilities capabilities)
                              (syntax-case c () [(_ e) (cons n #'e)] [_ (invalid c)])]
                             [else (invalid c)])
                           given)))))])))

(tables:define-table servers
  "Maps a server's name to its description, made with lsp:server.")

(tables:define-table language-servers
  "Maps a language, as languages:of gives a mode's, to the servers its buffers get: a list whose elements are each a server's name or a list of names, of which the first whose program is found serves.")

(define (%exported-name id)
  (let ([owner (current-owner)])
    (if (member owner '((init) (repl)))
        id
        (string->symbol
          (call-with-string-output-port
            (lambda (p)
              (let loop ([parts owner])
                (display (car parts) p)
                (unless (null? (cdr parts))
                  (put-char p #\/)
                  (loop (cdr parts))))
              (put-char p #\:)
              (display id p)))))))

(define (%define-server! id description)
  (let ([name (%exported-name id)])
    (tables:set! servers name description)
    name))

(define-syntax define-server
  (lambda (x)
    (syntax-case x ()
      [(_ id command clause ...)
       (identifier? #'id)
       #'(define-public id (%define-server! 'id (server command clause ...)))]
      [_ (syntax-violation 'lsp:define-server "expected (lsp:define-server id command-expr clause ...)" x)])))

(options:define-option autoshutdown? #f boolean? "Whether a connection shuts down when its last buffer is killed.")

(options:define-option autoreconnect 3 (lambda (v) (or (boolean? v) (and (real? v) (>= v 0))))
  "Whether a connection whose server ends without being asked starts again: #t always, #f never, or a number: when it had run that many seconds, until it has ended so five times in three minutes.")

(options:define-option connect-timeout 30 (lambda (v) (and (real? v) (> v 0)))
  "Seconds a server has to answer initialize before it is stopped, and, for a server reached by host and port, first to accept the connection.")

(options:define-option send-process-id? #t boolean? "Whether initialize carries Tuna's process id.")

(options:define-option send-changes-delay 0.5 (lambda (v) (and (real? v) (>= v 0)))
  "Seconds without an edit before the edits so far are sent.")

(options:define-option extend-to-xref? #f boolean?
  "Whether a file outside the connection's root that xref reaches from a managed buffer is managed by the same connection.")

(options:define-option ignored-capabilities %no-capabilities
  (lambda (v) (and (enum-set? v) (enum-set-subset? v (enum-set-universe %no-capabilities))))
  "The features no connection gives, even when its server offers them.")

(options:define-option highlight-delay 0.5 (lambda (v) (and (real? v) (>= v 0)))
  "Seconds of idleness after a command before lsp:highlight runs.")

(options:define-option code-action-hint? #t boolean? "Whether lsp:code-action-hint asks the servers.")

(options:define-option report-progress? #t boolean? "Whether the status line shows servers' work in progress.")

(options:define-option on-type-formatting? #f boolean?
  "Whether typing a character a server names for on-type formatting asks it for edits, which apply only if the buffer has not changed since.")

(define-syntax confirmation
  (lambda (x)
    (syntax-case x ()
      [(_ name) (and (identifier? #'name) (memq (syntax->datum #'name) '(never unvisited always))) #''name]
      [_ (syntax-violation 'lsp:confirmation "not a confirmation" x)])))

(options:define-option scheme-programs '("tuna") (lambda (v) (and (list? v) (for-all string? v)))
  "The programs that czlsp's library folders are asked of. A plugin file's first line, as #!tuna, names its program; one not listed here is never run.")

(options:define-option confirm-edits 'unvisited (lambda (v) (memq v '(never unvisited always)))
  "When an edit from a server asks first: never, unvisited or always.")

(hooks:define-hook connected "Called with a connection once its server has answered initialize.")

(hooks:define-hook managed "Called with a buffer when a connection starts or stops managing it, with the buffer current.")

(hooks:define-hook ended "Called with a connection once it has ended, asked or not, and its buffers are released.")

(tables:define-table request-handlers
  "Maps a method's name to the procedure of a connection and the params that answers a server's request of it.")

(tables:define-table notification-handlers
  "Maps a method's name to the procedure of a connection and the params called with a notification of it.")

(tables:define-table commands
  "Maps a command's name to a procedure of the connection and the command's arguments that runs it in place of asking the server.")

(tables:define-table keymap "Keys in buffers a connection manages.")

(tables:define-table diagnostic-keymap "Keys active where a server's diagnostic is drawn.")


(define (%ref v . keys)
  (let loop ([v v] [keys keys])
    (cond
      [(null? keys) (if (eq? v 'null) #f v)]
      [(and (list? v) (assoc (car keys) v)) => (lambda (p) (loop (cdr p) (cdr keys)))]
      [else #f])))

(define (%list v) (if (vector? v) (vector->list v) (if (list? v) v '())))

(define (%object? v) (and (list? v) (for-all (lambda (p) (and (pair? p) (string? (car p)))) v)))

(define (%merge a b)
  (fold-left
    (lambda (acc p)
      (let ([old (assoc (car p) acc)])
        (if (and old (%object? (cdr old)) (%object? (cdr p)) (pair? (cdr p)))
            (map (lambda (q) (if (eq? q old) (cons (car p) (%merge (cdr old) (cdr p))) q)) acc)
            (append (remp (lambda (q) (equal? (car q) (car p))) acc) (list p)))))
    a b))


(define (%unreserved? c)
  (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_ #\. #\~ #\/))))

(define (path->uri path)
  (unless (and (string? path) (fx> (string-length path) 0) (char=? (string-ref path 0) #\/))
    (assertion-violation 'lsp:path->uri "not an absolute path" path))
  (call-with-string-output-port
    (lambda (p)
      (put-string p "file://")
      (%bytevector-for-each
        (lambda (byte)
          (let ([c (integer->char byte)])
            (if (and (fx< byte 128) (%unreserved? c))
                (put-char p c)
                (put-string p (string-append "%" (string-upcase (if (fx< byte 16) (string-append "0" (number->string byte 16)) (number->string byte 16))))))))
        (string->utf8 path)))))

(define (%bytevector-for-each f bv)
  (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv))) (f (bytevector-u8-ref bv i))))

(define (%file-uri? uri) (and (string? uri) (fx>= (string-length uri) 7) (string=? (substring uri 0 7) "file://")))

(define (uri->path uri)
  (unless (%file-uri? uri)
    (assertion-violation 'lsp:uri->path "not a file: URI" uri))
  (let* ([s (substring uri 7 (string-length uri))]
         [s (if (and (fx> (string-length s) 0) (char=? (string-ref s 0) #\/)) s
                (let loop ([i 0]) (if (or (fx= i (string-length s)) (char=? (string-ref s i) #\/)) (substring s i (string-length s)) (loop (fx+ i 1)))))])
    (let loop ([i 0] [bytes '()])
      (cond
        [(fx= i (string-length s)) (utf8->string (u8-list->bytevector (reverse bytes)))]
        [(and (char=? (string-ref s i) #\%) (fx< (fx+ i 2) (string-length s)))
         (loop (fx+ i 3) (cons (string->number (substring s (fx+ i 1) (fx+ i 3)) 16) bytes))]
        [else (loop (fx+ i 1) (append (reverse (bytevector->u8-list (string->utf8 (string (string-ref s i))))) bytes))]))))


(define (%split-on s c)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))


(define (%unit encoding)
  (cond
    [(equal? encoding "utf-8") (document:unit bytes)]
    [(equal? encoding "utf-32") (document:unit characters)]
    [else (document:unit utf-16)]))

(define (%utf-8-width c) (let ([n (char->integer c)]) (cond [(fx< n #x80) 1] [(fx< n #x800) 2] [(fx< n #x10000) 3] [else 4])))

(define (%utf-16-width c) (if (fx< (char->integer c) #x10000) 1 2))

(define (%utf-32-width c) 1)

(define (%width-in encoding)
  (cond [(equal? encoding "utf-32") %utf-32-width] [(equal? encoding "utf-8") %utf-8-width] [else %utf-16-width]))

(define (%char-width c encoding) ((%width-in encoding) c))

(define (%measure s encoding)
  (let loop ([i 0] [n 0])
    (if (fx= i (string-length s)) n (loop (fx+ i 1) (fx+ n (%char-width (string-ref s i) encoding))))))

(define (%content-start doc)
  (let ([t (document:token doc 0)]) (if (and (document:node? t) (not (document:atom? t))) 1 0)))

(define (%content-end doc)
  (let ([n (document:length doc)])
    (if (and (fx> n 0) (eq? (document:token doc (fx- n 1)) 'close)) (fx- n 1) n)))

(define (%last-line doc) (document:line doc (%content-end doc)))

(define (%line-end doc line)
  (if (fx< line (%last-line doc))
      (fx- (document:line-start doc (fx+ line 1)) 1)
      (%content-end doc)))

(define (%newlines s)
  (let loop ([i 0] [n 0] [last #f])
    (if (fx= i (string-length s))
        (values n last)
        (if (char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ n 1) i) (loop (fx+ i 1) n last)))))

(define (%atom-width doc q unit) (fx- (document:offset doc (fx+ q 1) unit) (document:offset doc q unit)))

(define (%position doc p encoding)
  (let* ([unit (%unit encoding)] [line (document:line doc p)] [ls (document:line-start doc line)])
    (if (fx= (document:offset doc p (document:unit atoms)) 0)
        (values (fx- line 1) (fx- (document:offset doc p unit) (document:offset doc ls unit)))
        (let ([texts (buffers:atom-texts doc 0 p)])
          (let loop ([ts texts] [extra 0] [from ls] [adjust 0])
            (if (null? ts)
                (values (fx+ (fx- line 1) extra)
                        (fx+ adjust (fx- (document:offset doc p unit) (document:offset doc from unit))))
                (let-values ([(n last) (%newlines (cdar ts))])
                  (let ([q (caar ts)])
                    (cond
                      [(fx< q ls) (loop (cdr ts) (fx+ extra n) from adjust)]
                      [(fx> n 0)
                       (loop (cdr ts) (fx+ extra n) (fx+ q 1)
                             (%measure (substring (cdar ts) (fx+ last 1) (string-length (cdar ts))) encoding))]
                      [else
                       (loop (cdr ts) extra from
                             (fx+ adjust (fx- (%measure (cdar ts) encoding) (%atom-width doc q unit))))])))))))))

(define (%clamp doc p) (fxmax (%content-start doc) (fxmin p (%content-end doc))))

(define (%position-of doc line character encoding)
  (let ([unit (%unit encoding)] [len (%content-end doc)])
    (cond
      [(fx> (fx+ line 1) (%last-line doc)) len]
      [(and (fx= (document:offset doc len (document:unit atoms)) 0))
       (let* ([ls (%clamp doc (document:line-start doc (fx+ line 1)))] [le (%line-end doc (fx+ line 1))]
              [target (fxmin (fx+ (document:offset doc ls unit) (fxmax 0 character)) (document:offset doc le unit))])
         (let loop ([t target])
           (let ([p (guard (c [(not (cancelled? c)) #f]) (document:position doc t unit))])
             (if p (%clamp doc p) (loop (fx- t 1))))))]
      [else (%position-by-walk doc line character encoding)])))

;; Atoms are counted as their texts, which may hold line breaks, so the
;; content is walked from its start.
(define (%position-by-walk doc line character encoding)
  (let* ([start (%content-start doc)] [end (%content-end doc)]
         [texts (buffers:atom-texts doc start end)])
    (let loop ([q start] [l 0] [c 0] [ts texts])
      (cond
        [(fx>= q end) end]
        [(and (fx= l line) (fx>= c character)) q]
        [(fx> l line) q]
        [else
         (let ([t (document:token doc q)])
           (cond
             [(char? t)
              (if (char=? t #\newline)
                  (if (fx= l line) q (loop (fx+ q 1) (fx+ l 1) 0 ts))
                  (loop (fx+ q 1) l (fx+ c (%char-width t encoding)) ts))]
             [(and (pair? ts) (fx= (caar ts) q))
              (let-values ([(n last) (%newlines (cdar ts))])
                (if (fx> n 0)
                    (loop (fx+ q 1) (fx+ l n) (%measure (substring (cdar ts) (fx+ last 1) (string-length (cdar ts))) encoding) (cdr ts))
                    (loop (fx+ q 1) l (fx+ c (%measure (cdar ts) encoding)) (cdr ts))))]
             [else (loop (fx+ q 1) l c ts)]))]))))

(define (%json-position line character) (list (cons "line" line) (cons "character" character)))

(define (%range-at doc start end encoding)
  (let-values ([(sl sc) (%position doc start encoding)] [(el ec) (%position doc end encoding)])
    (list (cons "start" (%json-position sl sc)) (cons "end" (%json-position el ec)))))

(define (%bounds-at doc range encoding)
  (values (%position-of doc (or (%ref range "start" "line") 0) (or (%ref range "start" "character") 0) encoding)
          (%position-of doc (or (%ref range "end" "line") 0) (or (%ref range "end" "character") 0) encoding)))


(define-record-type %conn
  (sealed #t)
  (fields number rpc name root folder contact transport (mutable title) (mutable reported) (mutable caps) (mutable ready?) (mutable docs)
          (mutable encoding) source (mutable started-at) (mutable shutting-down?) (mutable progress)
          (mutable error) (mutable timer) description (mutable waiters)))

(define-record-type %doc
  (sealed #t)
  (fields buffer (mutable path) (mutable language) (mutable mode) (mutable opened?) (mutable sent)
          (mutable changes) (mutable full?) (mutable attached?) (mutable lenses) (mutable lenses-asked)
          (mutable hints) (mutable hints-asked) (mutable tokens-asked) (mutable tokens?)))

(define %conn-count 0)

(define (%next-conn-number!)
  (set! %conn-count (fx+ %conn-count 1))
  %conn-count)

(define %connections '())

(define %by-rpc (make-eq-hashtable))

(define %lost '())

(define %refused (make-weak-eq-hashtable))

;; A buffer refused an attachment that lsp:reconnect joined without it
;; would be released by the next lsp:ensure.
(define %refused-attach (make-weak-eq-hashtable))

(define (%conn-of who c)
  (or (and (jsonrpc:connection? c) (eq-hashtable-ref %by-rpc c #f))
      (assertion-violation who "not a connection" c)))

(define (%conn-or-lost-of who c)
  (or (and (jsonrpc:connection? c)
           (or (eq-hashtable-ref %by-rpc c #f) (find (lambda (conn) (eq? (%conn-rpc conn) c)) %lost)))
      (assertion-violation who "not a connection" c)))

(define (%wait-until conn done?)
  (let loop ()
    (unless (done?)
      (suspend (lambda (resume) (%conn-waiters-set! conn (cons resume (%conn-waiters conn)))))
      (loop))))

(define (%wake! conn)
  (let ([waiters (%conn-waiters conn)])
    (%conn-waiters-set! conn '())
    (for-each (lambda (resume) (resume void)) waiters)))

(define (connection? v) (and (jsonrpc:connection? v) (eq-hashtable-ref %by-rpc v #f) #t))

(define (%live? conn) (eq? (eq-hashtable-ref %by-rpc (%conn-rpc conn) #f) conn))

(define (connections) (map %conn-rpc %connections))

(define (%doc-of conn b) (find (lambda (d) (eq? (%doc-buffer d) b)) (%conn-docs conn)))

(define (%conns-of b) (filter (lambda (conn) (%doc-of conn b)) %connections))

(define (buffer-connections b)
  (unless (buffers:buffer? b)
    (assertion-violation 'lsp:buffer-connections "not a buffer" b))
  (map %conn-rpc (%ordered-conns b)))

(define (%ordered-conns b)
  (let* ([conns (%conns-of b)] [names (%wanted-order b)])
    (append (filter (lambda (n) n) (map (lambda (name) (find (lambda (c) (eq? (%conn-name c) name)) conns)) names))
            (remp (lambda (c) (memq (%conn-name c) names)) conns))))

(define (%wanted-order b)
  (let* ([mode (modes:major-mode b)] [language (languages:of mode)]
         [spec (and language (tables:ref language-servers language #f))])
    (if (list? spec) (apply append (map (lambda (e) (if (list? e) e (list e))) spec)) '())))

;; A connection that ended is still told apart by its server and root,
;; as lsp:ended's entries need.
(define %ended-conns (make-ephemeron-eq-hashtable))

(define (%known-conn-of who c)
  (or (and (jsonrpc:connection? c) (or (eq-hashtable-ref %by-rpc c #f) (eq-hashtable-ref %ended-conns c #f)))
      (assertion-violation who "not a connection" c)))

(define (connection-server c) (%conn-name (%known-conn-of 'lsp:connection-server c)))
(define (connection-root c) (%conn-root (%known-conn-of 'lsp:connection-root c)))
(define (connection-contact c) (%conn-contact (%known-conn-of 'lsp:connection-contact c)))
(define (connection-title c) (%conn-title (%known-conn-of 'lsp:connection-title c)))

;; The endpoint helps choose a connection, but repeated on every message
;; the server sends it is noise, so messages name the server alone.
(define (%conn-speaker conn) (or (%conn-reported conn) (%conn-title conn)))

(define (connection-capability c . keys)
  (apply %ref (%conn-caps (%conn-of 'lsp:connection-capability c)) keys))

(define (%offers? conn feature b)
  (and (%conn-ready? conn)
       (not (enum-set-member? feature (%server-ignored (%conn-description conn))))
       (not (enum-set-member? feature (if b (buffers:with-buffer b (ignored-capabilities)) (ignored-capabilities))))
       (let ([caps (%conn-caps conn)])
         (define (on? key) (let ([v (%ref caps key)]) (and v (not (eq? v #f)))))
         (case feature
           [(completion) (on? "completionProvider")]
           [(hover) (on? "hoverProvider")]
           [(signature-help) (on? "signatureHelpProvider")]
           [(definition) (on? "definitionProvider")]
           [(declaration) (on? "declarationProvider")]
           [(type-definition) (on? "typeDefinitionProvider")]
           [(implementation) (on? "implementationProvider")]
           [(references) (on? "referencesProvider")]
           [(document-highlight) (on? "documentHighlightProvider")]
           [(document-symbol) (on? "documentSymbolProvider")]
           [(workspace-symbol) (on? "workspaceSymbolProvider")]
           [(code-action) (on? "codeActionProvider")]
           [(formatting) (on? "documentFormattingProvider")]
           [(range-formatting) (on? "documentRangeFormattingProvider")]
           [(on-type-formatting) (on? "documentOnTypeFormattingProvider")]
           [(rename) (on? "renameProvider")]
           [(code-lens) (on? "codeLensProvider")]
           [(inlay-hint) (on? "inlayHintProvider")]
           [(semantic-tokens) (on? "semanticTokensProvider")]
           [(save-edits) (let ([sync (%ref caps "textDocumentSync")]) (and (pair? sync) (eq? (%ref sync "willSaveWaitUntil") #t)))]
           [(folding-range) (on? "foldingRangeProvider")]
           [(diagnostics) #t]
           [else #f]))))

(define (%give conns feature b) (filter (lambda (conn) (%offers? conn feature b)) conns))


(define %reported (make-weak-eq-hashtable))

;; Mode hooks run again after each module loads, so each complaint is
;; made once per buffer.
(define (%report-once! b key message)
  (let ([seen (eq-hashtable-ref %reported b '())])
    (unless (member key seen)
      (eq-hashtable-set! %reported b (cons key seen))
      (ask:message message))))

(define (%contact-of description root)
  (let ([command (%server-command description)])
    (if (procedure? command) (command root) command)))

(define (%root-of description path)
  (let* ([folder (%folder-of path)] [root (%server-root description)]
         [found (or (cond
                      [(procedure? root) (root folder)]
                      [(pair? root) (exists (lambda (name) (projects:find-marked folder (list name))) root)]
                      [else #f])
                    (let ([project (projects:find folder)]) (and project (projects:root project))))])
    (and found (%with-slash found))))

(define (%folder-of path)
  (let loop ([i (fx- (string-length path) 1)])
    (if (char=? (string-ref path i) #\/) (substring path 0 (fx+ i 1)) (loop (fx- i 1)))))

(define (%with-slash folder)
  (if (char=? (string-ref folder (fx- (string-length folder) 1)) #\/) folder (string-append folder "/")))

(define %getpid (begin (load-shared-object #f) (foreign-procedure "getpid" () int)))

(define (client-capabilities c)
  (let ([conn (%conn-of 'lsp:client-capabilities c)])
    (%client-capabilities (%conn-description conn))))

(define (%client-capabilities description)
  (let ([extra (%server-capabilities description)])
    (%merge
      `(("general" ("positionEncodings" . #("utf-32" "utf-8" "utf-16")))
        ("workspace"
         ("applyEdit" . #t)
         ("workspaceEdit" ("documentChanges" . #t) ("resourceOperations" . #("create" "rename" "delete")))
         ("configuration" . #t)
         ("workspaceFolders" . #t)
         ("symbol" ("dynamicRegistration" . #f))
         ("executeCommand" ("dynamicRegistration" . #f))
         ("didChangeConfiguration" ("dynamicRegistration" . #f))
         ("diagnostics" ("refreshSupport" . #f))
         ("codeLens" ("refreshSupport" . #t))
         ("inlayHint" ("refreshSupport" . #t))
         ("semanticTokens" ("refreshSupport" . #t))
         ("foldingRange" ("refreshSupport" . #t)))
        ("textDocument"
         ("synchronization" ("dynamicRegistration" . #f) ("willSave" . #t) ("willSaveWaitUntil" . #t) ("didSave" . #t))
         ("completion" ("dynamicRegistration" . #f)
          ("completionItem" ("snippetSupport" . #f) ("deprecatedSupport" . #t)
           ("documentationFormat" . #("markdown" "plaintext"))
           ("resolveSupport" ("properties" . #("documentation" "details" "additionalTextEdits")))
           ("tagSupport" ("valueSet" . #(1))) ("insertReplaceSupport" . #f))
          ("contextSupport" . #t))
         ("hover" ("dynamicRegistration" . #f) ("contentFormat" . #("markdown" "plaintext")))
         ("signatureHelp" ("dynamicRegistration" . #f)
          ("signatureInformation" ("parameterInformation" ("labelOffsetSupport" . #t))
           ("documentationFormat" . #("markdown" "plaintext")) ("activeParameterSupport" . #t)))
         ("references" ("dynamicRegistration" . #f))
         ("definition" ("dynamicRegistration" . #f) ("linkSupport" . #t))
         ("declaration" ("dynamicRegistration" . #f) ("linkSupport" . #t))
         ("implementation" ("dynamicRegistration" . #f) ("linkSupport" . #t))
         ("typeDefinition" ("dynamicRegistration" . #f) ("linkSupport" . #t))
         ("documentHighlight" ("dynamicRegistration" . #f))
         ("documentSymbol" ("dynamicRegistration" . #f) ("hierarchicalDocumentSymbolSupport" . #t))
         ("codeAction" ("dynamicRegistration" . #f) ("resolveSupport" ("properties" . #("edit" "command")))
          ("dataSupport" . #t) ("isPreferredSupport" . #t)
          ("codeActionLiteralSupport"
           ("codeActionKind" ("valueSet" . #("quickfix" "refactor" "refactor.extract" "refactor.inline"
                                             "refactor.rewrite" "source" "source.organizeImports")))))
         ("formatting" ("dynamicRegistration" . #f))
         ("rangeFormatting" ("dynamicRegistration" . #f))
         ("onTypeFormatting" ("dynamicRegistration" . #f))
         ("rename" ("dynamicRegistration" . #f) ("prepareSupport" . #t))
         ("publishDiagnostics" ("relatedInformation" . #f) ("versionSupport" . #t) ("codeDescriptionSupport" . #f)
          ("tagSupport" ("valueSet" . #(1 2))))
         ("diagnostic" ("dynamicRegistration" . #f) ("relatedDocumentSupport" . #f))
         ("codeLens" ("dynamicRegistration" . #f))
         ("inlayHint" ("dynamicRegistration" . #f))
         ("foldingRange" ("dynamicRegistration" . #f) ("lineFoldingOnly" . #f) ("foldingRange" ("collapsedText" . #t)))
         ("semanticTokens" ("dynamicRegistration" . #f) ("requests" ("range" . #t) ("full" . #t))
          ("tokenTypes" . ,(list->vector (map car (tables:entries semantic-token-types))))
          ("tokenModifiers" . ,(list->vector (map car (tables:entries semantic-token-modifiers))))
          ("formats" . #("relative")) ("overlappingTokenSupport" . #f) ("multilineTokenSupport" . #f)
          ("augmentsSyntaxTokens" . #t)))
        ("window" ("showDocument" ("support" . #t)) ("workDoneProgress" . #t)
         ("showMessage" ("messageActionItem" ("additionalPropertiesSupport" . #f)))))
      (if (procedure? extra) '() extra))))

;; The transport's threads run this code, so none of it may be a top-level
;; definition, which can change under a running thread.
(module %tcp
  (tcp-open tcp-start! tcp-send! tcp-close! tcp-await-connection tcp-failure tcp-abort-all!)

  ;; The mutex guards socket, outbox, closing?, asked?, trouble and left,
  ;; the threads still to end, the last of which closes the socket. outcome
  ;; and waiters are the main thread's.
  (define-record-type transport
    (sealed #t)
    (fields host port seconds cancel mutex wake
            (mutable socket) (mutable outbox) (mutable closing?) (mutable asked?) (mutable trouble) (mutable left)
            (mutable outcome) (mutable waiters))
    (protocol
      (lambda (new)
        (lambda (host port seconds)
          (new host port seconds (make-socket-cancellation) (make-mutex) (make-condition)
               #f '() #f #f #f 2 #f '())))))

  (define live '())

  (define-syntax with-transport-lock
    (syntax-rules ()
      [(_ t e1 e2 ...)
       (call-with-cancellation-masked (lambda (restore) (with-mutex (transport-mutex t) e1 e2 ...)))]))

  ;; A peer that stops reading would hold a closing connection's last
  ;; messages, and so the connection, forever; it gets as long as
  ;; lsp:shutdown gives a server to exit.
  (define drain-seconds 1.5)

  (define (tcp-open host port seconds)
    (let ([t (make-transport host port seconds)])
      (set! live (cons t live))
      t))

  (define (tcp-start! t c)
    (fork-task (lambda (restore) (dynamic-wind void (lambda () (connect-and-read t c)) (lambda () (thread-ended! t)))))
    (fork-task (lambda (restore) (dynamic-wind void (lambda () (write-loop t)) (lambda () (thread-ended! t))))))

  (define (tcp-send! t bytes)
    (with-transport-lock t
      (unless (transport-closing? t)
        (transport-outbox-set! t (cons bytes (transport-outbox t)))
        (condition-signal (transport-wake t)))))

  ;; Cancelling a connected transport at once would drop what was queued
  ;; before the close, such as an exit notification, so its writer cancels
  ;; once that is sent.
  (define (tcp-close! t)
    (if (with-transport-lock t
          (transport-asked?-set! t #t)
          (transport-closing?-set! t #t)
          (condition-broadcast (transport-wake t))
          (transport-socket t))
        (timers:run-after drain-seconds (lambda () (socket-cancel! (transport-cancel t))))
        (socket-cancel! (transport-cancel t))))

  (define (tcp-abort-all!)
    (for-each
      (lambda (t)
        (with-transport-lock t
          (transport-asked?-set! t #t)
          (transport-closing?-set! t #t)
          (condition-broadcast (transport-wake t)))
        (socket-cancel! (transport-cancel t)))
      live))

  (define (tcp-await-connection t)
    (unless (transport-outcome t)
      (suspend (lambda (resume) (transport-waiters-set! t (cons resume (transport-waiters t))))))
    (eq? (transport-outcome t) #t))

  (define (tcp-failure t)
    (let ([outcome (transport-outcome t)]) (and (condition? outcome) outcome)))

  (define (settle! t outcome)
    (transport-outcome-set! t outcome)
    (let ([waiters (transport-waiters t)])
      (transport-waiters-set! t '())
      (for-each (lambda (resume) (resume void)) waiters)))

  (define (end! t c status) (jsonrpc:ended! c status))

  (define (connect-and-read t c)
    ;; Whatever ends the connect, the connection must end, or a waiting
    ;; lsp:disconnect would wait for it forever.
    (let* ([s (guard (e [(not (cancelled? e)) e])
                (tcp-connect (transport-host t) (transport-port t) (transport-seconds t) (transport-cancel t)))]
           [connected? (and (socket? s)
                            (with-transport-lock t
                              (and (not (transport-closing? t))
                                   (begin
                                     (transport-socket-set! t s)
                                     (condition-broadcast (transport-wake t))
                                     #t))))])
      (cond
        [connected?
         (spawn-task (lambda (restore) (settle! t #t)))
         (read-loop t c s)]
        [else
         (when (socket? s) (socket-close! s))
         (let ([outcome (with-transport-lock t
                          (transport-closing?-set! t #t)
                          (condition-broadcast (transport-wake t))
                          (if (or (transport-asked? t) (socket? s)) 'closed s))])
           (spawn-task (lambda (restore) (settle! t outcome) (end! t c 'closed))))])))

  (define (read-loop t c s)
    (let loop ()
      (let ([got (guard (e [(not (cancelled? e)) e]) (socket-receive s 65536 #f (transport-cancel t)))])
        (if (bytevector? got)
            (begin
              (spawn-task (lambda (restore) (jsonrpc:receive! c got)))
              (loop))
            (let-values ([(status asked?) (with-transport-lock t
                                            (transport-closing?-set! t #t)
                                            (condition-broadcast (transport-wake t))
                                            (values (cond
                                                      [(transport-asked? t) 'closed]
                                                      [(transport-trouble t)]
                                                      [(eof-object? got) 'closed]
                                                      [else got])
                                                    (transport-asked? t)))])
              ;; A peer that ends its side but stops reading would hold the
              ;; writer in a send, and the socket open, for good.
              (unless asked? (socket-cancel! (transport-cancel t)))
              (spawn-task (lambda (restore) (end! t c status))))))))

  ;; Shutting the socket down tells the peer at once, and cancelling wakes
  ;; the reader, which a peer that keeps the connection open would leave
  ;; waiting.
  (define (write-loop t)
    (let loop ()
      (let ([work (with-mutex (transport-mutex t)
                    (let wait ()
                      (cond
                        [(and (transport-socket t) (pair? (transport-outbox t)))
                         (let ([work (reverse (transport-outbox t))])
                           (transport-outbox-set! t '())
                           work)]
                        [(transport-closing? t) #f]
                        [else (condition-wait (transport-wake t) (transport-mutex t)) (wait)])))])
        (when (and work
                   (guard (e [(not (cancelled? e))
                              (with-mutex (transport-mutex t)
                                (unless (transport-trouble t) (transport-trouble-set! t e)))
                              #f])
                     (for-each (lambda (bytes) (socket-send (transport-socket t) bytes #f (transport-cancel t))) work)
                     #t))
          (loop))))
    (let ([s (with-mutex (transport-mutex t)
               (transport-closing?-set! t #t)
               (transport-socket t))])
      (when s (guard (e [(i/o-error? e) (void)]) (socket-shutdown! s))))
    (socket-cancel! (transport-cancel t)))

  ;; A transport stays live until both threads end, so exit can still
  ;; cancel a writer the peer has stopped reading from.
  (define (thread-ended! t)
    (let-values ([(last? s) (with-mutex (transport-mutex t)
                              (transport-left-set! t (fx- (transport-left t) 1))
                              (values (fx= (transport-left t) 0) (transport-socket t)))])
      (when last?
        (when s (socket-close! s))
        (spawn-task (lambda (restore) (set! live (remq t live))))))))

(import %tcp)

(define (%start! name description root folder)
  (let* ([contact (%contact-of description root)]
         [source (call-as-owner %self (lambda () (diagnostics:make-source)))]
         [handlers (jsonrpc:handlers
                     [request %on-request]
                     [notification %on-notification]
                     [cancel (lambda (rpc id) (jsonrpc:notify rpc "$/cancelRequest" (list (cons "id" id))))]
                     [exit %on-exit])]
         [transport (and (tcp-contact? contact)
                         (tcp-open (tcp-contact-host contact) (tcp-contact-port contact) (%connect-seconds)))]
         [rpc (call-as-owner %self
                (lambda ()
                  (if transport
                      (let ([rpc (jsonrpc:open (symbol->string name)
                                   (lambda (bytes) (tcp-send! transport bytes))
                                   (lambda () (tcp-close! transport))
                                   handlers)])
                        (tcp-start! transport rpc)
                        rpc)
                      (jsonrpc:start (symbol->string name) contact handlers (processes:options [directory folder])))))]
         [conn (make-%conn (%next-conn-number!) rpc name root folder contact transport (%title-of contact) #f '() #f '() "utf-16" source (real-time)
                           #f #f #f #f description '())])
    (eq-hashtable-set! %by-rpc rpc conn)
    (set! %connections (append %connections (list conn)))
    (set! %lost (remp (lambda (lost) (and (eq? (%conn-name lost) name) (equal? (%conn-root lost) root))) %lost))
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%initialize! conn)))))
    conn))

(define (%connect-seconds)
  (let ([seconds (connect-timeout)]) (and (not (infinite? seconds)) seconds)))

(define (%title-of contact)
  (if (tcp-contact? contact)
      (tcp-contact->string contact)
      (let ([p (car contact)])
        (let loop ([i (fx- (string-length p) 1)])
          (cond [(fx< i 0) p] [(char=? (string-ref p i) #\/) (substring p (fx+ i 1) (string-length p))] [else (loop (fx- i 1))])))))

(define (%initialize! conn)
  (when (and (or (not (%conn-transport conn)) (tcp-await-connection (%conn-transport conn)))
             (not (%conn-shutting-down? conn)))
    (%send-initialize! conn))
  (%wake! conn))

(define (%send-initialize! conn)
  (let* ([description (%conn-description conn)] [root (%conn-root conn)]
         [options (let ([o (%server-initialization-options description)]) (if (procedure? o) (o root) o))])
    (guard (c [(not (cancelled? c))
               ;; A connection asked to end may end while it initializes,
               ;; which is then no error.
               (unless (and (%conn-shutting-down? conn) (jsonrpc:ended? c))
                 (%conn-error-set! conn (%condition-text c))
                 (report c))
               (when (jsonrpc:running? (%conn-rpc conn))
                 (when (%conn-transport conn) (%conn-shutting-down?-set! conn #t))
                 (jsonrpc:stop! (%conn-rpc conn)))])
      (let ([result (jsonrpc:request (%conn-rpc conn) "initialize"
                      `(("processId" . ,(if (and (send-process-id?) (not (%conn-transport conn))) (%getpid) 'null))
                        ("clientInfo" ("name" . "Tuna"))
                        ("rootPath" . ,(or root 'null))
                        ("rootUri" . ,(if root (path->uri root) 'null))
                        ("workspaceFolders" . ,(%workspace-folders root))
                        ("capabilities" . ,(%client-capabilities description))
                        ("initializationOptions" . ,options))
                      (%connect-seconds))])
        (%conn-caps-set! conn (or (%ref result "capabilities") '()))
        (let ([name (%ref result "serverInfo" "name")])
          (when (string? name)
            (%conn-reported-set! conn name)
            (%conn-title-set! conn (if (%conn-transport conn) (%fmt "~a ~a" name (tcp-contact->string (%conn-contact conn))) name))))
        (%conn-encoding-set! conn (or (%ref result "capabilities" "positionEncoding") "utf-16"))
        (jsonrpc:notify (%conn-rpc conn) "initialized" '())
        (%send-configuration! conn)
        (%conn-ready?-set! conn #t)
        (for-each (lambda (d) (when (buffers:live? (%doc-buffer d)) (%open! conn d))) (%conn-docs conn))
        (connected (%conn-rpc conn))))))

(define (%workspace-folders root)
  (if root (vector (list (cons "uri" (path->uri root)) (cons "name" root))) 'null))

(define (%condition-text c)
  (if (message-condition? c) (condition-message c) (%fmt "~a" c)))

(define (%configuration-of description folder)
  (let ([c (%server-configuration description)]) (if (procedure? c) (c folder) c)))

(define (%send-configuration! conn)
  (jsonrpc:notify (%conn-rpc conn) "workspace/didChangeConfiguration"
    (list (cons "settings" (or (%configuration-of (tables:ref servers (%conn-name conn) (%conn-description conn)) (%conn-root conn)) '())))))


(define (%language-id b) (languages:of (modes:major-mode b)))

(define (%text b) (let ([doc (buffers:document b)]) (buffers:text-between doc 0 (document:length doc))))

(define (%open! conn d)
  (let ([b (%doc-buffer d)])
    (%doc-opened?-set! d #t)
    (%doc-changes-set! d '())
    (%doc-sent-set! d (buffers:version b))
    (jsonrpc:notify (%conn-rpc conn) "textDocument/didOpen"
      `(("textDocument" ("uri" . ,(path->uri (%doc-path d))) ("languageId" . ,(%doc-language d))
                        ("version" . ,(buffers:version b)) ("text" . ,(%text b)))))
    (%pull-diagnostics! conn d (buffers:version b))
    (%ask-lenses! conn d)
    (%ask-all-drawn! conn d)))

(define (%close! conn d)
  (when (and (%doc-opened? d) (jsonrpc:running? (%conn-rpc conn)) (%conn-ready? conn))
    (%flush! conn)
    (jsonrpc:notify (%conn-rpc conn) "textDocument/didClose" `(("textDocument" ("uri" . ,(path->uri (%doc-path d)))))))
  (%doc-opened?-set! d #f))

(define (%manage! conn b path)
  (let ([d (make-%doc b path (%language-id b) (modes:major-mode b) #f (buffers:version b) '() #f #f #f #f #f #f #f #f)]
        [first? (null? (%conns-of b))])
    (%conn-docs-set! conn (append (%conn-docs conn) (list d)))
    (%set-up-buffer! b first?)
    (when (%conn-ready? conn) (%open! conn d))
    (%add-doc-entries! conn b)
    (buffers:with-buffer b (managed b))
    d))

(define (%release! conn b)
  (let ([d (%doc-of conn b)])
    (when d
      (%close! conn d)
      (%remove-doc-entries! conn b)
      (%conn-docs-set! conn (remq d (%conn-docs conn)))
      (diagnostics:clear! (%conn-source conn) b)
      (%draw-lenses! b)
      (%draw-hints! b)
      (%tokens-released! d b)
      (when (null? (%conns-of b)) (%tear-down-buffer! b))
      (when (buffers:live? b) (buffers:with-buffer b (managed b))))))

(modes:define-minor-mode managed?
  "Whether a language server manages the buffer, or the current buffer when none is given."
  (state args
    (let ([b (if (null? args) (buffers:current) (car args))])
      (and b (buffers:buffer? b) (pair? (%conns-of b)) #t)))
  (keymap keymap))

;; The local values and entries a managed buffer has, set as the plugin's
;; own changes, so they go when the buffer is managed no longer.
(define (%set-up-buffer! b first?)
  (when first?
    (call-as-owner %self
      (lambda ()
        (buffers:with-buffer b
          (options:set-local! diagnostics:mode #t docs-at-point:strategy docs-at-point:all xref:prompt-for-identifier #f)
          (hooks:add-local! buffers:after-edit %after-edit)
          (hooks:add-local! completion:find-region completion-region)
          (hooks:add-local! xref:backends xref-backend)
          (hooks:add-local! docs-at-point:sources code-action-hint 80))))))

(define (%tear-down-buffer! b)
  (when (buffers:live? b)
    (call-as-owner %self
      (lambda ()
        (buffers:with-buffer b
          (options:unset-local! diagnostics:mode docs-at-point:strategy xref:prompt-for-identifier)
          (hooks:remove-local! buffers:after-edit %after-edit)
          (hooks:remove-local! completion:find-region completion-region)
          (hooks:remove-local! xref:backends xref-backend)
          (hooks:remove-local! docs-at-point:sources code-action-hint))))))

(define (%find-conn name root)
  (find (lambda (c) (and (eq? (%conn-name c) name) (equal? (%conn-root c) root) (not (%conn-shutting-down? c)))) %connections))

(define (%resolve b element)
  (let loop ([names (if (list? element) element (list element))])
    (cond
      [(null? names)
       (%report-once! b (cons 'not-found element)
         (%fmt "lsp: no server of ~a is installed" (if (list? element) element (list element))))
       #f]
      [else
       (let* ([name (car names)] [description (tables:ref servers name #f)])
         (cond
           [(not description)
            (%report-once! b (cons 'no-server name) (%fmt "lsp: no server is defined as ~a" name))
            (loop (cdr names))]
           [(let ([command (%server-command description)])
              (or (procedure? command) (tcp-contact? command) (processes:program-path (car command))))
            name]
           [else (loop (cdr names))]))])))

(define %xref-reached (make-hashtable string-hash string=?))

(define (%ensurable)
  (let ([b (buffers:current)])
    (and b (files:path b) (not (files:temporary? b)) b)))

(define %undrawn (make-weak-eq-hashtable))

;; Restoring a session visits many files no one looks at, and each would
;; start or join a server, so a buffer waits until a view draws it.
(define (ensure)
  (let ([b (%ensurable)])
    (when b
      (if (views:drawn? b)
          (%ensure-soon! b)
          (eq-hashtable-set! %undrawn b (modes:major-mode b))))))

(define (ensure-now)
  (let ([b (%ensurable)])
    (when b (%ensure! b))))

;; The hook also tells of a view that stopped drawing the buffer, and the
;; buffer may have changed mode since it was asked for.
(define (%ensure-when-drawn view b)
  (let ([mode (eq-hashtable-ref %undrawn b #f)])
    (when (and mode (memq view (views:showing b)) (pair? (views:drawn-ranges view)))
      (if (eq? mode (modes:major-mode b))
          (%ensure-soon! b)
          (eq-hashtable-delete! %undrawn b)))))

;; Finding a root waits for a disk, which neither the visit whose mode
;; hook asks nor a draw does.
(define (%ensure-soon! b)
  (eq-hashtable-delete! %undrawn b)
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (when (and (buffers:live? b) (files:path b))
            (buffers:with-buffer b (%ensure! b))))))))

;; What each buffer was last ensured as. An ensure that a later one follows
;; by the time its roots are found leaves the buffer to that one, as does
;; one whose buffer changed mode, whose hook asks again; a file renamed
;; meanwhile has nothing else to ask for it.
(define %ensuring (make-weak-eq-hashtable))

;; Asks for a root and the user's shutdowns are numbered together. A server
;; the user shut down while a root was looked for would otherwise come back
;; as it is found.
(define %asks 0)
(define %all-shut-down 0)
(define %shut-down (make-hashtable equal-hash equal?))

(define (%next-ask!)
  (set! %asks (fx+ %asks 1))
  %asks)

(define (%note-shut-down! conn) (hashtable-set! %shut-down (cons (%conn-name conn) (%conn-root conn)) (%next-ask!)))

(define (%shut-down-since? asked name root)
  (fx< asked (fxmax %all-shut-down (hashtable-ref %shut-down (cons name root) 0))))

;; A server here would read the file by its name here.
(define (%elsewhere? path) (not (string=? (paths:computer path) "/")))

(define (%ensure! b)
  (eq-hashtable-delete! %undrawn b)
  (eq-hashtable-delete! %refused b)
  (eq-hashtable-delete! %ensuring b)
  (let* ([path (files:path b)] [mode (modes:major-mode b)] [language (languages:of mode)]
         [spec (and language (tables:ref language-servers language #f))])
    (cond
      [(%elsewhere? path) (%release-all! b '())]
      [(not language)
       (%report-once! b 'no-language (%fmt "lsp: ~a has no language" mode))
       (%release-all! b '())]
      [(not spec)
       (%report-once! b (cons 'no-entry language) (%fmt "lsp: no servers are listed for ~a" language))
       (%release-all! b '())]
      [else
       (let* ([wanted (map (lambda (name) (cons name (tables:ref servers name #f)))
                           (filter values (map (lambda (e) (%resolve b e)) spec)))]
              [asked (%next-ask!)] [asking (list path mode)])
         (eq-hashtable-set! %ensuring b asking)
         (let ([roots (map (lambda (server) (%root-of (cdr server) path)) wanted)])
           (when (and (eq? (eq-hashtable-ref %ensuring b #f) asking) (buffers:live? b) (files:path b) (eq? (modes:major-mode b) mode))
             (cond
               [(equal? (files:path b) path)
                (eq-hashtable-delete! %ensuring b)
                (%serve! b path mode wanted roots asked)]
               [else (%ensure! b)]))))])))

(define (%serve! b path mode wanted roots asked)
  (for-each
    (lambda (conn)
      (let ([d (%doc-of conn b)])
        (when (or (and (not (%doc-attached? d)) (not (assq (%conn-name conn) wanted)))
                  (not (eq? (%doc-mode d) mode))
                  (not (equal? (%doc-path d) path)))
          (%release! conn b))))
    (%conns-of b))
  (for-each
    (lambda (server root)
      (let* ([name (car server)] [description (cdr server)]
             [reached (and (extend-to-xref?) (hashtable-ref %xref-reached path #f))]
             [found (%find-conn name root)]
             [conn (cond
                     [(%shut-down-since? asked name root) #f]
                     [(and reached (%conn-name reached) (eq? (%conn-name reached) name) (memq reached %connections))
                      reached]
                     [(not found) (%start! name description root (or root (%folder-of path)))]
                     [(and (not (%doc-of found b)) (%refuse-if-moved! b found description)) #f]
                     [else found])])
        (when (and conn (not (%doc-of conn b))) (%manage! conn b path))))
    wanted roots))

;; A buffer that joined a connection to another endpoint than its server's
;; description now names would send its text where it was not meant to
;; go, so it joins none, and connecting anew is the user's call. A changed
;; command is joined.
(define (%refuse-if-moved! b conn description)
  (let ([live (%conn-contact conn)] [command (%server-command description)])
    (and (or (tcp-contact? live) (not (list? command)))
         (let ([now (%contact-of description (%conn-root conn))])
           (and (or (tcp-contact? live) (tcp-contact? now))
                (not (%same-contact? live now))
                (begin
                  (eq-hashtable-update! %refused b (lambda (conns) (if (memq conn conns) conns (cons conn conns))) '())
                  (%report-once! b (list 'moved (%conn-name conn) (%contact-text live) (%contact-text now))
                    (%fmt "lsp: ~a's connection for ~a is to ~a, but the server now names ~a; lsp:reconnect connects there"
                          (%conn-name conn) (or (%conn-root conn) "files in no project") (%contact-text live) (%contact-text now)))
                  #t))))))

(define (%release-all! b keep)
  (for-each (lambda (conn) (unless (or (memq conn keep) (%doc-attached? (%doc-of conn b))) (%release! conn b))) (%conns-of b)))

(define (%check-attaching b name)
  (unless (and (buffers:buffer? b) (buffers:live? b) (files:path b))
    (assertion-violation 'lsp:attach! "not a buffer visiting a file" b))
  (or (tables:ref servers name #f)
      (assertion-violation 'lsp:attach! (%fmt "no server is defined as ~a" name) name)))

;; Finding the root waits. A caller that attaches several buffers, or that
;; knows the root, gives it, so that nothing ends the connection between
;; one buffer and the next.
(define attach!
  (case-lambda
    [(b name)
     (let* ([description (%check-attaching b name)] [asked (%next-ask!)] [path (files:path b)] [root (%root-of description path)])
       (cond
         [(not (and (buffers:live? b) (files:path b))) #f]
         [(not (equal? (files:path b) path)) (attach! b name)]
         [(%shut-down-since? asked name root) #f]
         [else (attach! b name root)]))]
    [(b name root)
     (let ([description (%check-attaching b name)] [path (files:path b)] [root (and root (%with-slash root))])
       (and (not (%elsewhere? path))
            (%resolve b name)
            (let* ([found (%find-conn name root)]
                   [conn (cond
                           [(not found) (%start! name description root (or root (%folder-of path)))]
                           [(and (not (%doc-of found b)) (%refuse-if-moved! b found description)) #f]
                           [else found])])
              (if conn
                  (begin
                    (%doc-attached?-set! (or (%doc-of conn b) (%manage! conn b path)) #t)
                    (%conn-rpc conn))
                  (begin
                    (eq-hashtable-update! %refused-attach b (lambda (conns) (if (memq found conns) conns (cons found conns))) '())
                    #f)))))]))


;; The text before an edit's start is the same before and after it, so
;; the start is counted on the content after; the end follows from the
;; removed text.
(define (%after-edit b edit)
  (when (buffers:edit-moves? edit)
    (let* ([doc (buffers:document b)] [start (buffers:edit-start edit)]
           [removed (buffers:piece-text (buffers:edit-removed edit))]
           [inserted (buffers:piece-text (buffers:edit-inserted edit))])
      (for-each
        (lambda (conn)
          (let ([d (%doc-of conn b)])
            (when (and d (%doc-opened? d))
              (if (%full-sync? conn)
                  (%doc-full?-set! d #t)
                  (let-values ([(line character) (%position doc start (%conn-encoding conn))])
                    (let-values ([(n last) (%newlines removed)])
                      (let ([end-line (fx+ line n)]
                            [end-character (if (fx> n 0)
                                               (%measure (substring removed (fx+ last 1) (string-length removed)) (%conn-encoding conn))
                                               (fx+ character (%measure removed (%conn-encoding conn))))])
                        (%doc-changes-set! d
                          (cons `(("range" ("start" . ,(%json-position line character)) ("end" . ,(%json-position end-line end-character)))
                                  ("text" . ,inserted))
                                (%doc-changes d)))))))
              (%schedule-flush! conn))))
        (%conns-of b))
      (unless (%server-edits?) (%on-type-format! b edit inserted)))))

(define (%full-sync? conn)
  (let ([sync (%ref (%conn-caps conn) "textDocumentSync")])
    (eqv? (if (pair? sync) (%ref sync "change") sync) 1)))

(define (%schedule-flush! conn)
  (when (%conn-timer conn) (timers:cancel! (%conn-timer conn)))
  (%conn-timer-set! conn
    (call-as-owner %self
      (lambda ()
        (timers:run-after (send-changes-delay) (lambda () (%conn-timer-set! conn #f) (%flush! conn)))))))

(define (%flush! conn)
  (when (%conn-timer conn)
    (timers:cancel! (%conn-timer conn))
    (%conn-timer-set! conn #f))
  (if (and (%conn-ready? conn) (jsonrpc:running? (%conn-rpc conn)))
      (let ([changed (filter values (map (lambda (d) (and (%send-changes! conn d) d)) (%conn-docs conn)))])
        ;; No server yet sends the documents a change affects, so the others
        ;; open on it are asked again, as Eglot does.
        (unless (null? changed)
          (for-each
            (lambda (d)
              (when (and (%doc-opened? d) (buffers:live? (%doc-buffer d)) (not (memq d changed)))
                (%pull-diagnostics! conn d (%doc-sent d))))
            (%conn-docs conn)))
        changed)
      '()))

(define (%send-changes! conn d)
  (let ([b (%doc-buffer d)])
    (and (%doc-opened? d) (buffers:live? b) (not (eqv? (%doc-sent d) (buffers:version b)))
         (let ([changes (if (%doc-full? d) (list (list (cons "text" (%text b)))) (reverse (%doc-changes d)))]
               [version (buffers:version b)])
           (%doc-changes-set! d '())
           (%doc-full?-set! d #f)
           (%doc-sent-set! d version)
           (and (pair? changes)
                (begin
                  (jsonrpc:notify (%conn-rpc conn) "textDocument/didChange"
                    `(("textDocument" ("uri" . ,(path->uri (%doc-path d))) ("version" . ,version))
                      ("contentChanges" . ,(list->vector changes))))
                  (%pull-diagnostics! conn d version)
                  (%ask-lenses! conn d)
                  (%ask-all-drawn! conn d)
                  #t))))))

;; A server may refuse anything before it answers initialize, and a
;; caller cannot tell when that is, so a message waits for it, as does a
;; position, whose unit that answer chooses; once the connection has
;; ended, jsonrpc raises its end for a request and drops a notification.
(define (%await-initialized! conn)
  (%wait-until conn (lambda () (or (%conn-ready? conn) (not (%live? conn))))))

(define request
  (case-lambda
    [(c method params)
     (let ([conn (%conn-of 'lsp:request c)])
       (%await-initialized! conn)
       (%flush! conn)
       (jsonrpc:request (%conn-rpc conn) method params))]
    [(c method params timeout)
     (let ([conn (%conn-of 'lsp:request c)])
       (unless (or (not timeout) (and (real? timeout) (>= timeout 0)))
         (assertion-violation 'lsp:request "not a number of seconds or #f" timeout))
       (%await-initialized! conn)
       (%flush! conn)
       (jsonrpc:request (%conn-rpc conn) method params timeout))]))

(define (notify c method params)
  (let ([conn (%conn-of 'lsp:notify c)])
    (%await-initialized! conn)
    (%flush! conn)
    (jsonrpc:notify (%conn-rpc conn) method params)))

(define (%doc-identifier conn b)
  (list (cons "uri" (path->uri (files:path b)))))

(define (%point-params conn b p)
  (let-values ([(line character) (%position (buffers:document b) p (%conn-encoding conn))])
    `(("textDocument" . ,(%doc-identifier conn b)) ("position" . ,(%json-position line character)))))

(define (range c b start end)
  (let ([conn (%conn-of 'lsp:range c)])
    (%await-initialized! conn)
    (%range-at (buffers:document b) start end (%conn-encoding conn))))

(define (range-bounds c b r version)
  (let ([conn (%conn-of 'lsp:range-bounds c)])
    (%await-initialized! conn)
    (let ([doc (buffers:document-at b version)])
      (unless doc
        (assertion-violation 'lsp:range-bounds "the buffer's log no longer holds the version" version))
      (%bounds-at doc r (%conn-encoding conn)))))

(define (%bounds-now conn b r version)
  (let ([doc (buffers:document-at b version)])
    (and doc
         (let-values ([(s e) (%bounds-at doc r (%conn-encoding conn))])
           (if (fx= version (buffers:version b))
               (cons s e)
               (cons (buffers:map-position-after b s version) (buffers:map-position b e version)))))))


(jobs:define-worker (%read-lines wanted emit)
  (emit
    (map (lambda (entry)
           (let ([path (car entry)] [lines (cdr entry)])
             (cons path
                   (guard (c [#t '()])
                     (call-with-input-file path
                       (lambda (p)
                         (let loop ([n 0] [acc '()])
                           (if (> n (apply max -1 lines))
                               (reverse acc)
                               (let ([line (get-line p)])
                                 (if (eof-object? line)
                                     (reverse acc)
                                     (loop (+ n 1) (if (memv n lines) (cons (cons n line) acc) acc))))))))))))
         wanted)))

(define (%file-lines wanted)
  (if (null? wanted)
      '()
      (suspend
        (lambda (resume)
          (let ([got '()])
            (call-as-owner %self
              (lambda ()
                (jobs:start %read-lines wanted
                  (lambda (v) (set! got v))
                  (lambda (ended) (resume (lambda () got)))))))))))

(define (%character-column text character encoding)
  (let loop ([i 0] [n 0])
    (if (or (fx= i (string-length text)) (fx>= n character))
        i
        (loop (fx+ i 1) (fx+ n (%char-width (string-ref text i) encoding))))))


(define (%severity n)
  (case n [(2) (diagnostics:severity warning)] [(3) (diagnostics:severity info)] [(4) (diagnostics:severity hint)]
        [else (diagnostics:severity error)]))

(define (%details conn d)
  (let* ([tags (%list (%ref d "tags"))] [code (%ref d "code")]
         [origin (or (%ref d "source") (%conn-speaker conn))]
         [code (and code (if (string? code) code (number->string code)))])
    (cond
      [(and (memv 1 tags) (memv 2 tags))
       (diagnostics:details [origin origin] [code code] [tags (diagnostics:tags unnecessary deprecated)] [keymap diagnostic-keymap] [data d])]
      [(memv 1 tags)
       (diagnostics:details [origin origin] [code code] [tags (diagnostics:tags unnecessary)] [keymap diagnostic-keymap] [data d])]
      [(memv 2 tags)
       (diagnostics:details [origin origin] [code code] [tags (diagnostics:tags deprecated)] [keymap diagnostic-keymap] [data d])]
      [else (diagnostics:details [origin origin] [code code] [keymap diagnostic-keymap] [data d])])))

(define (%message d) (let ([m (%ref d "message")]) (if (string? m) m "")))

(define (%report-diagnostics! conn path version items)
  (let* ([b (files:buffer-visiting path)] [d (and b (%doc-of conn b))])
    (cond
      [(not (%offers? conn 'diagnostics (and d b))) (void)]
      [(and d (%doc-opened? d))
       (let* ([v (or version (%doc-sent d))] [doc (and (fx<= v (buffers:version b)) (buffers:document-at b v))])
         (when doc
           (diagnostics:report! (%conn-source conn) b
             (map (lambda (item)
                    (let-values ([(s e) (%bounds-at doc (%ref item "range") (%conn-encoding conn))])
                      (diagnostics:make-diagnostic s (fxmax s e) (%severity (%ref item "severity")) (%message item)
                        (%details conn item))))
                  items)
             v)))]
      [else
       (spawn-task
         (lambda (restore)
           (let* ([lines (apply append (map (lambda (item) (list (or (%ref item "range" "start" "line") 0) (or (%ref item "range" "end" "line") 0))) items))]
                  [read (%file-lines (list (cons path lines)))]
                  [texts (if (pair? read) (cdar read) '())])
             (define (pair-of position)
               (let* ([line (or (%ref position "line") 0)] [text (cdr (or (assv line texts) (cons line "")))])
                 (cons (fx+ line 1) (%character-column text (or (%ref position "character") 0) (%conn-encoding conn)))))
             ;; The server may have exited while the file was read, and its
             ;; exit has cleared its diagnostics.
             (when (%live? conn)
               (diagnostics:report! (%conn-source conn) path
                 (map (lambda (item)
                        (let ([start (pair-of (%ref item "range" "start"))] [end (pair-of (%ref item "range" "end"))])
                          (diagnostics:make-diagnostic start (if (equal? start end) #f end) (%severity (%ref item "severity"))
                            (%message item) (%details conn item))))
                      items))))))])))

(define (%on-publish conn params)
  (let ([uri (%ref params "uri")])
    (when (%file-uri? uri)
      (%report-diagnostics! conn (uri->path uri) (%ref params "version") (%list (%ref params "diagnostics"))))))

(define (%pull-diagnostics! conn d version)
  (when (and (%ref (%conn-caps conn) "diagnosticProvider") (%offers? conn 'diagnostics (%doc-buffer d)))
    (let ([b (%doc-buffer d)] [path (%doc-path d)])
      (jsonrpc:request-async (%conn-rpc conn) "textDocument/diagnostic"
        `(("textDocument" ("uri" . ,(path->uri path))))
        (lambda (result)
          (when (and (buffers:live? b) (equal? (%ref result "kind") "full"))
            (%report-diagnostics! conn path version (%list (%ref result "items")))))
        (lambda (c) (void))))))


(define (%on-request rpc method params)
  (let ([conn (eq-hashtable-ref %by-rpc rpc #f)] [handler (tables:ref request-handlers method #f)])
    (if (and conn handler)
        (handler rpc params)
        (raise (make-json-rpc-error json-rpc-method-not-found-code (string-append "method not found: " method))))))

(define (%on-notification rpc method params)
  (let ([conn (eq-hashtable-ref %by-rpc rpc #f)] [handler (tables:ref notification-handlers method #f)])
    (when (and conn handler) (handler rpc params))))

(define (%configuration-request rpc params)
  (let* ([conn (eq-hashtable-ref %by-rpc rpc #f)]
         [description (tables:ref servers (%conn-name conn) (%conn-description conn))])
    (list->vector
      (map (lambda (item)
             (let* ([scope (%ref item "scopeUri")]
                    [folder (if (string? scope) (guard (c [(not (cancelled? c)) (%conn-root conn)]) (uri->path scope)) (%conn-root conn))]
                    [settings (or (%configuration-of description folder) '())]
                    [section (%ref item "section")])
               (if (string? section)
                   (let ([v (apply %ref settings (%split-on section #\.))]) (if (or (not v) (eq? v #f)) 'null v))
                   settings)))
           (%list (%ref params "items"))))))

(define (%titled-message rpc params)
  (%fmt "~a: ~a" (%conn-speaker (eq-hashtable-ref %by-rpc rpc #f)) (or (%ref params "message") "")))

(define (%show-message-request rpc params)
  (let ([actions (%list (%ref params "actions"))] [message (%titled-message rpc params)])
    (if (null? actions)
        (begin (ask:message message) 'null)
        (ask:choice (string-append message " ")
          (map (lambda (a) (cons (or (%ref a "title") "") a)) actions)))))

(define (%show-document rpc params)
  (let ([uri (%ref params "uri")])
    (if (%file-uri? uri)
        (let ([b (files:visit (uri->path uri))])
          (layout:switch-to-buffer b)
          '(("success" . #t)))
        '(("success" . #f)))))

(define (%apply-edit-request rpc params)
  (let ([conn (eq-hashtable-ref %by-rpc rpc #f)])
    (guard (c [(not (cancelled? c))
               `(("applied" . #f) ("failureReason" . ,(%condition-text c)))])
      (%apply-workspace-edit! conn (%ref params "edit") #f)
      '(("applied" . #t)))))

(define (%progress rpc params)
  (let ([conn (eq-hashtable-ref %by-rpc rpc #f)] [value (%ref params "value")])
    (when conn
      (case (and value (string->symbol (or (%ref value "kind") "")))
        [(begin) (%conn-progress-set! conn (list (or (%ref value "title") "") (%ref value "percentage")))]
        [(report) (when (%conn-progress conn)
                    (%conn-progress-set! conn (list (car (%conn-progress conn)) (%ref value "percentage"))))]
        [(end) (%conn-progress-set! conn #f)]
        [else (void)]))))

(define (%nothing rpc params) 'null)

(define (%on-exit rpc status)
  (let ([conn (eq-hashtable-ref %by-rpc rpc #f)])
    (when conn
      (let ([docs (%conn-docs conn)] [asked? (%conn-shutting-down? conn)]
            [ran (/ (- (real-time) (%conn-started-at conn)) 1000.0)])
        (set! %connections (remq conn %connections))
        (eq-hashtable-delete! %by-rpc rpc)
        (eq-hashtable-set! %ended-conns rpc conn)
        (for-each (lambda (d) (let ([b (%doc-buffer d)]) (when (buffers:live? b) (%remove-doc-entries! conn b)))) docs)
        (diagnostics:clear! (%conn-source conn))
        (for-each
          (lambda (d)
            (let ([b (%doc-buffer d)])
              (when (buffers:live? b)
                (%draw-lenses! b)
                (%draw-hints! b)
                (%tokens-released! d b)
                (when (null? (%conns-of b))
                  (%tear-down-buffer! b)
                  (buffers:with-buffer b (managed b))))))
          docs)
        (ended rpc)
        (%wake! conn)
        (if (%conn-transport conn)
            (%tcp-ended! conn status asked?)
            (%process-ended! conn status asked? ran docs))))))

;; Another program may hold the port once the connection is lost, so it
;; is not made again unasked, whatever lsp:autoreconnect says.
(define (%tcp-ended! conn status asked?)
  (let* ([endpoint (tcp-contact->string (%conn-contact conn))] [failure (tcp-failure (%conn-transport conn))]
         [who (or (%conn-reported conn) (%fmt "lsp: ~a" (%conn-name conn)))])
    (cond
      [failure (ask:message (%fmt "~a could not connect to ~a: ~a" who endpoint (%condition-text failure)))]
      [asked? (ask:message (%fmt "~a disconnected from ~a" who endpoint))]
      [else
       (set! %lost (cons conn %lost))
       (ask:message (%fmt "~a lost its connection to ~a~a; lsp:reconnect connects again" who endpoint
                          (if (condition? status) (string-append ": " (%condition-text status)) "")))])))

(define (%manage-again! conn docs)
  (for-each
    (lambda (d)
      (let ([b (%doc-buffer d)])
        (when (buffers:live? b)
          (%doc-attached?-set! (%manage! conn b (%doc-path d)) (%doc-attached? d)))))
    docs))

;; A server that needs longer than lsp:autoreconnect to fail would be
;; started again for ever. The limits are VS Code's.
(define %crash-limit 5)
(define %crash-window-ms 180000)

(define %crashes (make-hashtable equal-hash equal?))

(define (%crashed-too-often? conn)
  (let* ([key (cons (%conn-name conn) (%conn-root conn))] [now (real-time)]
         [recent (cons now (filter (lambda (at) (< (- now at) %crash-window-ms)) (hashtable-ref %crashes key '())))])
    (hashtable-set! %crashes key recent)
    (>= (length recent) %crash-limit)))

(define (%process-ended! conn status asked? ran docs)
  (ask:message (%fmt "~a exited with status ~a" (%conn-speaker conn) status))
  (unless asked?
    (let ([again (autoreconnect)] [too-often? (%crashed-too-often? conn)])
      (cond
        [(and (real? again) too-often?)
         (ask:message (%fmt "~a ended ~a times in three minutes, so it is not started again; lsp:start starts it"
                            (%conn-speaker conn) %crash-limit))]
        [(or (eq? again #t) (and (real? again) (>= ran again)))
         (ask:message "Reconnecting after unexpected server exit.")
         (%manage-again! (%start! (%conn-name conn) (tables:ref servers (%conn-name conn) (%conn-description conn)) (%conn-root conn) (%conn-folder conn))
                         docs)
         (ask:message "Reconnected!")]
        [again (ask:message "Not auto-reconnecting, last one didn't last long.")]))))


(define (%shutdown! conn)
  (%conn-shutting-down?-set! conn #t)
  (let ([rpc (%conn-rpc conn)])
    (when (jsonrpc:running? rpc)
      (ask:message (%fmt "Asking ~a politely to terminate" (%conn-speaker conn)))
      (for-each (lambda (d) (%close! conn d)) (%conn-docs conn))
      (guard (c [(not (cancelled? c)) (void)])
        (when (%conn-ready? conn)
          (jsonrpc:request rpc "shutdown" 'null 1.5)
          (jsonrpc:notify rpc "exit" 'null)))
      (unless (%conn-transport conn)
        (let wait ([n 0])
          (when (and (jsonrpc:running? rpc) (< n 15))
            (timers:sleep 0.1)
            (wait (+ n 1)))))
      (when (or (%conn-transport conn) (jsonrpc:running? rpc))
        (jsonrpc:stop! rpc)))
    (%await-end! conn)))

;; A server reached by host and port may serve others, so Tuna's ceasing
;; to use it does not ask it to exit.
(define (%disconnect! conn)
  (if (%conn-transport conn)
      (begin
        (%conn-shutting-down?-set! conn #t)
        (when (jsonrpc:running? (%conn-rpc conn))
          (for-each (lambda (d) (%close! conn d)) (%conn-docs conn))
          (jsonrpc:stop! (%conn-rpc conn)))
        (%await-end! conn))
      (%shutdown! conn)))

;; A program's exit stops the connection running before its reader has
;; taken the rest of its output, and the end is handled only after that.
(define (%await-end! conn)
  (%wait-until conn (lambda () (not (%live? conn)))))

(define (%current-conn who)
  (%choose-conn who (let ([b (buffers:current)]) (if b (%ordered-conns b) '()))))

(define (%choose-conn who conns)
  (cond
    [(null? conns) (error who "The buffer is managed by no server")]
    [(null? (cdr conns)) (%conn-rpc (car conns))]
    [else (ask:choice "Connection: " (map (lambda (c) (cons (%conn-title c) (%conn-rpc c))) conns))]))

(commands:define-command (shutdown [c (%current-conn 'lsp:shutdown)])
  "Asks connection C's server to shut down and exit, then stops it when it has not exited after 1.5 seconds or, for a server reached by host and port, closes the connection; returns once the connection has ended and released its buffers."
  (let ([conn (%conn-of 'lsp:shutdown c)])
    (%note-shut-down! conn)
    (%shutdown! conn)))

(commands:define-command (shutdown-all)
  "Shuts down every connection."
  (set! %all-shut-down (%next-ask!))
  (for-each %shutdown! %connections))

(commands:define-command (disconnect [c (%current-conn 'lsp:disconnect)])
  "Closes connection C to a server reached by host and port without asking it to shut down or exit, releasing its buffers; shuts down one whose server Tuna started, as lsp:shutdown does."
  (let ([conn (%conn-of 'lsp:disconnect c)])
    (%note-shut-down! conn)
    (%disconnect! conn)))

(define (%reconnectable-conn)
  (%choose-conn 'lsp:reconnect
    (let ([b (buffers:current)])
      (if b
          (append (%ordered-conns b)
                  (%lost-of b)
                  (filter %live? (eq-hashtable-ref %refused b '())))
          '()))))

(define (%take-refused! conn)
  (let-values ([(bs conns) (hashtable-entries %refused)])
    (let loop ([i 0] [taken '()])
      (if (fx= i (vector-length bs))
          taken
          (let ([b (vector-ref bs i)] [refused (vector-ref conns i)])
            (if (memq conn refused)
                (begin
                  (eq-hashtable-set! %refused b (remq conn refused))
                  (loop (fx+ i 1) (if (and (buffers:live? b) (files:path b)) (cons b taken) taken)))
                (loop (fx+ i 1) taken)))))))

(commands:define-command (reconnect [c (%reconnectable-conn)])
  "Starts connection C's server again for the same root and buffers, with its description now, after shutting it down, or closing the connection when the server was reached by host and port; C may be such a connection that was lost, or one a buffer was refused because its server now names another endpoint, which then joins the new one."
  (let* ([conn (%conn-or-lost-of 'lsp:reconnect c)] [docs (%conn-docs conn)] [refused (%take-refused! conn)])
    (if (%live? conn) (%disconnect! conn) (set! %lost (remq conn %lost)))
    (let ([new (%start! (%conn-name conn) (tables:ref servers (%conn-name conn) (%conn-description conn)) (%conn-root conn) (%conn-folder conn))])
      (%manage-again! new docs)
      (for-each
        (lambda (b)
          (let ([d (or (%doc-of new b) (%manage! new b (files:path b)))] [attaching (eq-hashtable-ref %refused-attach b '())])
            (when (memq conn attaching)
              (eq-hashtable-set! %refused-attach b (remq conn attaching))
              (%doc-attached?-set! d #t))))
        refused)
      (when (%conn-transport new)
        (%wait-until new (lambda () (or (%conn-ready? new) (not (%live? new))))))
      (when (or (not (%conn-transport new)) (%conn-ready? new))
        (ask:message "Reconnected!")))))

(commands:define-command (send-configuration [c (%current-conn 'lsp:send-configuration)])
  "Sends connection C its server's configuration as lsp:servers describes it now."
  (%send-configuration! (%conn-of 'lsp:send-configuration c)))

(commands:define-command (show-events [c (%current-conn 'lsp:show-events)])
  "Shows the events log of connection C."
  (layout:display-buffer (jsonrpc:events-buffer c)))

(commands:define-command (start)
  "Starts the current buffer's connections, after asking whether to shut down those running, or close those to a server reached by host and port, and makes it managed; with C-u, asks for each server's command line."
  (let ([b (buffers:current)])
    (unless (and b (files:path b))
      (error 'lsp:start "The buffer visits no file"))
    (when (%elsewhere? (files:path b))
      (error 'lsp:start "Language servers for files on another computer are not supported yet"))
    (let ([running (%conns-of b)])
      (when (and (pair? running) (ask:yes-or-no? "Shut down the buffer's servers first? "))
        (for-each %disconnect! running)))
    (when (commands:prefix-argument)
      (let* ([language (%language-id b)] [spec (or (and language (tables:ref language-servers language #f)) '())])
        (for-each
          (lambda (element)
            (let* ([name (%resolve b element)] [description (and name (tables:ref servers name #f))])
              (when description
                (let* ([command (%server-command description)]
                       [offered (if (procedure? command) "" (%contact-text command))]
                       [line (ask:line (%fmt "Command for ~a: " name) offered)])
                  (unless (and (tcp-contact? command) (string=? line offered))
                    (tables:set! servers name
                      (%make-server (%split-on line #\space) (%server-initialization-options description)
                                    (%server-configuration description) (%server-root description)
                                    (%server-ignored description) (%server-capabilities description))))))))
          spec)))
    (%ensure! b)))

(define (%join words) (fold-left (lambda (acc w) (if (string=? acc "") w (string-append acc " " w))) "" words))

(define (%killed b)
  (for-each
    (lambda (conn)
      (%release! conn b)
      (when (and (autoshutdown?) (null? (%conn-docs conn)))
        (spawn-task (lambda (restore) (%disconnect! conn)))))
    (%conns-of b))
  (for-each (lambda (conn) (%conn-docs-set! conn (remp (lambda (d) (eq? (%doc-buffer d) b)) (%conn-docs conn)))) %lost)
  (set! %lost (filter (lambda (conn) (exists (lambda (d) (buffers:live? (%doc-buffer d))) (%conn-docs conn))) %lost)))

;; A mode change drops the buffer's scope with the local entries; the
;; connections that served the old mode let it go unless a mode hook's
;; lsp:ensure kept it.
(define (%mode-changed b)
  (for-each
    (lambda (conn)
      (let ([d (%doc-of conn b)])
        (when (and d (not (eq? (%doc-mode d) (modes:major-mode b))))
          (%release! conn b))))
    (%conns-of b))
  (when (pair? (%conns-of b))
    (%set-up-buffer! b #t)
    (for-each (lambda (conn) (%add-doc-entries! conn b)) (%conns-of b))))

(define (%renamed from to)
  (for-each
    (lambda (conn)
      (for-each
        (lambda (d)
          (let ([new (files:renamed-path (%doc-path d) from to)])
            (when new
              (%close! conn d)
              (%doc-path-set! d new)
              (when (%conn-ready? conn) (%open! conn d)))))
        (%conn-docs conn)))
    %connections))

(define (%will-save b)
  (for-each
    (lambda (conn)
      (let ([d (%doc-of conn b)])
        (when (and d (%doc-opened? d))
          (%flush! conn)
          (let ([sync (%ref (%conn-caps conn) "textDocumentSync")])
            (when (and (pair? sync) (eq? (%ref sync "willSave") #t))
              (jsonrpc:notify (%conn-rpc conn) "textDocument/willSave" `(("textDocument" . ,(%doc-identifier conn b)) ("reason" . 1))))
            (when (%offers? conn 'save-edits b)
              (let ([version (buffers:version b)])
                (guard (c [(not (cancelled? c)) (void)])
                  (let ([edits (jsonrpc:request (%conn-rpc conn) "textDocument/willSaveWaitUntil"
                                 `(("textDocument" . ,(%doc-identifier conn b)) ("reason" . 1)) 0.5)])
                    (%apply-text-edits! conn b (%list edits) version)))))))))
    (%ordered-conns b)))

(define (%did-save b)
  (for-each
    (lambda (conn)
      (let ([d (%doc-of conn b)])
        (when (and d (%doc-opened? d))
          (let* ([sync (%ref (%conn-caps conn) "textDocumentSync")] [save (and (pair? sync) (%ref sync "save"))])
            (when save
              (%flush! conn)
              (jsonrpc:notify (%conn-rpc conn) "textDocument/didSave"
                `(("textDocument" . ,(%doc-identifier conn b))
                  ,@(if (and (pair? save) (eq? (%ref save "includeText") #t)) `(("text" . ,(%text b))) '()))))))))
    (%conns-of b)))


(define (%check-version! conn b version)
  (unless (eqv? (buffers:version b) version)
    (error 'lsp (%fmt "~a changed while ~a answered" (buffers:name b) (%conn-speaker conn)))))

(define-record-type (%text-edit %make-text-edit %text-edit?)
  (sealed #t)
  (fields start end text index))

(define-record-type (%hunk %make-hunk %hunk?)
  (sealed #t)
  (fields old-start old-end new-start new-end))

(define-record-type (%place %make-place %place?)
  (sealed #t)
  (fields (mutable position) indentation point?))

(define-record-type (%cursor-places %make-cursor-places %cursor-places?)
  (sealed #t)
  (fields view cursor point mark))

;; Last first, so each edit's positions hold when it is applied. At one
;; start a replacement goes first and the inserts after it, the later in
;; the list first, so the inserts appear in the list's order before the
;; replacement's text, and an insert listed after a replacement, which
;; the protocol does not allow, is still kept.
(define (%apply-text-edits! conn b edits version)
  (unless (null? edits)
    (%check-version! conn b version)
    (let* ([doc (buffers:document b)]
           [placed (map (lambda (e i)
                          (let-values ([(s en) (%bounds-at doc (%ref e "range") (%conn-encoding conn))])
                            (%make-text-edit s en (or (%ref e "newText") "") i)))
                        edits (iota (length edits)))]
           [cursors (%cursors-showing b)]
           [places (fold-right (lambda (c acc) (append (filter values (list (%cursor-places-point c) (%cursor-places-mark c))) acc))
                               '() cursors)]
           [budget (box %difference-budget)])
      (parameterize ([%server-edits? #t])
        (for-each (lambda (e) (%apply-text-edit! b e budget places))
                  (list-sort %applied-before? placed)))
      (%place-cursors! b cursors)))
  (void))

(define (%applied-before? x y)
  (let ([xs (%text-edit-start x)] [ys (%text-edit-start y)])
    (or (fx> xs ys)
        (and (fx= xs ys)
             (let ([x-replaces? (fx< xs (%text-edit-end x))] [y-replaces? (fx< ys (%text-edit-end y))])
               (or (and x-replaces? (not y-replaces?))
                   (and (eq? x-replaces? y-replaces?) (fx> (%text-edit-index x) (%text-edit-index y)))))))))

;; A server's edits are not typing, and an on-type request made from one
;; of them would name a position the edits after it move.
(define %server-edits? (make-thread-parameter #f))

;; Only the differences are replaced, so marks, folds and other anchors
;; in text that does not differ stay, as Emacs's
;; replace-region-contents and VS Code's minimal edits keep them. Past
;; the budget, as Emacs's replace-region-contents falls back past its
;; MAX-SECS, the range is replaced whole, and a cursor inside it has no
;; difference to follow.
(define (%apply-text-edit! b edit budget places)
  (let* ([doc (buffers:document b)] [start (%text-edit-start edit)] [end (%text-edit-end edit)] [text (%text-edit-text edit)]
         [old (let ([v (make-vector (fx- end start))])
                (do ([q start (fx+ q 1)]) ((fx= q end) v) (vector-set! v (fx- q start) (document:token doc q))))]
         [hunks (%differences old text budget)])
    (cond
      [(not hunks)
       (let ([whole (list (%make-hunk 0 (fx- end start) 0 (string-length text)))])
         (for-each
           (lambda (place)
             (let ([p (%place-position place)])
               (%place-position-set! place
                 (if (fx< start p end) (%same-line-and-column doc start text p) (%carried place start whole)))))
           places)
         (buffers:replace! b start end text))]
      [(pair? hunks)
       (for-each (lambda (place) (%place-position-set! place (%carried place start hunks))) places)
       ;; First to last, so undo's redo leaves point after the last
       ;; difference, as after one replacement; a difference starts where
       ;; the new text has it, those before it being replaced already.
       (for-each (lambda (h)
                   (let ([at (fx+ start (%hunk-new-start h))])
                     (buffers:replace! b at (fx+ at (fx- (%hunk-old-end h) (%hunk-old-start h)))
                       (substring text (%hunk-new-start h) (%hunk-new-end h)))))
         (%joined hunks))])))

;; Each replacement runs every after-edit entry, so past this many the
;; closest differences are replaced together.
(define %replacement-limit 200)

(define (%joined hunks)
  (let* ([hunks (list->vector hunks)] [n (vector-length hunks)])
    (if (fx<= n %replacement-limit)
        (vector->list hunks)
        (let ([join? (make-vector n #f)]
              [gap (lambda (i) (fx- (%hunk-old-start (vector-ref hunks i)) (%hunk-old-end (vector-ref hunks (fx- i 1)))))])
          (for-each (lambda (i) (vector-set! join? i #t))
            (list-head (list-sort (lambda (i j) (fx< (gap i) (gap j))) (map add1 (iota (fx- n 1)))) (fx- n %replacement-limit)))
          (let loop ([i (fx- n 1)] [last (vector-ref hunks (fx- n 1))] [acc '()])
            (cond
              [(fx= i 0) (cons last acc)]
              [(vector-ref join? i)
               (let ([before (vector-ref hunks (fx- i 1))])
                 (loop (fx- i 1) (%make-hunk (%hunk-old-start before) (%hunk-old-end last) (%hunk-new-start before) (%hunk-new-end last)) acc))]
              [else (loop (fx- i 1) (vector-ref hunks (fx- i 1)) (cons last acc))]))))))

;; Text inserted at a point goes before it, so the cursor stays before
;; the text that followed it, as Emacs keeps point through
;; replace-region-contents and VS Code moves cursors through formatting
;; edits; a mark stays before text inserted at it, as Emacs's mark, a
;; marker, does.
(define (%carried place start hunks)
  (let ([q (fx- (%place-position place) start)])
    (let loop ([hs hunks] [delta 0])
      (if (null? hs)
          (fx+ start q delta)
          (let* ([h (car hs)] [s (%hunk-old-start h)] [e (%hunk-old-end h)] [inserted (fx- (%hunk-new-end h) (%hunk-new-start h))])
            (cond
              [(fx< q s) (fx+ start q delta)]
              [(fx= q s) (fx+ start q delta (if (and (fx= s e) (%place-point? place)) inserted 0))]
              [(fx< q e) (fx+ start s delta)]
              [else (loop (cdr hs) (fx+ delta (fx- inserted (fx- e s))))]))))))

(define (%same-line-and-column doc start text p)
  (let* ([line (document:line doc p)] [lines (fx- line (document:line doc start))]
         [column (fx- p (if (fx= lines 0) start (document:line-start doc line)))]
         [n (string-length text)])
    (let find ([i 0] [left lines])
      (cond
        [(fx= left 0)
         (let run ([j i])
           (if (or (fx= j n) (fx= (fx- j i) column) (char=? (string-ref text j) #\newline)) (fx+ start j) (run (fx+ j 1))))]
        [(fx= i n) (fx+ start n)]
        [else (find (fx+ i 1) (if (char=? (string-ref text i) #\newline) (fx- left 1) left))]))))

;; Measured, formatting every line of a 390,000-character document as
;; one edit spends 16,000,000, a quarter of a second.
(define %difference-budget 20000000)

;; With the search capped at this many differences, as Emacs's MAX-COSTS
;; caps it, a split is taken from the furthest point reached; measured,
;; whole-document formatting stays minimal or within a few characters of
;; it, and the time grows with the length rather than its square.
(define %difference-search-limit 64)

;; Split at the middle snake, so that it takes space linear in the
;; lengths.
(define (%differences old new budget)
  (define give-up #f)
  (define (same? i j) (eqv? (vector-ref old i) (string-ref new j)))
  (define (spend! n)
    (let ([left (fx- (unbox budget) n)])
      (set-box! budget left)
      (when (fx< left 0) (give-up #f))))
  (define (add hunk tail)
    (if (and (pair? tail) (fx= (%hunk-old-end hunk) (%hunk-old-start (car tail))) (fx= (%hunk-new-end hunk) (%hunk-new-start (car tail))))
        (cons (%make-hunk (%hunk-old-start hunk) (%hunk-old-end (car tail)) (%hunk-new-start hunk) (%hunk-new-end (car tail))) (cdr tail))
        (cons hunk tail)))
  (define (furthest a0 b0 n m limit size forward backward)
    (let loop ([o 0] [fx -1] [fy -1] [bx -1] [by -1])
      (if (fx= o size)
          (if (fx>= (fx+ fx fy) (fx+ bx by))
              (values (fx+ a0 fx) (fx+ b0 fy))
              (values (fx+ a0 (fx- n bx)) (fx+ b0 (fx- m by))))
          (let ([k (fx- o limit)])
            (define (clamped x)
              (let* ([x (fxmin x n)] [y (fx- x k)])
                (if (fx> y m) (values (fx+ m k) m) (values x y))))
            (let-values ([(x y) (if (fx= (vector-ref forward o) -1) (values -1 -1) (clamped (vector-ref forward o)))]
                         [(x2 y2) (if (fx= (vector-ref backward o) -1) (values -1 -1) (clamped (vector-ref backward o)))])
              (let-values ([(fx fy) (if (and (fx>= y 0) (fx>= x 0) (fx> (fx+ x y) (fx+ fx fy))) (values x y) (values fx fy))]
                           [(bx by) (if (and (fx>= y2 0) (fx>= x2 0) (fx> (fx+ x2 y2) (fx+ bx by))) (values x2 y2) (values bx by))])
                (loop (fx+ o 1) fx fy bx by)))))))
  (define (middle a0 a1 b0 b1)
    (let* ([n (fx- a1 a0)] [m (fx- b1 b0)] [limit (fxmin (fxquotient (fx+ n m 1) 2) (fx+ %difference-search-limit 1))] [size (fx+ (fx* 2 limit) 2)]
           [forward (make-vector size -1)] [backward (make-vector size -1)]
           [delta (fx- n m)] [front? (fxodd? delta)])
      (spend! size)
      (vector-set! forward (fx+ limit 1) 0)
      (vector-set! backward (fx+ limit 1) 0)
      (call/1cc
        (lambda (return)
          (let ([k1start 0] [k1end 0] [k2start 0] [k2end 0])
            (do ([d 0 (fx+ d 1)]) ((fx= d limit) (values #f #f))
              (when (fx= d %difference-search-limit)
                (call-with-values (lambda () (furthest a0 b0 n m limit size forward backward)) return))
              (do ([k (fx+ (fx- d) k1start) (fx+ k 2)]) ((fx> k (fx- d k1end)))
                (let* ([o (fx+ limit k)]
                       [x0 (if (or (fx= k (fx- d)) (and (not (fx= k d)) (fx< (vector-ref forward (fx- o 1)) (vector-ref forward (fx+ o 1)))))
                               (vector-ref forward (fx+ o 1))
                               (fx+ (vector-ref forward (fx- o 1)) 1))]
                       [x (let loop ([x x0])
                            (if (and (fx< x n) (fx< (fx- x k) m) (same? (fx+ a0 x) (fx+ b0 (fx- x k)))) (loop (fx+ x 1)) x))]
                       [y (fx- x k)])
                  (spend! (fx+ 1 (fx- x x0)))
                  (vector-set! forward o x)
                  (cond
                    [(fx> x n) (set! k1end (fx+ k1end 2))]
                    [(fx> y m) (set! k1start (fx+ k1start 2))]
                    [front?
                     (let ([o2 (fx+ limit (fx- delta k))])
                       (when (and (fx< -1 o2 size) (not (fx= (vector-ref backward o2) -1))
                                  (fx>= x (fx- n (vector-ref backward o2))))
                         (return (fx+ a0 x) (fx+ b0 y))))])))
              (do ([k (fx+ (fx- d) k2start) (fx+ k 2)]) ((fx> k (fx- d k2end)))
                (let* ([o (fx+ limit k)]
                       [x0 (if (or (fx= k (fx- d)) (and (not (fx= k d)) (fx< (vector-ref backward (fx- o 1)) (vector-ref backward (fx+ o 1)))))
                               (vector-ref backward (fx+ o 1))
                               (fx+ (vector-ref backward (fx- o 1)) 1))]
                       [x (let loop ([x x0])
                            (if (and (fx< x n) (fx< (fx- x k) m) (same? (fx- a1 x 1) (fx- b1 (fx- x k) 1))) (loop (fx+ x 1)) x))]
                       [y (fx- x k)])
                  (spend! (fx+ 1 (fx- x x0)))
                  (vector-set! backward o x)
                  (cond
                    [(fx> x n) (set! k2end (fx+ k2end 2))]
                    [(fx> y m) (set! k2start (fx+ k2start 2))]
                    [(not front?)
                     (let ([o1 (fx+ limit (fx- delta k))])
                       (when (and (fx< -1 o1 size) (not (fx= (vector-ref forward o1) -1)))
                         (let ([x1 (vector-ref forward o1)])
                           (when (fx>= x1 (fx- n x))
                             (return (fx+ a0 x1) (fx+ b0 (fx- (fx+ limit x1) o1)))))))])))))))))
  (call/1cc
    (lambda (k)
      (set! give-up k)
      (let walk ([a0 0] [a1 (vector-length old)] [b0 0] [b1 (string-length new)] [tail '()])
        (let prefix ([a0 a0] [b0 b0])
          (if (and (fx< a0 a1) (fx< b0 b1) (same? a0 b0))
              (prefix (fx+ a0 1) (fx+ b0 1))
              (let suffix ([a1 a1] [b1 b1])
                (cond
                  [(and (fx< a0 a1) (fx< b0 b1) (same? (fx- a1 1) (fx- b1 1))) (suffix (fx- a1 1) (fx- b1 1))]
                  [(and (fx= a0 a1) (fx= b0 b1)) tail]
                  [(or (fx= a0 a1) (fx= b0 b1)) (add (%make-hunk a0 a1 b0 b1) tail)]
                  [else
                   (let-values ([(x y) (middle a0 a1 b0 b1)])
                     (if (and x (not (and (fx= x a0) (fx= y b0))) (not (and (fx= x a1) (fx= y b1))))
                         (walk a0 x b0 y (walk x a1 y b1 tail))
                         (add (%make-hunk a0 a1 b0 b1) tail)))]))))))))

(define (%indentation-bounds doc p)
  (let ([start (fxmax (%content-start doc) (document:line-start doc (document:line doc p)))] [end (%content-end doc)])
    (values start (let loop ([q start]) (if (and (fx< q end) (memv (document:token doc q) '(#\space #\tab))) (loop (fx+ q 1)) q)))))

(define (%point-place doc p)
  (let-values ([(start end) (%indentation-bounds doc p)])
    (%make-place p (and (fx<= start p end) (buffers:text-between doc start end)) #t)))

(define (%cursors-showing b)
  (let ([doc (buffers:document b)])
    (apply append
      (map (lambda (v)
             (map (lambda (c)
                    (let ([m (views:cursor-mark c)])
                      (%make-cursor-places v c (%point-place doc (views:cursor-point c)) (and m (%make-place m #f #f)))))
                  (views:cursors v)))
           (views:showing b)))))

;; A point in leading whitespace the edits change goes to the end of the
;; line's new indentation, as Emacs's indent-line-to leaves point, since
;; the difference of two runs of spaces could put the added ones on
;; either side of it.
(define (%place-cursors! b cursors)
  (let ([doc (buffers:document b)])
    (define (final place)
      (and place
           (let ([p (fxmin (%place-position place) (%content-end doc))] [indentation (%place-indentation place)])
             (if indentation
                 (let-values ([(start end) (%indentation-bounds doc p)])
                   (if (or (fx> p end) (string=? indentation (buffers:text-between doc start end))) p end))
                 p))))
    (for-each
      (lambda (places)
        (let ([v (%cursor-places-view places)] [c (%cursor-places-cursor places)])
          (when (and (eq? (views:buffer v) b) (memq c (views:cursors v)))
            (let ([p (final (%cursor-places-point places))] [m (final (%cursor-places-mark places))])
              (unless (and (eqv? p (views:cursor-point c)) (eqv? m (views:cursor-mark c)))
                (views:set-cursor! c p m))))))
      cursors)))

(define (%edit-paths edit)
  (let ([changes (%ref edit "changes")] [document-changes (%list (%ref edit "documentChanges"))])
    (append (if (list? changes) (map (lambda (p) (uri->path (car p))) changes) '())
            (fold-right (lambda (dc acc)
                          (let ([uri (or (%ref dc "textDocument" "uri") (%ref dc "uri") (%ref dc "oldUri"))])
                            (if (string? uri) (cons (uri->path uri) acc) acc)))
                        '() document-changes))))

(define (%resource-operations? edit)
  (exists (lambda (dc) (string? (%ref dc "kind"))) (%list (%ref edit "documentChanges"))))

(define (%confirm! edit)
  (let* ([paths (%edit-paths edit)]
         [unvisited (filter (lambda (p) (not (files:buffer-visiting p))) paths)]
         [ask? (case (confirm-edits)
                 [(always) #t]
                 [(unvisited) (or (pair? unvisited) (%resource-operations? edit))]
                 [else #f])])
    (when (and ask? (pair? paths))
      (unless (ask:yes-or-no? (%fmt "Apply changes to ~a? "
                                (fold-left (lambda (acc p) (string-append acc ", " p)) (files:abbreviated-path (car paths))
                                           (map files:abbreviated-path (cdr paths)))))
        (error 'lsp "Changes not applied")))))

(define (%apply-workspace-edit! conn edit versions)
  (when (pair? edit)
    (%confirm! edit)
    (let* ([changes (%ref edit "changes")]
           [steps (append
                    (if (list? changes) (map (lambda (p) (list 'edit (uri->path (car p)) #f (%list (cdr p)))) changes) '())
                    (map (lambda (dc)
                           (let ([kind (%ref dc "kind")])
                             (cond
                               [(equal? kind "create") (list 'create (uri->path (%ref dc "uri")))]
                               [(equal? kind "rename") (list 'rename (uri->path (%ref dc "oldUri")) (uri->path (%ref dc "newUri")))]
                               [(equal? kind "delete") (list 'delete (uri->path (%ref dc "uri")))]
                               [else (list 'edit (uri->path (%ref dc "textDocument" "uri")) (%ref dc "textDocument" "version")
                                           (%list (%ref dc "edits")))])))
                         (%list (%ref edit "documentChanges"))))]
           [version-of (lambda (b given)
                         (or given (let ([v (and versions (assq b versions))]) (and v (cdr v))) (buffers:version b)))])
      (for-each
        (lambda (step)
          (when (eq? (car step) 'edit)
            (let ([b (files:buffer-visiting (cadr step))])
              (when b (%check-version! conn b (version-of b (caddr step)))))))
        steps)
      (for-each
        (lambda (step)
          (case (car step)
            [(edit)
             (let* ([existing (files:buffer-visiting (cadr step))] [b (or existing (files:visit (cadr step)))])
               (%apply-text-edits! conn b (cadddr step) (if existing (version-of b (caddr step)) (buffers:version b))))]
            [(create) (unless (file-exists? (cadr step)) (call-with-output-file (cadr step) (lambda (p) (void))))]
            [(rename) (files:rename-file (cadr step) (caddr step))]
            [(delete) (files:trash-or-delete (cadr step))]))
        steps))))

(define (%execute-command who c command timeout)
  (let* ([conn (%conn-of who c)] [name (%ref command "command")]
         [arguments (or (%ref command "arguments") (vector))] [local (and (string? name) (tables:ref commands name #f))])
    (if local
        (local c (if (vector? arguments) arguments (list->vector (%list arguments))))
        (request c "workspace/executeCommand" `(("command" . ,name) ("arguments" . ,arguments)) timeout))
    (void)))

;; A server's command may run as long as the user lets it, as Eglot's
;; does; C-g cancels it.
(define (execute-command c command) (%execute-command 'lsp:execute-command c command #f))


(define (%trigger-characters conns)
  (fold-left
    (lambda (acc conn)
      (fold-left (lambda (acc s) (if (and (string? s) (fx= (string-length s) 1) (not (memv (string-ref s 0) acc)))
                                     (cons (string-ref s 0) acc) acc))
                 acc (%list (%ref (%conn-caps conn) "completionProvider" "triggerCharacters"))))
    '() conns))

(define (completion-region)
  (let* ([view (views:current)] [b (and view (views:buffer view))]
         [conns (if b (%give (%ordered-conns b) 'completion b) '())])
    (and (pair? conns)
         (let ([p (views:point view)])
           (let-values ([(s e) (guard (c [(not (cancelled? c)) (values #f #f)]) (syntax:symbol-bounds b p))])
             (let ([s (or s p)] [e (if e (fxmax e p) p)])
               (completion:region s e (map (lambda (conn) (%completion-source conn b view s)) conns)
                                  (%trigger-characters conns))))))))

(define-record-type %asked
  (sealed #t)
  (fields conn buffer start text version item (mutable resolved))
  (protocol
    (lambda (new)
      (lambda (conn buffer start text version item)
        (new conn buffer start text version item #f)))))

(define (%completion-items result)
  (cond
    [(vector? result) (values (vector->list result) #f)]
    [(pair? result) (values (%list (%ref result "items")) (eq? (%ref result "isIncomplete") #t))]
    [else (values '() #f)]))

(completion:define-category item-category "The completions a language server offers.")

(define %item-kinds
  '#("Text" "Method" "Function" "Constructor" "Field" "Variable" "Class" "Interface" "Module" "Property" "Unit" "Value"
     "Enum" "Keyword" "Snippet" "Color" "File" "Reference" "Folder" "EnumMember" "Constant" "Struct" "Event" "Operator"
     "TypeParameter"))

(define (%first-line s)
  (let loop ([i 0])
    (cond [(fx= i (string-length s)) s] [(memv (string-ref s i) '(#\newline #\return)) (substring s 0 i)] [else (loop (fx+ i 1))])))

(define (%item-annotator session)
  (lambda (asked details)
    (let* ([item (%asked-item asked)] [detail (%ref item "detail")] [kind (%ref item "kind")]
           [text (cond
                   [(and (string? detail) (not (string=? detail ""))) (%first-line detail)]
                   [(and (fixnum? kind) (fx<= 1 kind (vector-length %item-kinds))) (vector-ref %item-kinds (fx- kind 1))]
                   [else #f])])
      (if text (list (cons faces:shadow text)) '()))))

(define (%completion-source conn b view start)
  (completion:source
    (stream (%completion-stream conn b view start))
    (category item-category)
    (split string-length)
    (title (%conn-speaker conn))
    (documentation %completion-documentation)
    (exit (lambda (asked status) (%completion-exit asked)))))

(define (%documentation-of item)
  (let* ([found (%ref item "documentation")]
         [text (if (string? found) found (%ref found "value"))])
    (and (string? text) (not (string=? text ""))
         (if (equal? (%ref found "kind") "markdown") (cons 'markdown text) text))))

(define (%completion-documentation asked)
  (let ([conn (%asked-conn asked)] [item (%asked-item asked)])
    (or (%documentation-of item)
        (and (%ref (%conn-caps conn) "completionProvider" "resolveProvider")
             (let ([resolved (or (%asked-resolved asked)
                                 (jsonrpc:request (%conn-rpc conn) "completionItem/resolve" item))])
               (%asked-resolved-set! asked resolved)
               (%documentation-of resolved))))))

(define (%completion-stream conn b view start)
  (lambda (emit)
    (let ([pending #f] [incomplete? #t] [asked? #f])
      (define (cancel!) (when pending (jsonrpc:cancel! pending) (set! pending #f)))
      (define (ask!)
        (cancel!)
        (%flush! conn)
        (let* ([p (views:point view)] [version (buffers:version b)] [doc (buffers:document b)]
               [text (buffers:text-between doc start p)])
          (set! pending
            (jsonrpc:request-async (%conn-rpc conn) "textDocument/completion" (%point-params conn b p)
              (lambda (result)
                (set! pending #f)
                (let-values ([(items incomplete) (%completion-items result)])
                  (set! incomplete? incomplete)
                  (let* ([sorted (list-sort (lambda (x y) (string<? (or (%ref x "sortText") (%ref x "label") "")
                                                                    (or (%ref y "sortText") (%ref y "label") "")))
                                            items)]
                         [ranks (map (lambda (item) (let loop ([i 0] [l sorted]) (if (eq? (car l) item) i (loop (fx+ i 1) (cdr l))))) items)])
                    (emit 'clear)
                    (emit (list 'base 0))
                    (emit (cons (list->vector (map (lambda (item) (cons (or (%ref item "label") "") (make-%asked conn b start text version item))) items))
                                (list->vector ranks)))
                    (emit 'done))))
              (lambda (c) (set! pending #f) (emit 'done))))))
      (lambda (prefix)
        (cond
          [(eof-object? prefix) (cancel!)]
          [(or (not asked?) incomplete?) (set! asked? #t) (ask!)]
          [else (emit 'done)])))))

;; The item's edit is counted on the text the request saw, so the
;; region's text is put back as it was before the edit applies.
(define (%completion-exit asked)
  (let* ([conn (%asked-conn asked)] [b (%asked-buffer asked)] [item (%asked-item asked)]
         [view (views:current)] [start (%asked-start asked)]
         [label (or (%ref item "label") "")])
    (when (and view (buffers:live? b))
      (let ([end (fxmin (fx+ start (string-length label)) (%content-end (buffers:document b)))])
        (buffers:replace! b start end (%asked-text asked)))
      (let* ([doc (buffers:document b)] [edit (%ref item "textEdit")] [request-end (fx+ start (string-length (%asked-text asked)))])
        (let-values ([(s e text)
                      (if (pair? edit)
                          (let-values ([(s e) (%bounds-at doc (or (%ref edit "range") (%ref edit "replace")) (%conn-encoding conn))])
                            (values s e (or (%ref edit "newText") "")))
                          (values start request-end (or (%ref item "insertText") label)))])
          (buffers:replace! b s e text)
          (views:set-point! view (fx+ s (string-length text)))
          (let ([extra (%list (%ref item "additionalTextEdits"))])
            (unless (null? extra)
              (%apply-text-edits! conn b extra (buffers:version b))))
          ;; No key started this task, so no C-g can end it, and it keeps
          ;; the requests' usual limit.
          (let ([command (%ref item "command")])
            (when (pair? command)
              (call-as-owner %self
                (lambda ()
                  (spawn-task
                    (lambda (restore)
                      (%execute-command 'lsp:execute-command (%conn-rpc conn) command (jsonrpc:request-timeout)))))))))))))


(define (%location-parts location)
  (if (%ref location "targetUri")
      (values (%ref location "targetUri") (or (%ref location "targetSelectionRange") (%ref location "targetRange")))
      (values (%ref location "uri") (%ref location "range"))))

(define (%items conn locations versions)
  (let* ([parts (map (lambda (l) (let-values ([(uri r) (%location-parts l)]) (cons (uri->path uri) r))) locations)]
         [unvisited (filter (lambda (p) (not (files:buffer-visiting (car p)))) parts)]
         [wanted (fold-left (lambda (acc p)
                              (let ([old (assoc (car p) acc)] [line (or (%ref (cdr p) "start" "line") 0)])
                                (if old
                                    (map (lambda (e) (if (eq? e old) (cons (car e) (cons line (cdr e))) e)) acc)
                                    (append acc (list (list (car p) line))))))
                            '() unvisited)]
         [lines (%file-lines wanted)])
    (when (extend-to-xref?)
      (for-each (lambda (p) (unless (hashtable-ref %xref-reached (car p) #f) (hashtable-set! %xref-reached (car p) conn))) parts))
    (filter values
      (map (lambda (p)
             (let* ([path (car p)] [r (cdr p)] [b (files:buffer-visiting path)])
               (if b
                   (let* ([v (or (let ([e (assq b versions)]) (and e (cdr e))) (buffers:version b))]
                          [doc (or (buffers:document-at b v) (buffers:document b))])
                     (let-values ([(s e) (%bounds-at doc r (%conn-encoding conn))])
                       (let* ([line (document:line doc s)] [ls (%clamp doc (document:line-start doc line))]
                              [le (%line-end doc line)])
                         (xref:make-item (buffers:text-between doc ls le) path line
                           (fx- (document:offset doc s (document:unit characters)) (document:offset doc ls (document:unit characters)))))))
                   (let* ([line (or (%ref r "start" "line") 0)]
                          [text (let ([f (assoc path lines)]) (or (and f (let ([l (assv line (cdr f))]) (and l (cdr l)))) ""))])
                     (xref:make-item text path (fx+ line 1)
                       (%character-column text (or (%ref r "start" "character") 0) (%conn-encoding conn)))))))
           parts))))

(define (location->item c location)
  (let ([conn (%conn-of 'lsp:location->item c)])
    (car (%items conn (list location) '()))))

(define (%versions conns)
  (apply append (map (lambda (conn) (map (lambda (d) (cons (%doc-buffer d) (buffers:version (%doc-buffer d)))) (%conn-docs conn))) conns)))

(define (%locations result) (if (vector? result) (vector->list result) (if (pair? result) (list result) '())))

;; An identifier from point carries its place, so its definitions are asked
;; there; a typed one is looked up by name.
(define %identifier-places (make-weak-eq-hashtable))

(define (%identifier-at view)
  (let* ([b (views:buffer view)] [p (views:point view)])
    (let-values ([(s e) (guard (c [(not (cancelled? c)) (values #f #f)]) (syntax:symbol-bounds b p))])
      (and s (fx< s e)
           (let ([name (buffers:text-between (buffers:document b) s e)])
             (eq-hashtable-set! %identifier-places name (cons b p))
             name)))))

(define (%location-uri location) (let-values ([(uri r) (%location-parts location)]) uri))

(define %place-nouns
  '((definition "definition" "definitions") (declaration "declaration" "declarations")
    (implementation "implementation" "implementations") (type-definition "type definition" "type definitions")
    (references "reference" "references")))

;; Such a place cannot be visited, and raising for it would also lose
;; the file locations in the same answer.
(define (%place-requests b feature method extra)
  (lambda (name)
    (let ([place (eq-hashtable-ref %identifier-places name #f)])
      (if (and place (eq? (car place) b))
          (let loop ([conns (%give (%ordered-conns b) feature b)] [items '()] [elsewhere '()])
            (if (null? conns)
                (begin
                  (when (and (null? items) (pair? elsewhere))
                    (let ([nouns (cdr (assq feature %place-nouns))] [uris (reverse elsewhere)])
                      (error 'lsp (%fmt "The ~a ~a at ~a, which Tuna cannot open"
                                        (if (null? (cdr uris)) (car nouns) (cadr nouns)) (if (null? (cdr uris)) "is" "are")
                                        (fold-left (lambda (acc u) (string-append acc ", " u)) (car uris) (cdr uris))))))
                  items)
                (let ([conn (car conns)])
                  (%flush! conn)
                  (let*-values ([(versions) (%versions (list conn))]
                                [(result) (jsonrpc:request (%conn-rpc conn) method (append (%point-params conn b (cdr place)) extra))]
                                [(files others) (partition (lambda (l) (%file-uri? (%location-uri l))) (%locations result))])
                    (loop (cdr conns) (append items (%items conn files versions))
                          (append (reverse (filter string? (map %location-uri others))) elsewhere))))))
          (filter (lambda (item) (string=? (xref:item-summary item) name)) ((%apropos b) name))))))

(define (%symbols conn b query)
  (%flush! conn)
  (let ([result (jsonrpc:request (%conn-rpc conn) "workspace/symbol" `(("query" . ,query)))])
    (map (lambda (s) (cons (or (%ref s "name") "") (%ref s "location"))) (%list result))))

(define (%apropos b)
  (lambda (pattern)
    (apply append
      (map (lambda (conn)
             (let ([symbols (filter (lambda (s) (and (cdr s) (%file-uri? (%location-uri (cdr s))))) (%symbols conn b pattern))]
                   [versions (%versions (list conn))])
               (map (lambda (item symbol) (xref:make-item (car symbol) (xref:item-path item) (xref:item-line item) (xref:item-column item)))
                    (%items conn (map cdr symbols) versions)
                    symbols)))
           (%give (%ordered-conns b) 'workspace-symbol b)))))

(define (xref-backend view)
  (let ([b (views:buffer view)])
    (and b (pair? (%conns-of b))
         (xref:backend "lsp"
           [identifier-at-point %identifier-at]
           [identifiers (lambda (input)
                          (apply append (map (lambda (conn) (map car (%symbols conn b input)))
                                             (%give (%ordered-conns b) 'workspace-symbol b))))]
           [definitions (%place-requests b 'definition "textDocument/definition" '())]
           [references (%place-requests b 'references "textDocument/references" '(("context" ("includeDeclaration" . #t))))]
           [apropos (%apropos b)]))))

(define (%find-at who feature method title)
  (let* ([view (views:current)] [b (views:buffer view)] [name (%identifier-at view)])
    (unless name (error who "No identifier here"))
    (let ([items ((%place-requests b feature method '()) name)])
      (when (null? items) (error who (%fmt "No ~a found for: ~a" title name)))
      (xref:show-items items (%fmt "~a of ~a" (string-titlecase title) name)))))

(commands:define-command (find-declaration)
  "Shows the declarations of the identifier at point."
  (%find-at 'lsp:find-declaration 'declaration "textDocument/declaration" "declarations"))

(commands:define-command (find-implementation)
  "Shows the implementations of the identifier at point."
  (%find-at 'lsp:find-implementation 'implementation "textDocument/implementation" "implementations"))

(commands:define-command (find-type-definition)
  "Shows the definitions of the type of the identifier at point."
  (%find-at 'lsp:find-type-definition 'type-definition "textDocument/typeDefinition" "type definitions"))


(define (%markup contents)
  (cond
    [(string? contents) contents]
    [(vector? contents) (%join-blocks (map %markup (vector->list contents)))]
    [(pair? contents)
     (let ([value (%ref contents "value")] [language (%ref contents "language")])
       (cond
         [(string? language) (string-append "```" language "\n" (or value "") "\n```")]
         [(string? value) value]
         [else ""]))]
    [else ""]))

(define (%join-blocks parts)
  (fold-left (lambda (acc s) (cond [(string=? s "") acc] [(string=? acc "") s] [else (string-append acc "\n\n" s)])) "" parts))

(define (hover c view)
  (let* ([conn (%conn-of 'lsp:hover c)] [b (views:buffer view)]
         [result (request c "textDocument/hover" (%point-params conn b (views:point view)))]
         [text (and (pair? result) (%markup (%ref result "contents")))])
    (and text (not (string=? text ""))
         (docs-at-point:make-doc text (docs-at-point:doc-options [markdown] [echo (%echo-text text)])))))

;; A hover's docstring would fill the echo area, and a fence's marks would
;; take its first line.
(define (%echo-text markdown)
  (let ([lines (filter (lambda (l) (not (or (%starts-with? l "```") (string=? l "---") (string=? l ""))))
                       (%split-on markdown #\newline))])
    (if (pair? lines) (car lines) "")))

(define (%starts-with? s prefix)
  (and (fx>= (string-length s) (string-length prefix)) (string=? (substring s 0 (string-length prefix)) prefix)))


(define (%parameter-span label parameter)
  (let ([l (%ref parameter "label")])
    (cond
      [(string? l)
       (let loop ([i 0])
         (cond
           [(> (+ i (string-length l)) (string-length label)) #f]
           [(string=? (substring label i (+ i (string-length l))) l) (list i (+ i (string-length l)))]
           [else (loop (+ i 1))]))]
      [(and (vector? l) (fx= (vector-length l) 2))
       (list (%character-column label (vector-ref l 0) "utf-16") (%character-column label (vector-ref l 1) "utf-16"))]
      [else #f])))

(define (signature c view)
  (let* ([conn (%conn-of 'lsp:signature c)] [b (views:buffer view)]
         [result (request c "textDocument/signatureHelp" (%point-params conn b (views:point view)))]
         [signatures (%list (and (pair? result) (%ref result "signatures")))])
    (and (pair? signatures)
         (let* ([active (or (%ref result "activeSignature") 0)]
                [sig (if (and (fixnum? active) (fx< active (length signatures))) (list-ref signatures active) (car signatures))]
                [label (or (%ref sig "label") "")]
                [parameters (%list (%ref sig "parameters"))]
                [n (or (%ref sig "activeParameter") (%ref result "activeParameter") 0)]
                [span (and (fixnum? n) (fx< n (length parameters)) (%parameter-span label (list-ref parameters n)))])
           (docs-at-point:make-doc label
             (docs-at-point:doc-options [spans (if span (list (append span (list faces:highlight))) '())]))))))

;; Each connection's hover and signature are entries of their own, so a
;; slow server holds back no other's docs.
(define (%add-doc-entries! conn b)
  (call-as-owner %self
    (lambda ()
      (buffers:with-buffer b
        (let ([d (%doc-of conn b)])
          (when d
            (hooks:add-local! docs-at-point:sources (%entry-for conn 'signature-help signature) -20)
            (hooks:add-local! docs-at-point:sources (%entry-for conn 'hover hover) -10)))))))

(define %entries (make-weak-eq-hashtable))

(define (%entry-for conn feature ask)
  (let ([key (cons conn feature)])
    (or (let ([e (find (lambda (e) (and (eq? (caar e) conn) (eq? (cdar e) feature))) (eq-hashtable-ref %entries conn '()))]) (and e (cdr e)))
        (let ([entry (lambda (view)
                       (let ([b (views:buffer view)])
                         (and (%offers? conn feature b)
                              (guard (c [(not (cancelled? c)) #f]) (ask (%conn-rpc conn) view)))))])
          (eq-hashtable-set! %entries conn (cons (cons key entry) (eq-hashtable-ref %entries conn '())))
          entry))))

(define (%remove-doc-entries! conn b)
  (call-as-owner %self
    (lambda ()
      (buffers:with-buffer b
        (for-each (lambda (e) (hooks:remove-local! docs-at-point:sources (cdr e))) (eq-hashtable-ref %entries conn '()))))))


(buffers:define-layer %highlights (priority 5))

(define-record-type %lit (sealed #t) (fields buffer view))

(define %lit-now #f)

(define (%clear-highlights! . ignored)
  (let ([l %lit-now])
    (set! %lit-now #f)
    (when (and l (buffers:live? (%lit-buffer l)))
      (let ([b (%lit-buffer l)])
        (buffers:set-spans! (buffers:layer b %highlights (%lit-view l)) 0 (document:length (buffers:document b)) '())))))

(define (highlight view)
  (let* ([b (views:buffer view)] [conns (%give (%ordered-conns b) 'document-highlight b)])
    (when (pair? conns)
      (let* ([conn (car conns)] [version (buffers:version b)]
             [result (request (%conn-rpc conn) "textDocument/documentHighlight" (%point-params conn b (views:point view)))])
        (when (and (eqv? version (buffers:version b)) (pair? (%list result)))
          (%clear-highlights!)
          (let ([doc (buffers:document b)])
            (buffers:set-spans! (buffers:layer b %highlights view) 0 (document:length doc)
              (map (lambda (h) (let-values ([(s e) (%bounds-at doc (%ref h "range") (%conn-encoding conn))])
                                 (list s e (list (cons 'face (list 'lsp.highlight faces:highlight))))))
                   (%list result)))
            (set! %lit-now (make-%lit b view))))))))

(define %highlight-pending? #f)
(define %highlight-timer #f)
(define %highlight-timer-delay #f)

(define (%after-command command)
  (set! %highlight-pending? #t)
  (let ([delay (highlight-delay)])
    (unless (eqv? delay %highlight-timer-delay)
      (when %highlight-timer (timers:cancel! %highlight-timer))
      (set! %highlight-timer-delay delay)
      (set! %highlight-timer (call-as-owner %self (lambda () (timers:run-when-idle delay %on-idle)))))))

(define %symbol-kinds
  '#(file module namespace package class method property field constructor enum interface function variable constant
     string number boolean array object key null enum-member struct event operator type-parameter))

(define (%symbol-kind n)
  (if (and (fixnum? n) (fx<= 1 n (vector-length %symbol-kinds))) (vector-ref %symbol-kinds (fx- n 1)) 'unknown))

(define (%blank? s) (for-all char-whitespace? (string->list s)))

;; The protocol neither orders a symbol's children nor keeps them inside
;; its range, so a server's tree is sorted and repaired here rather than
;; refused: a child outside its parent joins the parent's level, and a
;; symbol overlapping the one before it at its level is left out.
(define (%symbol-entries conn doc symbols)
  (define (bounds r)
    (let-values ([(s e) (%bounds-at doc r (%conn-encoding conn))]) (values s (fxmax s e))))
  (define (convert symbol)
    (let ([name (%ref symbol "name")] [range (or (%ref symbol "range") (%ref symbol "location" "range"))])
      (if (and (string? name) (not (%blank? name)) range)
          (let*-values ([(start end) (bounds range)]
                        [(point) (let ([selection (%ref symbol "selectionRange")])
                                   (if selection (let-values ([(s e) (bounds selection)]) s) start))]
                        [(entry) (outline:make-entry name (%symbol-kind (%ref symbol "kind")) start end
                                                     (fxmax start (fxmin point end)))]
                        [(inside outside) (partition (lambda (child) (and (fx<= start (outline:entry-start child))
                                                                          (fx<= (outline:entry-end child) end)))
                                                     (level (%list (%ref symbol "children"))))])
            (cons (outline:make-parent entry inside) outside))
          '())))
  (define (level symbols)
    (let loop ([entries (list-sort (lambda (a b) (fx< (outline:entry-start a) (outline:entry-start b)))
                                   (apply append (map convert symbols)))]
               [kept '()])
      (cond
        [(null? entries) (reverse kept)]
        [(and (pair? kept) (fx< (outline:entry-start (car entries)) (outline:entry-end (car kept))))
         (loop (cdr entries) kept)]
        [else (loop (cdr entries) (cons (car entries) kept))])))
  (level symbols))

(define (outline-source b)
  (unless (buffers:buffer? b) (assertion-violation 'lsp:outline-source "not a buffer" b))
  (let ([conns (%give (%ordered-conns b) 'document-symbol b)])
    (and (pair? conns)
         (let ([conn (car conns)])
           (%flush! conn)
           (let* ([version (buffers:version b)]
                  [result (jsonrpc:request (%conn-rpc conn) "textDocument/documentSymbol"
                            `(("textDocument" . ,(%doc-identifier conn b))))]
                  [doc (and (buffers:live? b) (buffers:document-at b version))])
             (and doc (outline:make-outline b version (%symbol-entries conn doc (%list result)))))))))

;; A character a range leaves out is its line's end.
(define (%folding-position doc line character encoding)
  (if character
      (%position-of doc line character encoding)
      (%line-end doc (fxmin (fx+ line 1) (%last-line doc)))))

(define (%folding-block doc encoding range)
  (let ([line (%ref range "startLine")] [last (%ref range "endLine")])
    (and (fixnum? line) (fixnum? last) (fx<= 0 line) (fx< line last)
         (let ([start (%folding-position doc line (%ref range "startCharacter") encoding)]
               [end (%folding-position doc last (%ref range "endCharacter") encoding)]
               [kind (%ref range "kind")] [label (%ref range "collapsedText")])
           (and (fx<= start end)
                (folding:make-block start end (and (string? kind) (string->symbol kind))
                                    (and (string? label) (fx> (string-length label) 0) label)))))))

;; A server answers null where it cannot read the text, as at a syntax
;; error, which is no answer rather than no blocks.
(define (block-source b)
  (unless (buffers:buffer? b) (assertion-violation 'lsp:block-source "not a buffer" b))
  (let ([conns (%give (%ordered-conns b) 'folding-range b)])
    (and (pair? conns)
         (let ([conn (car conns)])
           (%flush! conn)
           (let* ([version (buffers:version b)]
                  [result (jsonrpc:request (%conn-rpc conn) "textDocument/foldingRange"
                            `(("textDocument" . ,(%doc-identifier conn b))))]
                  [doc (and (buffers:live? b) (buffers:document-at b version))])
             (and doc (vector? result)
                  (fold-right (lambda (r acc)
                                (let ([block (%folding-block doc (%conn-encoding conn) r)]) (if block (cons block acc) acc)))
                              '() (vector->list result))))))))

;; Folding asks the server again, so this request is answered first.
(define (%refresh-folds rpc params)
  (let ([conn (eq-hashtable-ref %by-rpc rpc #f)])
    (when conn
      (for-each
        (lambda (d)
          (let ([b (%doc-buffer d)])
            (when (buffers:live? b)
              (call-as-owner %self (lambda () (spawn-task (lambda (restore) (folding:refresh! b))))))))
        (%conn-docs conn))))
  'null)

(define (%forget-outlines rpc)
  (let ([conn (eq-hashtable-ref %by-rpc rpc #f)])
    (when conn
      (for-each (lambda (d) (when (buffers:live? (%doc-buffer d)) (outline:forget! (%doc-buffer d)))) (%conn-docs conn)))))

(define (%on-idle)
  (when %highlight-pending?
    (set! %highlight-pending? #f)
    (let ([view (layout:selected-view)])
      (when (and view (views:buffer view) (pair? (%conns-of (views:buffer view))))
        (spawn-task (lambda (restore) (guard (c [(not (cancelled? c)) (void)]) (highlight view))))))))


;; Positions in an answer count on the text the request saw.
(define-record-type %asked-request
  (sealed #t)
  (fields version start end (mutable pending)))

(define (%ask! conn d method params start end on-answer)
  (let ([b (%doc-buffer d)] [asked (make-%asked-request (buffers:version (%doc-buffer d)) start end #f)])
    (%asked-request-pending-set! asked
      (jsonrpc:request-async (%conn-rpc conn) method params
        (lambda (result)
          (when (and (%live? conn) (memq d (%conn-docs conn)) (buffers:live? b))
            (on-answer asked result)))
        (lambda (c) (void))))
    asked))

(define (%cancel-asked! asked)
  (when (and asked (%asked-request-pending asked))
    (jsonrpc:cancel! (%asked-request-pending asked))))

(define (%lines-unchanged-since? b version)
  (let ([edits (buffers:edits-since b version)])
    (and edits (not (exists buffers:edit-moves? edits)))))


(define-record-type %lens-answer
  (sealed #t)
  (fields generation version lenses line-starts resolving))

(define %lens-generation 0)

(buffers:define-layer %lens-rows)

(tables:define-table code-lens-keymap "Keys at a code lens's button.")

(define (%draw-lens-row node view)
  (apply ui:button-row (document:node-attribute node 'indent 0)
    (map (lambda (item) (if (cdr item) (ui:marked-button code-lens-keymap (car item) (cdr item)) (ui:label (car item))))
         (document:node-attribute node 'items '()))))

(buffers:define-kind %lens-row (content atom) (draw %draw-lens-row))

(define (%resolves-lenses? conn) (%ref (%conn-caps conn) "codeLensProvider" "resolveProvider"))

;; A command with an empty name is a count, not something to run;
;; sending it would ask the server to run "".
(define (%lens-item conn answer i)
  (let* ([lens (vector-ref (%lens-answer-lenses answer) i)] [command (%ref lens "command")]
         [title (and (pair? command) (%ref command "title"))])
    (cond
      [(and (string? title) (string? (%ref command "command")) (not (string=? (%ref command "command") "")))
       (cons title (%fmt "~a-~a" (%lens-answer-generation answer) i))]
      [(string? title) (cons title #f)]
      [(%resolves-lenses? conn) (cons "…" #f)]
      [else #f])))

(define (%lens-character lens) (or (%ref lens "range" "start" "character") 0))

;; As VS Code places a lens at its line's first non-blank column; a
;; line of blanks alone has no text to line up with.
(define (%indent-column b p)
  (let ([doc (buffers:document b)])
    (let-values ([(start end) (%indentation-bounds doc p)])
      (if (and (fx< end (%content-end doc)) (not (eqv? (document:token doc end) #\newline)))
          (document:column doc end (buffers:with-buffer b (views:tab-width)))
          0))))

(define (%lens-row-spans b)
  (let ([rows (make-eqv-hashtable)])
    (for-each
      (lambda (conn)
        (let* ([d (%doc-of conn b)] [answer (and d (%doc-lenses d))])
          (when answer
            (let ([lenses (%lens-answer-lenses answer)])
              (for-each
                (lambda (i)
                  (let ([p (buffers:map-position b (vector-ref (%lens-answer-line-starts answer) i) (%lens-answer-version answer))]
                        [item (%lens-item conn answer i)])
                    (when (and p item)
                      (hashtable-update! rows p (lambda (items) (cons item items)) '()))))
                (list-sort (lambda (i j) (< (%lens-character (vector-ref lenses i)) (%lens-character (vector-ref lenses j))))
                           (iota (vector-length lenses))))))))
      (%ordered-conns b))
    (map (lambda (p) (list p p (list (cons 'before (%lens-row (list (cons 'items (reverse (hashtable-ref rows p '())))
                                                                    (cons 'indent (%indent-column b p))))))))
         (list-sort < (vector->list (hashtable-keys rows))))))

(define (%draw-lenses! b)
  (when (buffers:live? b)
    (buffers:set-spans! (buffers:layer b %lens-rows) 0 (document:length (buffers:document b)) (%lens-row-spans b))))

(define (%ask-lenses! conn d)
  (let ([b (%doc-buffer d)])
    (when (and (%doc-opened? d) (buffers:live? b) (jsonrpc:running? (%conn-rpc conn)))
      (%cancel-asked! (%doc-lenses-asked d))
      (%cancel-resolves! (%doc-lenses d))
      (if (%offers? conn 'code-lens b)
          (%doc-lenses-asked-set! d
            (%ask! conn d "textDocument/codeLens" `(("textDocument" . ,(%doc-identifier conn b))) #f #f
              (lambda (asked result)
                (when (eq? asked (%doc-lenses-asked d))
                  (%lenses-answered! conn d (%asked-request-version asked) result)))))
          (when (%doc-lenses d)
            (%doc-lenses-set! d #f)
            (%draw-lenses! b))))))

(define (%cancel-resolves! answer)
  (when answer
    (let ([resolving (%lens-answer-resolving answer)])
      (do ([i 0 (fx+ i 1)]) ((fx= i (vector-length resolving)))
        (let ([pending (vector-ref resolving i)])
          (when (jsonrpc:pending? pending)
            (jsonrpc:cancel! pending)
            (vector-set! resolving i #f)))))))

;; A server resolves each lens separately, so only those the views draw
;; are resolved, as VS Code resolves the visible ones.
(define (%resolve-drawn-lenses! conn d)
  (let* ([b (%doc-buffer d)] [answer (%doc-lenses d)] [hull (and answer (%resolves-lenses? conn) (%drawn-hull b))])
    (when hull
      (let ([lenses (%lens-answer-lenses answer)] [resolving (%lens-answer-resolving answer)])
        (do ([i 0 (fx+ i 1)]) ((fx= i (vector-length lenses)))
          (let ([p (buffers:map-position b (vector-ref (%lens-answer-line-starts answer) i) (%lens-answer-version answer))])
            (when (and p (<= (car hull) p (cdr hull)) (not (vector-ref resolving i)) (not (%ref (vector-ref lenses i) "command")))
              (vector-set! resolving i
                (jsonrpc:request-async (%conn-rpc conn) "codeLens/resolve" (vector-ref lenses i)
                  (lambda (resolved)
                    (vector-set! resolving i #t)
                    (when (and (pair? resolved) (eq? (%doc-lenses d) answer) (buffers:live? b))
                      (vector-set! lenses i resolved)
                      (%draw-lenses! b)))
                  ;; A lens whose resolve failed is asked again when the
                  ;; views next draw it, rather than wait forever.
                  (lambda (c) (vector-set! resolving i #f)))))))))))

(define (%lenses-answered! conn d version result)
  (let* ([b (%doc-buffer d)] [doc (buffers:document-at b version)])
    (when doc
      (set! %lens-generation (+ %lens-generation 1))
      (let* ([lenses (list->vector (filter pair? (%list result)))]
             [answer (make-%lens-answer %lens-generation version lenses
                       (vector-map (lambda (lens) (%position-of doc (or (%ref lens "range" "start" "line") 0) 0 (%conn-encoding conn)))
                                   lenses)
                       (make-vector (vector-length lenses) #f))])
        (%cancel-resolves! (%doc-lenses d))
        (%doc-lenses-set! d answer)
        (%draw-lenses! b)
        (%resolve-drawn-lenses! conn d)))))

(define (%run-lens! conn d lens)
  (execute-command (%conn-rpc conn) (%ref lens "command"))
  (when (and (%live? conn) (memq d (%conn-docs conn)) (not (memq d (%flush! conn))))
    (%ask-lenses! conn d)))

(define (%part-numbers part)
  (let ([fields (%split-on part #\-)])
    (and (= (length fields) 2)
         (let ([g (string->number (car fields))] [i (string->number (cadr fields))])
           (and (fixnum? g) (fixnum? i) (cons g i))))))

;; Two answers can draw the same row at the same line start, which views
;; takes for the same thing clicked, and a lens's arguments are the
;; server's for the text it saw, so a click runs nothing unless its
;; answer is still the newest and the lines have not moved since.
(define (%run-clicked-lens! posn)
  (let* ([view (views:posn-view posn)] [b (and view (views:buffer view))]
         [numbers (%part-numbers (views:posn-part posn))]
         [found (and b numbers
                     (exists (lambda (conn)
                               (let* ([d (%doc-of conn b)] [answer (and d (%doc-lenses d))])
                                 (and answer (= (%lens-answer-generation answer) (car numbers))
                                      (< (cdr numbers) (vector-length (%lens-answer-lenses answer)))
                                      (%lines-unchanged-since? b (%lens-answer-version answer))
                                      (list conn d (vector-ref (%lens-answer-lenses answer) (cdr numbers))))))
                             (%ordered-conns b)))])
    (unless found (error 'lsp:code-lens "Stale click: the code lens changed"))
    (apply %run-lens! found)))

(define (%lenses-at-point view)
  (let* ([b (views:buffer view)] [p (views:point view)])
    (apply append
      (map (lambda (conn)
             (if (not (%live? conn))
                 '()
                 (let* ([d (%doc-of conn b)]
                        [line (let-values ([(line character) (%position (buffers:document b) p (%conn-encoding conn))]) line)]
                        [result (request (%conn-rpc conn) "textDocument/codeLens" `(("textDocument" . ,(%doc-identifier conn b))))]
                        [here (filter (lambda (lens) (and (pair? lens) (eqv? (%ref lens "range" "start" "line") line))) (%list result))])
                   (filter values
                     (map (lambda (lens)
                            (let ([lens (if (and (not (%ref lens "command")) (%resolves-lenses? conn))
                                            (or (request (%conn-rpc conn) "codeLens/resolve" lens) lens)
                                            lens)])
                              (and (string? (%ref lens "command" "command")) (not (string=? (%ref lens "command" "command") ""))
                                   (list conn d lens))))
                          (list-sort (lambda (x y) (< (%lens-character x) (%lens-character y))) here))))))
           (%give (%ordered-conns b) 'code-lens b)))))

(define (%run-lens-at-point!)
  (let ([entries (%lenses-at-point (views:command-view 'lsp:code-lens))])
    (cond
      [(null? entries) (error 'lsp:code-lens "No code lens here")]
      [(null? (cdr entries)) (apply %run-lens! (car entries))]
      [else
       (let ([several? (fx> (length (%remove-duplicates (map car entries))) 1)])
         (apply %run-lens!
           (ask:choice "Code lens: "
             (map (lambda (e)
                    (let ([title (or (%ref (caddr e) "command" "title") "")])
                      (cons (if several? (%fmt "~a (~a)" title (%conn-title (car e))) title) e)))
                  entries))))])))

(commands:define-command (code-lens)
  "Runs the code lens whose button was clicked, unless the server has answered again or the lines have moved since it was drawn; from a key, asks the servers for the lenses of point's line and runs the one there, asking which when there are several."
  (let* ([e (keys:command-event)] [posn (and (keys:event? e) (keys:event-start e))])
    (if (and posn (views:posn-part posn))
        (%run-clicked-lens! posn)
        (%run-lens-at-point!))))


(define-record-type %hints-answer
  (sealed #t)
  (fields version hints))

(buffers:define-layer %inlay-hints)

(define (%draw-inlay-hint node view)
  (let* ([label (document:node-attribute node 'label "")] [left? (document:node-attribute node 'left? #f)]
         [tooltip (document:node-attribute node 'tooltip #f)] [start (if left? 1 0)])
    (haml (:span.lsp-inlay-hint
            (views:draw-text view (string-append (if left? " " "") label (if (document:node-attribute node 'right? #f) " " ""))
              (list (list start (+ start (string-length label))
                          `((face . (,(document:node-attribute node 'face 'lsp.inlay-hint) ,faces:shadow))
                            ,@(if tooltip `((title . ,tooltip)) '())))))))))

(buffers:define-kind %inlay-hint (content atom) (draw %draw-inlay-hint))

(define (%hint-label hint)
  (let ([label (%ref hint "label")])
    (if (string? label)
        label
        (apply string-append (map (lambda (part) (let ([v (%ref part "value")]) (if (string? v) v ""))) (%list label))))))

(define (%hint-datum hint)
  (let ([tooltip (let ([t (%ref hint "tooltip")]) (if (string? t) t (%ref t "value")))])
    (%inlay-hint
      (list (cons 'label (%hint-label hint))
            (cons 'face (case (%ref hint "kind") [(1) 'lsp.type-hint] [(2) 'lsp.parameter-hint] [else 'lsp.inlay-hint]))
            (cons 'tooltip (and (string? tooltip) tooltip))
            (cons 'left? (eq? (%ref hint "paddingLeft") #t))
            (cons 'right? (eq? (%ref hint "paddingRight") #t))))))

(define (%hint-spans b)
  (apply append
    (map (lambda (conn)
           (let* ([d (%doc-of conn b)] [answer (and d (%doc-hints d))])
             (if answer
                 (filter values
                   (map (lambda (hint)
                          (let ([p (buffers:map-position b (car hint) (%hints-answer-version answer))])
                            (and p (list p p (list (cons 'before (cdr hint)))))))
                        (%hints-answer-hints answer)))
                 '())))
         (%ordered-conns b))))

(define (%draw-hints! b)
  (when (buffers:live? b)
    (buffers:set-spans! (buffers:layer b %inlay-hints) 0 (document:length (buffers:document b)) (%hint-spans b))))

(define (%drawn-hull b)
  (let ([ranges (apply append (map views:drawn-ranges (views:showing b)))])
    (and (pair? ranges) (cons (apply min (map car ranges)) (apply max (map cdr ranges))))))

;; Asked for exactly what is drawn, hints and tokens would be asked again
;; at every line scrolled, and the line would show none until the answer
;; came, so a view's height more is asked on each side, as jit-lock's
;; chunks give Eglot a margin.
(define (%drawn-range doc hull)
  (let* ([first (document:line doc (car hull))] [last (document:line doc (cdr hull))] [more (fx+ (fx- last first) 1)])
    (cons (%clamp doc (document:line-start doc (fxmax 1 (fx- first more))))
          (%line-end doc (fxmin (%last-line doc) (fx+ last more))))))

(define-record-type %drawn-feature
  (sealed #t)
  (fields gives? asked set-asked! request answered clear!))

(define (%ask-drawn! feature conn d)
  (let ([b (%doc-buffer d)] [asked-of (%drawn-feature-asked feature)] [set-asked! (%drawn-feature-set-asked! feature)])
    (when (and (%doc-opened? d) (buffers:live? b) (jsonrpc:running? (%conn-rpc conn)))
      (if ((%drawn-feature-gives? feature) conn b)
          (let ([hull (%drawn-hull b)])
            (when hull
              (%cancel-asked! (asked-of d))
              (let ([lines (%drawn-range (buffers:document b) hull)])
                (let-values ([(method params start end) ((%drawn-feature-request feature) conn b (car lines) (cdr lines))])
                  (set-asked! d
                    (%ask! conn d method params start end
                      (lambda (asked result)
                        (when (eq? asked (asked-of d))
                          ((%drawn-feature-answered feature) conn d asked result)))))))))
          (begin
            (%cancel-asked! (asked-of d))
            (set-asked! d #f)
            ((%drawn-feature-clear! feature) conn d))))))

(define (%ask-all-drawn! conn d)
  (for-each (lambda (feature) (%ask-drawn! feature conn d)) %drawn-features))

(define (%hull-asked? b asked hull)
  (and asked
       (let ([start (buffers:map-position b (%asked-request-start asked) (%asked-request-version asked))]
             [end (buffers:map-position-after b (%asked-request-end asked) (%asked-request-version asked))])
         (and start end (<= start (car hull)) (<= (cdr hull) end)))))

(define (%wants-drawn? feature conn d hull)
  (and ((%drawn-feature-gives? feature) conn (%doc-buffer d))
       (not (%hull-asked? (%doc-buffer d) ((%drawn-feature-asked feature) d) hull))))

;; Typing moves what a view draws, and the edit itself asks again once it
;; is sent, so only a view that draws past what was asked asks now.
(define (%ask-when-drawn view b)
  (for-each
    (lambda (conn)
      (let ([d (%doc-of conn b)] [hull (%drawn-hull b)])
        (when (and d hull (%doc-opened? d))
          (%resolve-drawn-lenses! conn d)
          (let ([wanting (filter (lambda (feature) (%wants-drawn? feature conn d hull)) %drawn-features)])
            (unless (null? wanting)
              (%flush! conn)
              (for-each
                (lambda (feature)
                  (when (%wants-drawn? feature conn d (or (%drawn-hull b) hull))
                    (%ask-drawn! feature conn d)))
                wanting))))))
    (%conns-of b)))

;; A server's refresh asks again for every document of the connection;
;; those with changes to send are asked once those are sent.
(define (%asking-again ask!)
  (lambda (rpc params)
    (let ([conn (eq-hashtable-ref %by-rpc rpc #f)])
      (when conn
        (let ([asked (%flush! conn)])
          (for-each (lambda (d) (unless (memq d asked) (ask! conn d))) (%conn-docs conn)))))
    'null))

(define %hints
  (make-%drawn-feature
    (lambda (conn b) (%offers? conn 'inlay-hint b))
    %doc-hints-asked %doc-hints-asked-set!
    (lambda (conn b start end)
      (values "textDocument/inlayHint"
              `(("textDocument" . ,(%doc-identifier conn b))
                ("range" . ,(%range-at (buffers:document b) start end (%conn-encoding conn))))
              start end))
    (lambda (conn d asked result) (%hints-answered! conn d (%asked-request-version asked) result))
    (lambda (conn d)
      (when (%doc-hints d)
        (%doc-hints-set! d #f)
        (%draw-hints! (%doc-buffer d))))))

(define (%hints-answered! conn d version result)
  (let* ([b (%doc-buffer d)] [doc (buffers:document-at b version)])
    (when doc
      (%doc-hints-set! d
        (make-%hints-answer version
          (filter values
            (map (lambda (hint)
                   (and (pair? hint)
                        (cons (%position-of doc (or (%ref hint "position" "line") 0) (or (%ref hint "position" "character") 0) (%conn-encoding conn))
                              (%hint-datum hint))))
                 (%list result)))))
      (%draw-hints! b))))


;; Above syntax-highlighting's faces, so a server's colours win where it
;; gives one and the grammar's show elsewhere, as VS Code draws them;
;; below syntax's brackets, which colour by depth.
(buffers:define-layer %semantic-tokens (priority -8) (sticky after) (evaporate))

(tables:define-table semantic-token-types
  "Maps the name of a semantic token's type, as a server's legend names it, to the face its tokens are drawn in; a token whose type has no entry is drawn in no face.")

(tables:define-table semantic-token-modifiers
  "Maps the name of a semantic token's modifier to a face drawn over its type's face.")

;; Two servers' colours would fight, so only the first that gives tokens
;; colours a buffer, as VS Code takes one provider's.
(define (%tokens-conn b)
  (let ([conns (%give (%ordered-conns b) 'semantic-tokens b)]) (and (pair? conns) (car conns))))

(define (%request-tokens conn b start end)
  (let ([doc (buffers:document b)] [id (%doc-identifier conn b)])
    (if (%ref (%conn-caps conn) "semanticTokensProvider" "range")
        (values "textDocument/semanticTokens/range"
                `(("textDocument" . ,id) ("range" . ,(%range-at doc start end (%conn-encoding conn))))
                start end)
        (values "textDocument/semanticTokens/full" `(("textDocument" . ,id)) (%content-start doc) (%content-end doc)))))

(define (%tokens-answered! conn d asked result)
  (let* ([b (%doc-buffer d)] [version (%asked-request-version asked)] [doc (buffers:document-at b version)]
         [data (%ref result "data")])
    (when (and doc data)
      (let-values ([(spans trouble) (%token-spans conn doc data (%asked-request-start asked) (%asked-request-end asked))])
        (if trouble
            (%report-once! b (list 'semantic-tokens (%conn-name conn))
              (%fmt "lsp: ~a sent semantic tokens that cannot be read: ~a" (%conn-speaker conn) trouble))
            (begin
              (%set-token-spans! b (%asked-request-start asked) (%asked-request-end asked) spans version)
              (%doc-tokens?-set! d #t)))))))

(define (%drop-tokens! conn d)
  (when (%doc-tokens? d)
    (%doc-tokens?-set! d #f)
    (let ([b (%doc-buffer d)])
      (buffers:set-spans! (buffers:layer b %semantic-tokens) 0 (document:length (buffers:document b)) '()))))

;; Each token's line counts from the one before it and its start from the
;; one before on its line, so the data is read in order, along the text
;; of the range asked for, read once. A token past its line's end ends
;; there, since no multi-line token was offered.
(define (%token-spans conn doc data start end)
  (let* ([encoding (%conn-encoding conn)]
         [legend (%ref (%conn-caps conn) "semanticTokensProvider" "legend")]
         [faces-of (lambda (key table)
                     (let ([names (%ref legend key)])
                       (vector-map (lambda (name) (and (string? name) (tables:ref table name #f)))
                                   (if (vector? names) names '#()))))]
         [types (faces-of "tokenTypes" semantic-token-types)]
         [modifiers (faces-of "tokenModifiers" semantic-token-modifiers)]
         [values-of (make-eqv-hashtable)]
         [width (%width-in encoding)]
         [n (if (vector? data) (vector-length data) -1)]
         [last (%last-line doc)]
         [first (fx- (document:line doc start) 1)]
         [text (buffers:text-between doc start end)]
         [size (string-length text)]
         [plain? (fx= (fx- end start) size)]
         [line-start (and (fx= first 0) 0)]
         [index 0]
         [units 0])
    (define (value type mods)
      (let ([key (+ type (* mods (vector-length types)))])
        (or (hashtable-ref values-of key #f)
            (let* ([face (vector-ref types type)]
                   [faces (let loop ([j 0] [acc '()])
                            (if (fx= j (vector-length modifiers))
                                acc
                                (loop (fx+ j 1)
                                      (let ([f (vector-ref modifiers j)])
                                        (if (and f (bitwise-bit-set? mods j)) (cons f acc) acc)))))]
                   [v (and face (list (cons 'face (if (null? faces) face (append faces (list face))))))])
              (hashtable-set! values-of key v)
              v))))
    (define (line-end? j) (or (fx= j size) (char=? (string-ref text j) #\newline)))
    (define (move-to-line! from to)
      (if (fx< to first)
          (set! line-start #f)
          (let skip ([j (or line-start 0)] [l (if line-start from first)])
            (cond
              [(or (fx= l to) (fx= j size)) (set! line-start j)]
              [(char=? (string-ref text j) #\newline) (skip (fx+ j 1) (fx+ l 1))]
              [else (skip (fx+ j 1) l)])))
      (set! index (or line-start 0))
      (set! units 0))
    (define (place line column len)
      (cond
        [(not plain?)
         (values (%position-of doc line column encoding)
                 (fxmin (%position-of doc line (fx+ column len) encoding) (%line-end doc (fx+ line 1))))]
        [(not line-start) (values #f #f)]
        [(and (fx= line-start size) (fx> line first)) (values 'past #f)]
        [else
         (let walk ()
           (when (and (not (line-end? index)) (fx< units column))
             (set! units (fx+ units (width (string-ref text index))))
             (set! index (fx+ index 1))
             (walk)))
         (let reach ([j index] [u units])
           (if (or (line-end? j) (fx>= u (fx+ column len)))
               (values (fx+ start index) (fx+ start j))
               (reach (fx+ j 1) (fx+ u (width (string-ref text j))))))]))
    (cond
      [(fx< n 0) (values '() "data is not a list")]
      [(not (fx= (fxmod n 5) 0)) (values '() (%fmt "~a numbers, not five for each token" n))]
      [else
       (let loop ([i 0] [line 0] [column 0] [spans '()])
         (if (fx= i n)
             (values (reverse spans) #f)
             (let ([dl (vector-ref data i)] [ds (vector-ref data (fx+ i 1))] [len (vector-ref data (fx+ i 2))]
                   [type (vector-ref data (fx+ i 3))] [mods (vector-ref data (fx+ i 4))])
               (cond
                 [(not (and (fixnum? dl) (fixnum? ds) (fixnum? len) (fixnum? type) (exact? mods) (integer? mods)
                            (fx>= dl 0) (fx>= ds 0) (fx>= len 0) (fx>= type 0) (>= mods 0)))
                  (values '() (%fmt "token ~a is not five whole numbers" (fxquotient i 5)))]
                 [(fx>= type (vector-length types)) (values '() (%fmt "type ~a is not in the legend" type))]
                 [(fx> (fx+ line dl 1) last) (values '() (%fmt "line ~a is past the last line" (fx+ line dl)))]
                 [else
                  (let ([column (fx+ (if (fx> dl 0) 0 column) ds)] [to (fx+ line dl)])
                    (when (and plain? (fx> dl 0)) (move-to-line! line to))
                    (let-values ([(s e) (place to column len)])
                      (cond
                        [(eq? s 'past) (values (reverse spans) #f)]
                        [(and s (fx< s e) (value type mods)) => (lambda (v) (loop (fx+ i 5) to column (cons (list s e v) spans)))]
                        [else (loop (fx+ i 5) to column spans)])))]))))])))

;; Setting spans redraws the lines they cover, and most of an answer is
;; what the layer holds already, so an answer about the text as it is
;; sets only the run from its first difference to its last.
(define (%set-token-spans! b start end spans version)
  (let ([layer (buffers:layer b %semantic-tokens)])
    (if (fx= version (buffers:version b))
        (let prefix ([old (buffers:spans layer start end)] [new spans] [from start])
          (if (and (pair? old) (pair? new) (equal? (car old) (car new)))
              (prefix (cdr old) (cdr new) (cadar new))
              (unless (and (null? old) (null? new))
                (let suffix ([old (reverse old)] [new (reverse new)] [to end])
                  (if (and (pair? old) (pair? new) (equal? (car old) (car new)))
                      (suffix (cdr old) (cdr new) (caar new))
                      (buffers:set-spans! layer from (fxmax from to) (reverse new)))))))
        (buffers:set-spans! layer start end spans version))))

(define %tokens
  (make-%drawn-feature (lambda (conn b) (eq? conn (%tokens-conn b))) %doc-tokens-asked %doc-tokens-asked-set!
                       %request-tokens %tokens-answered! %drop-tokens!))

(define %drawn-features (list %hints %tokens))

;; Another connection may give tokens once this one's are gone.
(define (%tokens-released! d b)
  (when (and (%doc-tokens? d) (buffers:live? b))
    (%drop-tokens! #f d)
    (let ([conn (%tokens-conn b)])
      (when conn (%ask-drawn! %tokens conn (%doc-of conn b))))))


(define (%diagnostic-data b start end source)
  (filter values
    (map (lambda (d) (and (eq? (diagnostics:diagnostic-source d) source) (diagnostics:diagnostic-data d)))
         (diagnostics:in b start end))))

;; Each request waits, so a connection may end while another answers;
;; one that has gives nothing.
(define (%actions-at b start end kind trigger-kind)
  (apply append
    (map (lambda (conn)
           (if (not (%live? conn))
               '()
               (let* ([versions (%versions (list conn))]
                      [result (request (%conn-rpc conn) "textDocument/codeAction"
                                `(("textDocument" . ,(%doc-identifier conn b))
                                  ("range" . ,(%range-at (buffers:document b) start end (%conn-encoding conn)))
                                  ("context" ("diagnostics" . ,(list->vector (%diagnostic-data b start end (%conn-source conn))))
                                   ,@(if kind `(("only" . ,(vector kind))) '())
                                   ("triggerKind" . ,trigger-kind))))])
                 (map (lambda (a) (list conn a versions)) (%list result)))))
         (%give (%ordered-conns b) 'code-action b))))

(define (%action-label entry several?)
  (let ([title (or (%ref (cadr entry) "title") "")])
    (if several? (%fmt "~a (~a)" title (%conn-speaker (car entry))) title)))

(define (%preferred-first entries)
  (append (filter (lambda (e) (eq? (%ref (cadr e) "isPreferred") #t)) entries)
          (remp (lambda (e) (eq? (%ref (cadr e) "isPreferred") #t)) entries)))

(define (%run-action! entry)
  (let* ([conn (car entry)] [action (cadr entry)] [versions (caddr entry)]
         [action (if (and (not (%ref action "edit")) (string? (%ref action "title")) (not (string? (%ref action "command")))
                          (%ref (%conn-caps conn) "codeActionProvider" "resolveProvider"))
                     (or (jsonrpc:request (%conn-rpc conn) "codeAction/resolve" action) action)
                     action)])
    (if (string? (%ref action "command"))
        (execute-command (%conn-rpc conn) action)
        (begin
          (let ([edit (%ref action "edit")]) (when (pair? edit) (%apply-workspace-edit! conn edit versions)))
          (let ([command (%ref action "command")]) (when (pair? command) (execute-command (%conn-rpc conn) command)))))))

(define (%choose-and-run! entries who)
  (when (null? entries) (error who "No code actions here"))
  (let ([several? (fx> (length (%remove-duplicates (map car entries))) 1)] [entries (%preferred-first entries)])
    (%run-action! (if (null? (cdr entries))
                      (car entries)
                      (ask:choice "Code action: " (map (lambda (e) (cons (%action-label e several?) e)) entries))))))

(define (%remove-duplicates l) (fold-right (lambda (x acc) (if (memq x acc) acc (cons x acc))) '() l))

(define %hinted #f)

(define %action-kinds '("quickfix" "refactor.extract" "refactor.inline" "refactor.rewrite" "source.organizeImports"))

(define (%action-range)
  (let* ([event (keys:command-event)]
         [posn (and event (not (string? event)) (keys:event-end event))]
         [view (if posn (or (views:posn-view posn) (views:current)) (views:current))]
         [b (views:buffer view)]
         [p (or (and posn (views:posn-point posn)) (views:point view))]
         [mark (and (not posn) (views:mark view))])
    (cond
      [(and mark (not (fx= mark (views:point view)))) (values b (fxmin mark p) (fxmax mark p))]
      [(pair? (diagnostics:in b p))
       (let ([ds (diagnostics:in b p)])
         (values b (apply min (map diagnostics:diagnostic-start ds)) (apply max (map diagnostics:diagnostic-end ds))))]
      [else
       (let-values ([(s e) (guard (c [(not (cancelled? c)) (values #f #f)]) (syntax:symbol-bounds b p))])
         (if s (values b s e) (values b p p)))])))

(commands:define-command (code-actions [start #f] [end #f] [kind (and (commands:prefix-argument) (ask:line-with-candidates "Action kind: " %action-kinds))])
  "Runs a code action from START to END, by default the region, else the diagnostics at point or at the click, else the symbol at point, chosen among every connection's; with C-u, of a kind asked for."
  (let-values ([(b s e) (if start (values (buffers:current) start (or end start)) (%action-range))])
    (let ([kind (and kind (not (equal? kind "")) kind)])
      (let ([hinted %hinted])
        (if (and hinted (not kind) (eq? (car hinted) b) (eqv? (cadr hinted) (buffers:version b)) (eqv? (caddr hinted) s))
            (%run-action! (cadddr hinted))
            (%choose-and-run! (%actions-at b s e kind 1) 'lsp:code-actions))))))

(define (%run-kind! who kind whole?)
  (let* ([view (views:current)] [b (views:buffer view)] [doc (buffers:document b)]
         [p (views:point view)]
         [entries (if whole?
                      (%actions-at b (%content-start doc) (%content-end doc) kind 1)
                      (let-values ([(b s e) (%action-range)]) (%actions-at b s e kind 1)))]
         [entries (filter (lambda (e) (let ([k (%ref (cadr e) "kind")]) (or (not (string? k)) (string=? k kind)
                                                                            (and (> (string-length k) (string-length kind))
                                                                                 (string=? (substring k 0 (string-length kind)) kind)))))
                          entries)])
    (%choose-and-run! entries who)))

(commands:define-command (organize-imports)
  "Runs the code action of kind source.organizeImports, without asking when there is one."
  (%run-kind! 'lsp:organize-imports "source.organizeImports" #t))

(commands:define-command (quickfix)
  "Runs a code action of kind quickfix at point, without asking when there is one."
  (%run-kind! 'lsp:quickfix "quickfix" #f))

(define (code-action-hint view)
  (and (code-action-hint?)
       (guard (c [(and (not (cancelled? c)) (or (jsonrpc:ended? c) (jsonrpc:timeout? c))) #f])
         (%code-action-hint view))))

(define (%code-action-hint view)
  (let* ([b (views:buffer view)] [p (views:point view)] [ds (diagnostics:in b p)])
    (and (pair? ds)
         (let* ([s (apply min (map diagnostics:diagnostic-start ds))] [e (apply max (map diagnostics:diagnostic-end ds))]
                [entries (%preferred-first (%actions-at b s e #f 2))])
           (and (pair? entries)
                (let ([key (let ([keys (filter (lambda (k) (not (char=? (string-ref k 0) #\<))) (keys:where-is #f code-actions))])
                             (if (pair? keys) (car keys) "M-x lsp:code-actions"))])
                  (set! %hinted (and (null? (cdr entries)) (list b (buffers:version b) s (car entries))))
                  (docs-at-point:make-doc
                    (if (null? (cdr entries))
                        (%fmt "~a (~a)" (%ref (cadar entries) "title") key)
                        (%fmt "~a code actions (~a)" (length entries) key)))))))))


(define (%rename-default)
  (let* ([view (views:current)] [b (views:buffer view)] [conns (%give (%ordered-conns b) 'rename b)])
    (when (null? conns) (error 'lsp:rename "No server renames here"))
    (let* ([conn (car conns)]
           [prepare? (%ref (%conn-caps conn) "renameProvider" "prepareProvider")]
           [prepared (and prepare? (request (%conn-rpc conn) "textDocument/prepareRename" (%point-params conn b (views:point view))))]
           [default (cond
                      [(and (pair? prepared) (string? (%ref prepared "placeholder"))) (%ref prepared "placeholder")]
                      [(and (pair? prepared) (pair? (%ref prepared "start")))
                       (let-values ([(s e) (%bounds-at (buffers:document b) prepared (%conn-encoding conn))])
                         (buffers:text-between (buffers:document b) s e))]
                      [else (or (%identifier-at view) "")])])
      (when (and prepare? (not (pair? prepared)))
        (error 'lsp:rename "Can't rename here"))
      (ask:line (%fmt "Rename `~a' to: " default) default))))

(commands:define-command (rename [name (%rename-default)])
  "Renames the identifier at point to NAME across the project."
  (let* ([view (views:current)] [b (views:buffer view)] [conns (%give (%ordered-conns b) 'rename b)])
    (when (null? conns) (error 'lsp:rename "No server renames here"))
    (let* ([conn (car conns)] [versions (%versions (list conn))]
           [edit (request (%conn-rpc conn) "textDocument/rename" (append (%point-params conn b (views:point view)) `(("newName" . ,name))))])
      (%apply-workspace-edit! conn edit versions))))

;; files:trim-trailing-whitespace? deletes the empty lines ending the
;; text as well as each line's trailing blanks, so it answers both.
(define (%formatting-options b)
  (buffers:with-buffer b
    `(("tabSize" . ,(views:tab-width)) ("insertSpaces" . ,(not (indentation:use-tabs?)))
      ("trimTrailingWhitespace" . ,(files:trim-trailing-whitespace?)) ("insertFinalNewline" . ,(files:require-final-newline))
      ("trimFinalNewlines" . ,(files:trim-trailing-whitespace?)))))

(define (%format! b start end who)
  (let* ([ranged? (and start (fx< start end))]
         [conns (%give (%ordered-conns b) (if ranged? 'range-formatting 'formatting) b)])
    (when (null? conns) (error who "No server formats here"))
    (let* ([conn (car conns)] [version (begin (%flush! conn) (buffers:version b))]
           [edits (if ranged?
                      (jsonrpc:request (%conn-rpc conn) "textDocument/rangeFormatting"
                        `(("textDocument" . ,(%doc-identifier conn b))
                          ("range" . ,(%range-at (buffers:document b) start end (%conn-encoding conn)))
                          ("options" . ,(%formatting-options b))))
                      (jsonrpc:request (%conn-rpc conn) "textDocument/formatting"
                        `(("textDocument" . ,(%doc-identifier conn b)) ("options" . ,(%formatting-options b)))))])
      (%apply-text-edits! conn b (%list edits) version))))

(commands:define-command (format)
  "Formats the region, or the buffer when there is none, with the first connection that gives formatting."
  (let* ([view (views:current)] [b (views:buffer view)] [mark (views:mark view)] [p (views:point view)])
    (if (and mark (not (fx= mark p)))
        (%format! b (fxmin mark p) (fxmax mark p) 'lsp:format)
        (%format! b #f #f 'lsp:format))))

(commands:define-command (format-buffer [b (buffers:current)])
  "Formats the buffer B with the first connection that gives formatting."
  (%format! b #f #f 'lsp:format-buffer))

(define (%on-type-format! b edit inserted)
  (when (and (fx= (string-length inserted) 1) (buffers:with-buffer b (on-type-formatting?)))
    (let ([c (string-ref inserted 0)])
      (for-each
        (lambda (conn)
          (let* ([provider (%ref (%conn-caps conn) "documentOnTypeFormattingProvider")]
                 [triggers (and (pair? provider) (cons (%ref provider "firstTriggerCharacter") (%list (%ref provider "moreTriggerCharacter"))))])
            (when (and triggers (member (string c) triggers))
              (let ([p (fx+ (buffers:edit-start edit) 1)] [version (buffers:version b)])
                (call-as-owner %self
                  (lambda ()
                    (spawn-task
                      (lambda (restore)
                        (guard (e [(not (cancelled? e)) (void)])
                          (%flush! conn)
                          ;; Edits made after the typed character, such as the
                          ;; same command's indentation, move the position the
                          ;; request would name, and any answer would be dropped.
                          (when (eqv? version (buffers:version b))
                            (let ([edits (jsonrpc:request (%conn-rpc conn) "textDocument/onTypeFormatting"
                                           (append (%point-params conn b p) `(("ch" . ,(string c)) ("options" . ,(%formatting-options b)))))])
                              (%apply-text-edits! conn b (%list edits) version))))))))))))
        (let ([first (%give (%ordered-conns b) 'on-type-formatting b)]) (if (pair? first) (list (car first)) '()))))))


(define (%lost-of b) (filter (lambda (conn) (%doc-of conn b)) %lost))

(tables:define-table %status-keymap "Clicks on a language server in the status line.")

(define (%status-button conn text)
  (haml (:button.lsp-status-server ([type "button"] [tabindex "-1"]
                                    [data-tuna-at (views:keymap-mark %status-keymap (number->string (%conn-number conn)))])
          text)))

;; A lost connection is not made again unasked, so it stays in view until
;; it is.
(define (show-status view)
  (let ([b (views:buffer view)])
    (and b
         (let ([conns (%ordered-conns b)] [lost (%lost-of b)])
           (and (or (pair? conns) (pair? lost))
                (haml (:span.lsp-status
                        (map (lambda (conn) (list (%status-button conn (string-append (%conn-title conn) " lost")) " ")) lost)
                        (map (lambda (conn)
                               (let ([progress (and (report-progress?) (%conn-progress conn))])
                                 (list
                                   (%status-button conn
                                     (string-append
                                       (%conn-title conn)
                                       (if progress
                                           (%fmt " ~a~a" (car progress) (if (number? (cadr progress)) (%fmt " ~a%" (cadr progress)) ""))
                                           "")
                                       (if (%conn-error conn) " !" "")))
                                   " ")))
                             conns))))))))

(commands:define-command (%status-clicked [event (keys:command-event)])
  "Connects the connection clicked in a status line again when it was lost, else shows its last error and its events log."
  (let* ([posn (keys:event-end event)] [b (views:buffer (layout:part-view (views:posn-node posn)))] [number (views:posn-part posn)]
         [clicked (lambda (conns) (find (lambda (conn) (equal? number (number->string (%conn-number conn)))) conns))])
    (cond
      [(clicked (%lost-of b)) => (lambda (conn) (reconnect (%conn-rpc conn)))]
      [(clicked (%ordered-conns b))
       => (lambda (conn)
            (when (%conn-error conn)
              (ask:message (%conn-error conn))
              (%conn-error-set! conn #f))
            (layout:display-buffer (jsonrpc:events-buffer (%conn-rpc conn))))])))

(ui:define-segment status (show show-status))


(define-server rust-analyzer '("rust-analyzer"))
(define-server neocmakelsp '("neocmakelsp" "stdio"))
(define-server cmake-language-server '("cmake-language-server"))
(define-server vim-language-server '("vim-language-server" "--stdio"))
(define-server rass-python '("rass" "python"))
;; A Python project often has no repository, and these servers find its
;; settings and environment from the root. Each list is nvim-lspconfig's,
;; in its priority order; it leaves out .git, which projects:find gives
;; with its rules for submodules.
(define-server pylsp '("pylsp") (root '("pyproject.toml" "setup.py" "setup.cfg" "requirements.txt" "Pipfile")))
(define-server pyls '("pyls"))
(define-server basedpyright '("basedpyright-langserver" "--stdio")
  (root '("pyrightconfig.json" "pyproject.toml" "setup.py" "setup.cfg" "requirements.txt" "Pipfile")))
(define-server pyright '("pyright-langserver" "--stdio")
  (root '("pyrightconfig.json" "pyproject.toml" "setup.py" "setup.cfg" "requirements.txt" "Pipfile")))
(define-server pyrefly '("pyrefly" "lsp")
  (root '("pyrefly.toml" "pyproject.toml" "setup.py" "setup.cfg" "requirements.txt" "Pipfile")))
(define-server ty '("ty" "server") (root '("ty.toml" "pyproject.toml" "setup.py" "setup.cfg" "requirements.txt")))
(define-server jedi-language-server '("jedi-language-server")
  (root '("pyproject.toml" "setup.py" "setup.cfg" "requirements.txt" "Pipfile")))
(define-server ruff '("ruff" "server") (root '("pyproject.toml" "ruff.toml" ".ruff.toml")))
(define-server ruff-lsp '("ruff-lsp") (root '("pyproject.toml" "ruff.toml")))
(define-server vscode-json-language-server '("vscode-json-language-server" "--stdio"))
(define-server vscode-json-languageserver '("vscode-json-languageserver" "--stdio"))
(define-server json-languageserver '("json-languageserver" "--stdio"))
(define-server rass-ts '("rass" "ts"))
(define-server typescript-language-server '("typescript-language-server" "--stdio"))
(define-server bash-language-server '("bash-language-server" "start"))
(define-server phpactor '("phpactor" "language-server"))
(define-server php-language-server '("php" "vendor/felixfbecker/language-server/bin/php-language-server.php"))
(define-server clangd '("clangd"))
(define-server ccls '("ccls"))
(define-server ocamllsp '("ocamllsp"))
(define-server ruby-lsp '("ruby-lsp"))
(define-server haskell-language-server '("haskell-language-server-wrapper" "--lsp"))
(define-server static-ls '("static-ls"))
(define-server elm-language-server '("elm-language-server"))
(define-server mint '("mint" "ls"))
(define-server kotlin-language-server '("kotlin-language-server"))
(define-server gopls '("gopls"))
(define-server r-languageserver '("R" "--slave" "-e" "languageserver::run()"))
(define-server jdtls '("jdtls"))
(define-server java-language-server '("java-language-server"))
(define-server dart '("dart" "language-server" "--client-id" "tuna.lsp-dart"))
(define-server elixir-ls '("language_server.sh"))
(define-server lexical '("start_lexical.sh"))
(define-server ada-language-server '("ada_language_server"))
(define-server ada-language-server-gpr '("ada_language_server" "--language-gpr"))
(define-server metals '("metals"))
(define-server metals-emacs '("metals-emacs"))
(define-server racket-langserver '("racket" "-l" "racket-langserver"))
(define-server digestif '("digestif"))
(define-server texlab '("texlab"))
(define-server elp '("elp" "server"))
(define-server wat-server '("wat_server"))
(define-server yaml-language-server '("yaml-language-server" "--stdio"))
(define-server tombi '("tombi" "lsp"))
(define-server nil-ls '("nil"))
(define-server rnix-lsp '("rnix-lsp"))
(define-server nixd '("nixd"))
(define-server nls '("nls"))
(define-server nu '("nu" "--lsp"))
(define-server fennel-ls '("fennel-ls"))
(define-server move-analyzer '("move-analyzer"))
(define-server fortls '("fortls"))
(define-server futhark '("futhark" "lsp"))
(define-server lua-language-server '("lua-language-server"))
(define-server lua-lsp '("lua-lsp"))
(define-server yang-language-server '("yang-language-server"))
(define-server zls '("zls"))
(define-server vscode-css-language-server '("vscode-css-language-server" "--stdio"))
(define-server css-languageserver '("css-languageserver" "--stdio"))
(define-server vscode-html-language-server '("vscode-html-language-server" "--stdio"))
(define-server html-languageserver '("html-languageserver" "--stdio"))
(define-server docker-langserver '("docker-langserver" "--stdio"))
(define-server clojure-lsp '("clojure-lsp"))
(define-server omnisharp '("omnisharp" "-lsp"))
(define-server omnisharp-mixed-case '("OmniSharp" "-lsp"))
(define-server csharp-ls '("csharp-ls"))
(define-server purescript-language-server '("purescript-language-server" "--stdio"))
(define-server perl-language-server '("perl" "-MPerl::LanguageServer" "-e" "Perl::LanguageServer::run"))
(define-server marksman '("marksman" "server"))
(define-server dot-language-server '("dot-language-server" "--stdio"))
(define-server terraform-ls '("terraform-ls" "serve"))
(define-server uiua '("uiua" "lsp"))
(define-server millet (lambda (root) (if root (list "millet-ls" root) (list "millet-ls"))))
(define-server blueprint-compiler '("blueprint-compiler" "lsp"))
(define-server ols '("ols"))
;; Eglot names no server for Typst or templ; these are the servers Helix
;; and nvim-lspconfig start for them.
(define-server tinymist '("tinymist"))
(define-server templ '("templ" "lsp"))

;; czlsp asks for each project's library folders. A folder of plugins is
;; asked about in a process of its own, since its files stand in for the
;; plugins this one runs and its tests use libraries this one lacks. In a
;; folder that is neither that nor the configuration's, only a file that
;; names a language is known to be for a program, and an import Chez would
;; refuse in any other file must stay an error. Another program may have
;; plugins of the same names, so its files never get Tuna's folders.
(define (%scheme-folders folder)
  (define (holds-configuration?)
    (let* ([file (host-real-path (plugins:configuration-file))] [prefix (%with-slash folder)] [n (string-length prefix)])
      (and file (fx> (string-length file) n) (string=? (substring file 0 n) prefix))))
  (define (for-every-file folders) `(("libraryDirectories" . ,(list->vector folders))))
  (define (for-files-in-a-language folders) `(("languageLibraryDirectories" . ,(list->vector folders))))
  (define (for-open-files)
    (for-files-in-a-language
      (cond
        [(%other-program (%open-first-lines folder)) => (lambda (program) (%program-folders program (%configuration-folder program) folder))]
        [else (plugins:library-folders)])))
  (cond
    [(not (and folder (projects:find folder))) (for-open-files)]
    [(%other-program (%plugin-first-lines folder)) => (lambda (program) (for-every-file (%program-folders program folder folder)))]
    [(and (member "tuna" (scheme-programs))
          (%printed-folders (car (command-line)) (list (string-append "--config=" (plugins:configuration-file))) folder))
     => for-every-file]
    [(holds-configuration?) (for-every-file (plugins:library-folders))]
    [else (for-open-files)]))

;; The program the first of the lines names that is neither Tuna nor a
;; language Tuna knows, unless one is Tuna's.
(define (%other-program lines)
  (define (program line)
    (and (string? line) (fx> (string-length line) 2) (string=? (substring line 0 2) "#!")
         (let ([name (car (%split-on (substring line 2 (string-length line)) #\space))])
           (and (not (string=? name ""))
                (for-all (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\- #\_)))) (string->list name))
                name))))
  (define (known? name)
    (or (member name '("r6rs" "chezscheme"))
        (let-values ([(source object found?)
                      (default-library-search-handler 'lsp (list (string->symbol name) 'lang) (library-directories) (library-extensions))])
          source)
        (member (list (string->symbol name) 'lang) (library-list))))
  (let ([programs (filter values (map program lines))])
    (and (not (member "tuna" programs)) (find (lambda (name) (not (known? name))) programs))))

(define (%plugin-first-lines folder)
  (define (entries path) (guard (c [(i/o-error? c) '()]) (sort string<? (directory-list path))))
  (filter string?
    (map (lambda (file) (and (file-regular? file) (call-with-input-file file get-line)))
         (append (map (lambda (id) (%fmt "~a/plugins/~a/src/~a.sls" folder id id)) (entries (string-append folder "/plugins")))
                 (map (lambda (entry) (%fmt "~a/src/~a" folder entry))
                      (filter (lambda (entry) (string=? (path-extension entry) "sls")) (entries (string-append folder "/src"))))))))

(define (%open-first-lines folder)
  (define (first-line b)
    (let* ([doc (buffers:document b)] [start (document:text doc 0 (fxmin 100 (document:length doc)))])
      (car (%split-on start #\newline))))
  (let* ([prefix (if folder (%with-slash folder) "")] [n (string-length prefix)])
    (fold-left
      (lambda (lines conn)
        (if (eq? (%conn-name conn) czlsp)
            (append lines
              (filter values
                (map (lambda (d)
                       (let* ([b (%doc-buffer d)] [path (and (buffers:live? b) (files:path b))])
                         (and path (fx>= (string-length path) n) (string=? (substring path 0 n) prefix) (first-line b))))
                     (%conn-docs conn))))
            lines))
      '() %connections)))

(define (%configuration-folder program)
  (let ([given (getenv "XDG_CONFIG_HOME")])
    (%fmt "~a/~a" (if (and given (path-absolute? given)) given (string-append (getenv "HOME") "/.config")) program)))

(define %told-of '())

;; What the program says of its library folders, or none, and why once. The
;; file that names it comes with whatever folder is opened, so only a
;; program the user listed is run.
(define (%program-folders program directory folder)
  (define (tell message . arguments)
    (let ([key (cons program folder)])
      (unless (member key %told-of)
        (set! %told-of (cons key %told-of))
        (report-warning 'lsp "~a holds files for ~a, so czlsp is given no library folders for it: ~a" (or folder "a file's folder") program
          (apply %fmt message arguments))))
    '())
  (if (member program (scheme-programs))
      (or (guard (c [(not (cancelled? c)) (tell "~a" (%condition-text c))]) (%printed-folders program '() directory))
          (tell "~a --library-directories in ~a failed" program directory))
      (tell "lsp:scheme-programs does not list ~a" program)))

(define (%printed-folders program arguments directory)
  (let-values ([(status output errors)
                (processes:run program (cons "--library-directories" arguments) "" (processes:options [directory directory] [separate-stderr #t]))])
    (and (eqv? status 0) (cdr (read (open-string-input-port (utf8->string output)))))))

(define-server czlsp '("czlsp" "--stdio")
  (configuration (lambda (folder) `(("czlsp" ,@(%scheme-folders folder))))))

;; A module loaded later can bring folders that czlsp has already asked
;; about.
(define %library-directories (library-directories))
(define (%module-loaded loaded name)
  (loaded name)
  (unless (eq? (library-directories) %library-directories)
    (set! %library-directories (library-directories))
    (spawn-task
      (lambda (restore)
        (for-each (lambda (conn) (when (and (eq? (%conn-name conn) czlsp) (%conn-ready? conn)) (%send-configuration! conn)))
          %connections)))))
(advice-add! module-loaded %module-loaded)

(for-each
  (lambda (entry) (tables:set! language-servers (car entry) (cdr entry)))
  `(("rust" ,rust-analyzer)
    ("cmake" (,neocmakelsp ,cmake-language-server))
    ("vim" ,vim-language-server)
    ("python" (,rass-python ,pylsp ,pyls ,basedpyright ,pyright ,pyrefly ,ty ,jedi-language-server ,ruff ,ruff-lsp))
    ("json" (,vscode-json-language-server ,vscode-json-languageserver ,json-languageserver))
    ("jsonc" (,vscode-json-language-server ,vscode-json-languageserver ,json-languageserver))
    ("javascript" (,rass-ts ,typescript-language-server))
    ("javascriptreact" (,rass-ts ,typescript-language-server))
    ("typescript" (,rass-ts ,typescript-language-server))
    ("typescriptreact" (,rass-ts ,typescript-language-server))
    ("shellscript" ,bash-language-server)
    ("php" (,phpactor ,php-language-server))
    ("c" (,clangd ,ccls))
    ("cpp" (,clangd ,ccls))
    ("objective-c" (,clangd ,ccls))
    ("ocaml" ,ocamllsp)
    ("reason" ,ocamllsp)
    ("ruby" ,ruby-lsp)
    ("haskell" (,haskell-language-server ,static-ls))
    ("elm" ,elm-language-server)
    ("mint" ,mint)
    ("kotlin" ,kotlin-language-server)
    ("go" ,gopls)
    ("go.mod" ,gopls)
    ("go.work" ,gopls)
    ("r" ,r-languageserver)
    ("java" (,jdtls ,java-language-server))
    ("dart" ,dart)
    ("elixir" (,elixir-ls ,lexical))
    ("heex" (,elixir-ls ,lexical))
    ("ada" ,ada-language-server)
    ("gpr" ,ada-language-server-gpr)
    ("scala" (,metals ,metals-emacs))
    ("racket" ,racket-langserver)
    ("scheme" ,czlsp)
    ("latex" (,digestif ,texlab))
    ("tex" (,digestif ,texlab))
    ("context" (,digestif ,texlab))
    ("texinfo" (,digestif ,texlab))
    ("bibtex" (,digestif ,texlab))
    ("erlang" ,elp)
    ("wat" ,wat-server)
    ("yaml" ,yaml-language-server)
    ("toml" ,tombi)
    ("nix" (,nil-ls ,rnix-lsp ,nixd))
    ("nickel" ,nls)
    ("nushell" ,nu)
    ("fennel" ,fennel-ls)
    ("move" ,move-analyzer)
    ("fortran" ,fortls)
    ("futhark" ,futhark)
    ("lua" (,lua-language-server ,lua-lsp))
    ("yang" ,yang-language-server)
    ("zig" ,zls)
    ("css" (,vscode-css-language-server ,css-languageserver))
    ("html" (,vscode-html-language-server ,html-languageserver))
    ("dockerfile" ,docker-langserver)
    ("clojure" ,clojure-lsp)
    ("clojurescript" ,clojure-lsp)
    ("csharp" (,omnisharp ,omnisharp-mixed-case ,csharp-ls))
    ("purescript" ,purescript-language-server)
    ("perl" ,perl-language-server)
    ("markdown" ,marksman)
    ("dot" ,dot-language-server)
    ("terraform" ,terraform-ls)
    ;; Eglot sends a variable file as terraform; Helix and nvim-lspconfig
    ;; send terraform-vars, which terraform-ls also serves.
    ("terraform-vars" ,terraform-ls)
    ("uiua" ,uiua)
    ("sml" ,millet)
    ("blueprint" ,blueprint-compiler)
    ("odin" ,ols)
    ("typst" ,tinymist)
    ("templ" ,templ)))


(for-each (lambda (entry) (tables:set! semantic-token-types (car entry) (cdr entry)))
  `(("namespace" . ,faces:module) ("type" . ,faces:type) ("class" . ,faces:type) ("enum" . ,faces:type)
    ("interface" . ,faces:type) ("struct" . ,faces:type) ("typeParameter" . ,faces:type)
    ("parameter" . ,faces:variable.parameter) ("variable" . ,faces:variable) ("property" . ,faces:property)
    ("enumMember" . ,faces:constant) ("event" . ,faces:variable) ("function" . ,faces:function)
    ("method" . ,faces:function.method) ("macro" . ,faces:keyword.directive) ("keyword" . ,faces:keyword)
    ("modifier" . ,faces:keyword) ("comment" . ,faces:comment) ("string" . ,faces:string) ("number" . ,faces:number)
    ("regexp" . ,faces:string.regexp) ("operator" . ,faces:operator) ("decorator" . ,faces:attribute)))

;; Eglot's other modifiers, such as declaration and static, take a
;; keyword's or a function's face, which would recolour every token they
;; mark; VS Code's default rules colour only these.
(for-each (lambda (entry) (tables:set! semantic-token-modifiers (car entry) (cdr entry)))
  `(("readonly" . ,faces:constant) ("deprecated" . ,faces:diagnostic.deprecated)
    ("documentation" . ,faces:comment.documentation) ("defaultLibrary" . ,faces:function.builtin)))

(tables:set! request-handlers "workspace/configuration" %configuration-request)
(tables:set! request-handlers "workspace/applyEdit" %apply-edit-request)
(tables:set! request-handlers "workspace/workspaceFolders"
  (lambda (rpc params) (%workspace-folders (%conn-root (eq-hashtable-ref %by-rpc rpc #f)))))
(tables:set! request-handlers "window/showMessageRequest" %show-message-request)
(tables:set! request-handlers "window/showDocument" %show-document)
(tables:set! request-handlers "window/workDoneProgress/create" %nothing)
(tables:set! request-handlers "client/registerCapability" %nothing)
(tables:set! request-handlers "client/unregisterCapability" %nothing)
(for-each (lambda (method) (tables:set! request-handlers method %nothing))
          '("workspace/diagnostic/refresh" "workspace/inlineValue/refresh"))
(tables:set! request-handlers "workspace/foldingRange/refresh" %refresh-folds)
(tables:set! request-handlers "workspace/codeLens/refresh" (%asking-again %ask-lenses!))
(tables:set! request-handlers "workspace/inlayHint/refresh" (%asking-again (lambda (conn d) (%ask-drawn! %hints conn d))))
(tables:set! request-handlers "workspace/semanticTokens/refresh" (%asking-again (lambda (conn d) (%ask-drawn! %tokens conn d))))

(tables:set! notification-handlers "textDocument/publishDiagnostics"
  (lambda (rpc params) (%on-publish (eq-hashtable-ref %by-rpc rpc #f) params)))
(tables:set! notification-handlers "window/showMessage"
  (lambda (rpc params) (ask:message (%titled-message rpc params))))
(tables:set! notification-handlers "window/logMessage" (lambda (rpc params) (void)))
(tables:set! notification-handlers "$/progress" %progress)

(keys:bind! diagnostic-keymap "<mouse-2>" code-actions)
(keys:bind! code-lens-keymap "<mouse-1>" code-lens)
(keys:bind! code-lens-keymap "<mouse-2>" code-lens)
(keys:bind! code-lens-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! code-lens-keymap "<drag-mouse-1>" keys:ignore)
(keys:bind! code-lens-keymap "<drag-mouse-2>" keys:ignore)
(keys:bind! %status-keymap "<mouse-1>" %status-clicked)
(tables:set! web:stylesheets 'lsp "lsp/lsp.css")
(tables:set! completion:annotators item-category %item-annotator)
(tables:set! status-line:segments status (status-line:right 30))
(hooks:add! buffers:killed %killed)
(hooks:add! modes:major-mode-changed %mode-changed)
(hooks:add! views:drawn-ranges-changed %ensure-when-drawn)
(hooks:add! views:drawn-ranges-changed %ask-when-drawn)
(hooks:add! outline:sources outline-source -10)
;; After a language's own block source, which knows its blocks better, as
;; markdown's does.
(hooks:add! folding:block-sources block-source 10)
(hooks:add! managed outline:forget!)
(hooks:add! connected %forget-outlines)
(hooks:add! files:after-rename %renamed)
(hooks:add! files:before-save %will-save)
(hooks:add! files:after-save %did-save)
(hooks:add! commands:before-command %clear-highlights!)
(hooks:add! commands:after-command %after-command)
;; A connection's reader waits in the system for its server, and exit
;; waits for every thread to end.
(on-exit tcp-abort-all!)
(for-each (lambda (command) (tables:set! commands:command-modes command (list managed?)))
  (list rename format format-buffer find-declaration find-implementation find-type-definition organize-imports
        quickfix code-actions code-lens))
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list disconnect reconnect send-configuration show-events shutdown shutdown-all start))
