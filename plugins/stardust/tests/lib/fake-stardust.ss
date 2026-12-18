(define-values (libraries config record) (apply values (list-head (command-line-arguments) 3)))

(define run-arguments (list-tail (command-line-arguments) 3))

(library-directories (call-with-input-file libraries read))

(import (json-rpc framing) (json-rpc) (json) (net) (net tcp))

(define claiming (make-mutex))

(define (claim-record)
  (with-mutex claiming
    (let claim ([n 1])
      (let ([path (format "~a.~a" record n)])
        (guard (c [(i/o-file-already-exists-error? c) (claim (+ n 1))])
          (close-port (open-file-output-port path))
          path)))))

(define (settings)
  (append (if (and (pair? run-arguments) (file-exists? ".fake-run-settings")) (call-with-input-file ".fake-run-settings" read) '())
          (if (file-exists? config) (call-with-input-file config read) '())))

(define (setting key default)
  (let ([e (assq key (settings))]) (if e (cdr e) default)))

(define (ref object . keys)
  (let loop ([v object] [keys keys])
    (cond
      [(null? keys) v]
      [(and (list? v) (assoc (car keys) v)) => (lambda (p) (loop (cdr p) (cdr keys)))]
      [else #f])))

(define (string-prefix? prefix s)
  (and (<= (string-length prefix) (string-length s)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (substring-index part s)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length part)) (string-length s)) #f]
      [(string=? part (substring s i (+ i (string-length part)))) i]
      [else (loop (+ i 1))])))

(define (utf8-width c)
  (let ([n (char->integer c)]) (cond [(< n #x80) 1] [(< n #x800) 2] [(< n #x10000) 3] [else 4])))

;; Positions count UTF-8 bytes, the encoding the server chooses.
(define (index->position text index)
  (let loop ([i 0] [line 0] [character 0])
    (cond
      [(= i index) (list (cons "line" line) (cons "character" character))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ line 1) 0)]
      [else (loop (+ i 1) line (+ character (utf8-width (string-ref text i))))])))

(define (position->index text position)
  (let ([line (ref position "line")] [character (ref position "character")])
    (let loop ([i 0] [l 0] [c 0])
      (cond
        [(= i (string-length text)) i]
        [(and (= l line) (>= c character)) i]
        [(char=? (string-ref text i) #\newline) (if (= l line) i (loop (+ i 1) (+ l 1) 0))]
        [else (loop (+ i 1) l (if (= l line) (+ c (utf8-width (string-ref text i))) c))]))))

(define (forms text)
  (let loop ([i 0] [depth 0] [start #f] [acc '()])
    (if (= i (string-length text))
        (reverse acc)
        (let ([c (string-ref text i)])
          (cond
            [(char=? c #\;)
             (let skip ([j i]) (if (or (= j (string-length text)) (char=? (string-ref text j) #\newline)) (loop j depth start acc) (skip (+ j 1))))]
            [(char=? c #\')
             (let skip ([j (+ i 1)]) (if (or (= j (string-length text)) (char=? (string-ref text j) #\')) (loop (+ j 1) depth start acc) (skip (+ j 1))))]
            [(memv c '(#\( #\[ #\{)) (loop (+ i 1) (+ depth 1) (if (= depth 0) i start) acc)]
            [(memv c '(#\) #\] #\}))
             (if (= depth 1) (loop (+ i 1) 0 #f (cons (cons start (+ i 1)) acc)) (loop (+ i 1) (- depth 1) start acc))]
            [else (loop (+ i 1) depth start acc)])))))

(define (form-text text form) (substring text (car form) (cdr form)))

(define (value-of text form)
  (let ([found (assoc (form-text text form) (setting 'values '()))]) (if found (cdr found) "ok")))

(define (range-of text start end) (list (cons "start" (index->position text start)) (cons "end" (index->position text end))))

(define (namespace-path uri)
  (let ([at (substring-index "/namespaces/" uri)])
    (and at
         (let ([rest (substring uri (+ at 12) (string-length uri))])
           (if (and (> (string-length rest) 5) (string=? ".dust" (substring rest (- (string-length rest) 5) (string-length rest))))
               (substring rest 0 (- (string-length rest) 5))
               rest)))))

(define (frame-of message) (body->frame (json-rpc-message->bytevector message)))

(define-condition-type &refusal &error make-refusal refusal? (code refusal-code))

(define (refuse code message) (raise (condition (make-refusal code) (make-message-condition message))))

(define (serve in out)
  (define own-record (claim-record))
  (define documents (make-hashtable string-hash string=?))
  (define hints (make-hashtable string-hash string=?))
  (define subscriptions '())
  (define next-id 0)
  (define next-subscription 0)
  (define revision 157)
  (define client-capabilities '())
  (define held-initialize #f)
  (define (note! text)
    (call-with-port (open-file-output-port own-record (file-options no-fail no-truncate append)
                      (buffer-mode block) (native-transcoder))
      (lambda (p) (put-string p text) (newline p))))
  (define (send! message)
    (put-bytevector out (frame-of message))
    (flush-output-port out))
  (define (notify! method params) (send! (make-json-rpc-notification method params)))
  (define (show! type text) (notify! "window/showMessage" (list (cons "type" type) (cons "message" text))))
  (define (read-message)
    (let ([body (read-frame in)])
      (and (not (eof-object? body))
           (begin
             (note! (let-values ([(p get) (open-string-output-port)]) (write (bytevector->json body) p) (get)))
             (bytevector->json-rpc-message body)))))
  ;; The server's own requests wait for their answer, as the real one's
  ;; Save anyway question does, acting on what comes meanwhile.
  (define (ask! method params)
    (set! next-id (+ next-id 1))
    (let ([id (format "stardust-~a" next-id)])
      (send! (make-json-rpc-request id method params))
      (let loop ()
        (let ([m (read-message)])
          (cond
            [(not m) 'null]
            [(and (json-rpc-response? m) (equal? (json-rpc-response-id m) id)) (or (json-rpc-response-result m) 'null)]
            [else (act! m) (loop)])))))
  (define (text-of uri)
    (let ([doc (hashtable-ref documents uri #f)]) (if doc (car doc) "")))
  (define (version-of uri)
    (let ([doc (hashtable-ref documents uri #f)]) (and doc (cdr doc))))
  (define (check-document! argument)
    (let ([uri (ref argument "uri")])
      (unless (and (string? uri) (namespace-path uri))
        (refuse json-rpc-invalid-params-code "the document is outside the namespace directory"))
      (let ([version (ref argument "version")])
        (when (and version (not (equal? version (version-of uri))))
          (refuse -32803 "the document changed")))
      uri))
  (define (wants-comment? argument)
    (let ([comment (assoc "comment" argument)])
      (if comment
          (eq? (cdr comment) #t)
          (eq? (ref client-capabilities "workspace" "applyEdit") #t))))
  (define (refresh!) (ask! "workspace/inlayHint/refresh" 'null))
  (define (chosen-forms uri argument)
    (let* ([text (text-of uri)] [all (forms text)] [position (ref argument "position")] [range (ref argument "range")])
      (cond
        [range
         (let ([start (position->index text (ref range "start"))] [end (position->index text (ref range "end"))])
           (filter (lambda (f) (and (>= (car f) start) (<= (cdr f) end))) all))]
        [position
         (let* ([p (position->index text position)]
                [around (find (lambda (f) (and (<= (car f) p) (< p (cdr f)))) all)]
                [before (let ([ended (filter (lambda (f) (<= (cdr f) p)) all)]) (and (pair? ended) (list-ref ended (- (length ended) 1))))])
           (cond
             [(equal? (ref argument "form") "last") (if before (list before) (if around (list around) '()))]
             [around (list around)]
             [before (list before)]
             [else '()]))]
        [else all])))
  (define (evaluate! id uri argument chosen)
    (let* ([text (text-of uri)]
           [items (map (lambda (f) (list (cons "text" (value-of text f)) (cons "range" (range-of text (car f) (cdr f))))) chosen)])
      (send! (make-json-rpc-response id (list (cons "values" (list->vector items)))))
      (for-each (lambda (f)
                  (hashtable-update! hints uri
                    (lambda (old)
                      (cons (list (cons "position" (index->position text (cdr f))) (cons "label" (string-append "⇒ " (value-of text f)))
                                  (cons "paddingLeft" #t))
                            old))
                    '()))
                chosen)
      (notify! "stardust/evaluationResult"
        (list (cons "uri" uri) (cons "version" (version-of uri)) (cons "values" (list->vector items))))
      (when (pair? chosen)
        (show! 3 (string-append "=> " (value-of text (list-ref chosen (- (length chosen) 1))))))
      (when (and (pair? chosen) (wants-comment? argument))
        (ask! "workspace/applyEdit"
          (list (cons "label" "Evaluation results")
                (cons "edit"
                  (list (cons "changes"
                          (list (cons uri (list->vector
                                            (map (lambda (f)
                                                   (list (cons "range" (range-of text (cdr f) (cdr f)))
                                                         (cons "newText" (string-append "\n; => " (value-of text f)))))
                                                 chosen))))))))))
      (refresh!)))
  (define (save! id uri)
    (let ([path (namespace-path uri)])
      (if (setting 'conflict #f)
          (let ([answer (ask! "window/showMessageRequest"
                          (list (cons "type" 2) (cons "message" (format "Another client saved ~a first (revision 225)." path))
                                (cons "actions" (vector (list (cons "title" "Save anyway")) (list (cons "title" "Reload from database"))))))])
            (send! (make-json-rpc-response id
                     (list (cons "error" "another client saved the namespace first") (cons "category" "conflict")
                           (cons "path" path) (cons "expected" 158) (cons "actual" 225))))
            (cond
              [(equal? (ref answer "title") "Save anyway") (show! 3 (format "Saved ~a at revision 292" path))]
              [(equal? (ref answer "title") "Reload from database")
               (let* ([text (text-of uri)]
                      [edit (list (cons "range" (range-of text 0 (string-length text))) (cons "newText" (setting 'database-text "")))])
                 (ask! "workspace/applyEdit"
                   (list (cons "label" "Reload from database")
                         (cons "edit" (list (cons "changes" (list (cons uri (vector edit)))))))))]
              [else (void)]))
          (begin
            (set! revision (+ revision 1))
            (send! (make-json-rpc-response id
                     (list (cons "tx" revision)
                           (cons "namespaces" (vector (list (cons "path" path) (cons "revision" revision) (cons "deleted" #f)))))))
            (show! 3 (format "Saved ~a at revision ~a" path revision))))))
  (define (event! subscription rows tx result)
    (let ([s (assoc subscription subscriptions)])
      (when s
        (let ([n (cadr s)])
          (set-car! (cdr s) (+ n 1))
          (notify! "stardust/queryEvent"
            (list (cons "subscription" subscription) (cons "uri" (caddr s)) (cons "event" n) (cons "tx" tx)
                  (cons "rows" rows) (cons "result" result)))))))
  (define (end! subscription with-uri?)
    (let ([s (assoc subscription subscriptions)])
      (when s
        (set! subscriptions (remq s subscriptions))
        (notify! "stardust/queryEvent"
          (append (list (cons "subscription" subscription)) (if with-uri? (list (cons "uri" (caddr s))) '()) (list (cons "done" #t)))))))
  (define (subscribe! id uri argument)
    (set! next-subscription (+ next-subscription 1))
    (let ([subscription (format "q~a" next-subscription)])
      (set! subscriptions (cons (list subscription 0 uri) subscriptions))
      (when (setting 'event-first #f)
        (event! subscription (setting 'rows 3) 426 (setting 'result "[{e #link 81\n  t 'from-eval'}]")))
      (send! (make-json-rpc-response id (list (cons "subscription" subscription))))
      (show! 3 (string-append "Subscribed " subscription))
      (when (and (not (equal? (assoc "comment" argument) '("comment" . #f)))
                 (eq? (ref client-capabilities "workspace" "workspaceEdit" "documentChanges") #t))
        (let* ([text (text-of uri)] [end (cdr (car (chosen-forms uri argument)))]
               [edit (list (cons "range" (range-of text end end)) (cons "newText" "\n   ; live => []"))]
               [document (list (cons "uri" uri) (cons "version" (version-of uri)))])
          (ask! "workspace/applyEdit"
            (list (cons "label" "Live query result")
                  (cons "edit" (list (cons "documentChanges" (vector (list (cons "textDocument" document) (cons "edits" (vector edit)))))))))))
      (unless (setting 'event-first #f)
        (event! subscription (setting 'rows 3) 426 (setting 'result "[{e #link 81\n  t 'from-eval'}]")))
      (refresh!)))
  (define (execute! id params)
    (let* ([command (ref params "command")] [arguments (ref params "arguments")]
           [argument (if (and (vector? arguments) (> (vector-length arguments) 0)) (vector-ref arguments 0) '())])
      (guard (c [(refusal? c) (send! (make-json-rpc-error-response id (make-json-rpc-error (refusal-code c) (condition-message c))))])
        (cond
          [(string=? command "stardust.forms.evaluate")
           (let ([uri (check-document! argument)]) (evaluate! id uri argument (chosen-forms uri argument)))]
          [(string=? command "stardust.forms.evaluateAll")
           (let ([uri (check-document! argument)]) (evaluate! id uri argument (forms (text-of uri))))]
          [(string=? command "stardust.namespaces.load")
           (let* ([uri (check-document! argument)] [path (namespace-path uri)]
                  [alias (or (ref argument "alias") (let ([parts (reverse (string-split path))]) (car parts)))])
             (send! (make-json-rpc-response id
                      (list (cons "path" path) (cons "alias" alias) (cons "revision" 'null) (cons "exports" (vector)))))
             (show! 3 (string-append "Loaded " alias)))]
          [(string=? command "stardust.namespaces.save") (save! id (check-document! argument))]
          [(string=? command "stardust.sessions.reset")
           (hashtable-clear! hints)
           (send! (make-json-rpc-response id '()))
           (show! 3 "The session is reset")
           (refresh!)]
          [(string=? command "stardust.queries.subscribe") (subscribe! id (check-document! argument) argument)]
          [(string=? command "stardust.queries.unsubscribe")
           (let ([subscription (ref argument "subscription")])
             (send! (make-json-rpc-response id '()))
             (when (assoc subscription subscriptions)
               (show! 3 (string-append "Unsubscribed " subscription))
               (end! subscription #t)
               (refresh!)))]
          [else (refuse json-rpc-method-not-found-code (string-append "unknown command: " command))]))))
  (define (lenses uri)
    (if (not (namespace-path uri))
        (vector)
        (let* ([text (text-of uri)] [version (version-of uri)] [all (forms text)])
          (define (lens f title command argument)
            (list (cons "range" (range-of text (car f) (cdr f)))
                  (cons "command" (list (cons "title" title) (cons "command" command) (cons "arguments" (vector argument))))))
          (define (at f) (list (cons "uri" uri) (cons "version" version) (cons "position" (index->position text (car f)))))
          (list->vector
            (apply append
              (map (lambda (f)
                     (let ([t (form-text text f)])
                       (append
                         (list (lens f "Evaluate" "stardust.forms.evaluate" (at f)))
                         (if (string-prefix? "(defquery" t) (list (lens f "Subscribe" "stardust.queries.subscribe" (at f))) '())
                         (if (string-prefix? "(defreactor" t) (list (lens f "reactor · 0 runs · 0 changes · 0 failures" "" (at f))) '()))))
                   all))))))
  (define (actions uri range only)
    (let* ([position (ref range "start")]
           [all (list (list "Evaluate top-level form" "source.stardust.evaluate" "stardust.forms.evaluate"
                            (list (cons "uri" uri) (cons "position" position)))
                      (list "Evaluate All" "source.stardust.evaluateAll" "stardust.forms.evaluateAll" (list (cons "uri" uri)))
                      (list "Evaluate into a comment" "source.stardust.comment" "stardust.forms.evaluate"
                            (list (cons "uri" uri) (cons "position" position) (cons "comment" #t)))
                      (list "Subscribe to query" "source.stardust.subscribe" "stardust.queries.subscribe"
                            (list (cons "uri" uri) (cons "position" position))))])
      (list->vector
        (map (lambda (a)
               (list (cons "title" (car a)) (cons "kind" (cadr a))
                     (cons "command" (list (cons "title" (car a)) (cons "command" (caddr a)) (cons "arguments" (vector (cadddr a)))))))
             (filter (lambda (a) (or (not only) (exists (lambda (k) (string-prefix? k (cadr a))) (vector->list only)))) all)))))
  (define (answer! id method params)
    (cond
      [(and (string=? method "initialize") (setting 'held-initialize #f) (not held-initialize))
       (set! held-initialize (cons id params))]
      [(string=? method "initialize")
       (set! client-capabilities (ref params "capabilities"))
       (send! (make-json-rpc-response id
                (list (cons "capabilities"
                        (list (cons "positionEncoding" "utf-8")
                              (cons "textDocumentSync" (list (cons "openClose" #t) (cons "change" 1) (cons "save" (list (cons "includeText" #f)))))
                              (cons "executeCommandProvider"
                                (list (cons "commands" (vector "stardust.namespaces.save" "stardust.forms.evaluate" "stardust.forms.evaluateAll"
                                                               "stardust.namespaces.load" "stardust.sessions.reset" "stardust.queries.subscribe"
                                                               "stardust.queries.unsubscribe"))))
                              (cons "inlayHintProvider" #t)
                              (cons "codeActionProvider" (list (cons "codeActionKinds" (vector "quickfix" "source"))))
                              (cons "codeLensProvider" (list (cons "resolveProvider" #f)))))
                      (cons "serverInfo" (list (cons "name" "stardust"))))))]
      [(string=? method "workspace/executeCommand") (execute! id params)]
      [(string=? method "textDocument/codeAction")
       (send! (make-json-rpc-response id
                (actions (ref params "textDocument" "uri") (ref params "range") (ref params "context" "only"))))]
      [(string=? method "textDocument/codeLens") (send! (make-json-rpc-response id (lenses (ref params "textDocument" "uri"))))]
      [(string=? method "textDocument/inlayHint")
       (send! (make-json-rpc-response id (list->vector (reverse (hashtable-ref hints (ref params "textDocument" "uri") '())))))]
      [else (send! (make-json-rpc-response id 'null))]))
  (define (act! m)
    (cond
      [(json-rpc-request? m) (answer! (json-rpc-request-id m) (json-rpc-request-method m) (json-rpc-request-params m))]
      [(json-rpc-notification? m)
       (let ([method (json-rpc-notification-method m)] [params (json-rpc-notification-params m)])
         (cond
           [(string=? method "exit") (raise 'exit)]
           [(string=? method "textDocument/didOpen")
            (hashtable-set! documents (ref params "textDocument" "uri")
              (cons (ref params "textDocument" "text") (ref params "textDocument" "version")))]
           [(string=? method "textDocument/didChange")
            (let ([changes (ref params "contentChanges")] [uri (ref params "textDocument" "uri")])
              (hashtable-set! documents uri
                (cons (ref (vector-ref changes (- (vector-length changes) 1)) "text") (ref params "textDocument" "version")))
              (hashtable-delete! hints uri))]
           [(string=? method "textDocument/didClose")
            (let ([uri (ref params "textDocument" "uri")])
              (hashtable-delete! documents uri)
              (for-each (lambda (s) (when (equal? (caddr s) uri) (end! (car s) #f))) subscriptions))]
           [(string=? method "fake/release")
            (when (pair? held-initialize) (answer! (car held-initialize) "initialize" (cdr held-initialize)))]
           [(string=? method "fake/event")
            (event! (ref params "subscription") (ref params "rows") (ref params "tx") (ref params "result"))]
           [else (void)]))]
      [else (void)]))
  (guard (c [(eq? c 'exit) (void)])
    (let loop ()
      (let ([m (read-message)])
        (when m (act! m) (loop)))))
  (note! "((\"method\" . \"fake/ended\"))"))

(define (string-split path)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length path)) (reverse (cons (substring path start i) acc))]
      [(char=? (string-ref path i) #\/) (loop (+ i 1) (+ i 1) (cons (substring path start i) acc))]
      [else (loop (+ i 1) start acc)])))

(define (serve-socket s)
  (let ([in (socket-input-port s)] [out (socket-output-port s)])
    (guard (c [(i/o-error? c) (void)])
      (serve in out))
    (guard (c [(i/o-error? c) (clear-output-port out)]) (close-port out))
    (close-port in)
    (socket-close! s)))

(define (say! text)
  (put-string (current-output-port) text)
  (newline (current-output-port))
  (flush-output-port (current-output-port)))

(define (accept-all listener)
  (fork-thread
    (lambda ()
      (let loop ()
        (let ([s (socket-accept listener)])
          (fork-thread (lambda () (serve-socket s)))
          (loop))))))

(define getpid (begin (load-shared-object #f) (foreign-procedure "getpid" () int)))

;; What stardust run did is kept beside the project it runs in, one datum
;; a line, so a test reads it after this program has ended.
(define (note-run! datum)
  (call-with-port (open-file-output-port ".fake-run" (file-options no-fail no-truncate append) (buffer-mode block) (native-transcoder))
    (lambda (p) (write datum p) (newline p))))

(define (complain! text)
  (put-string (current-error-port) text)
  (newline (current-error-port))
  (flush-output-port (current-error-port)))

;; Stardust ignores SIGHUP when http is selected, and a test of the
;; polite stop needs the same.
(define (run-server)
  (note-run! (list 'started (getpid) run-arguments))
  (for-each
    (lambda (signal name)
      (register-signal-handler signal
        (lambda (n)
          (note-run! (list 'signal name))
          (unless (setting (string->symbol (string-append "ignore-" (symbol->string name))) #f)
            (note-run! '(ended))
            (exit (if (eq? name 'hup) 129 0))))))
    '(1 2 15) '(hup int term))
  (cond
    [(setting 'locked #f)
     (complain! "stardust: unable to open database: database file is locked")
     (exit 1)]
    [(setting 'no-port #f) (complain! "stardust: opening the database")]
    [(and (not (member "--config" run-arguments)) (not (file-exists? "config.dust")))
     (with-output-to-file "config.dust" (lambda () (display "{}\n")))
     (serve-run)]
    [else (serve-run)])
  (run-rest))

(define (serve-run)
  (let ([listener (tcp-listen "127.0.0.1" 0)])
    (let-values ([(address port) (tcp-socket-address listener)])
      (complain! (format "stardust: warning: plugin lsp listens on ~a:~a without authentication; a peer that connects can evaluate code and write the database"
                         (setting 'printed-host "127.0.0.1") port))
      (say! "stardust: plugin http listens on http://127.0.0.1:8080/")
      (accept-all listener))))

(define (run-rest)
  (let ([flood (setting 'flood #f)])
    (when flood
      (sleep (make-time 'time-duration 0 (car flood)))
      (let loop ([i 1])
        (when (<= i (cdr flood))
          (put-string (current-output-port) (format "line ~a\n" i))
          (loop (+ i 1))))
      (flush-output-port (current-output-port))
      (note-run! '(flooded))))
  (let wait ()
    (sleep (make-time 'time-duration 20000000 0))
    (wait)))

;; The test that started this server ends it by closing its standard
;; input, as its Tuna's exit does too.
(define (serve-test)
  (let ([listener (tcp-listen "127.0.0.1" 0)])
    (let-values ([(address port) (tcp-socket-address listener)])
      (say! (number->string port))
      (accept-all listener)
      (get-u8 (standard-input-port))
      (exit 0))))

(if (and (pair? run-arguments) (string=? (car run-arguments) "run"))
    (run-server)
    (serve-test))
