#!tuna
(plugin stardust)
(import (lsp) (dust) (projects) (files) (buffers) (document) (views) (layout) (modes) (commands) (keys) (ask) (ui)
        (hooks) (options) (tables) (runs) (processes) (timers) (status-line) (ending) (plugins) (icons) (mode-icons))

(icons:define-set logo (for files) (folder "stardust/icons"))

(define %self (current-owner))

(define (%port-file-name? name)
  (and (string? name) (fx> (string-length name) 0) (not (memv #\/ (string->list name)))
       (not (member name '("." "..")))))

(define (%split s c)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) c) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [else (loop (fx+ i 1) start acc)])))

(define (%trim s)
  (let* ([n (string-length s)]
         [start (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
         [end (let loop ([i n]) (if (and (fx> i start) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
    (substring s start end)))

(options:define-option port-files '(".stardust-lsp-port")
  (lambda (v) (and (list? v) (for-all %port-file-name? v)))
  "Names of files in a project's root folder, tried in order, whose content is the port its Stardust listens on.")

(options:define-option program '("stardust")
  (lambda (v) (and (list? v) (pair? v) (for-all (lambda (s) (and (string? s) (fx> (string-length s) 0))) v)))
  "The program stardust:jack-in runs, with any arguments it takes first; run and the configuration follow them.")

(options:define-option jack-in-timeout 15 (lambda (v) (and (real? v) (> v 0) (< v +inf.0)))
  "Seconds stardust:jack-in waits for a server it started to say its port before stopping it.")

(options:define-option jack-in-without-config 'ask (lambda (v) (and (memq v '(ask refuse start)) #t))
  "What stardust:jack-in does for a file with no config.dust above it, where stardust run may write config.dust, namespaces/, sdks/, .agents/ and stardust.db into the file's folder: ask, refuse or start.")

(options:define-option stop-servers-on-quit? #f boolean?
  "Whether C-x C-c stops the servers stardust:jack-in started, with SIGTERM; a restart or a crash of Tuna keeps them either way. They stop once the earlier questions are answered, before ending:confirm-exit?'s, so a no to that one leaves Tuna running without them.")

(options:define-option comment-values? #f boolean?
  "Whether an evaluation has the server write each value after its form as a comment, rather than show it as a hint; C-u does the other.")

(define (%with-slash folder)
  (if (char=? (string-ref folder (fx- (string-length folder) 1)) #\/) folder (string-append folder "/")))

(define (%folder path)
  (let loop ([i (fx- (string-length path) 1)])
    (if (char=? (string-ref path i) #\/) (substring path 0 (fx+ i 1)) (loop (fx- i 1)))))

;; An endpoint is kept only for the session: after a restart only a
;; server Tuna started is found again, by the port its kept output names.
(define %endpoints (make-hashtable string-hash string=?))

(define (%contact-for root)
  (or (and root (hashtable-ref %endpoints root #f))
      (error 'stardust:server "No endpoint is chosen for this project; stardust:connect chooses one" root)))

(lsp:define-server server %contact-for (root '("config.dust")))

(define (%project-root path) (projects:find-marked (%folder path) '("config.dust")))

(define (%visited-path who b)
  (or (and b (files:path b)) (error who "The buffer visits no file")))

(define (%root who b)
  (let ([path (%visited-path who b)])
    (or (%project-root path) (error who (string-append "No config.dust above " path)))))

(define (%connection root)
  (find (lambda (c) (and (eq? (lsp:connection-server c) server) (equal? (lsp:connection-root c) root)))
        (lsp:connections)))

(define %roots (make-weak-eq-hashtable))

(define (%keep-root! b path root) (eq-hashtable-set! %roots b (cons path root)))

(define (%dust-buffers root)
  (let* ([all (filter (lambda (b) (and (files:path b) (modes:derived? (modes:major-mode b) dust:mode))) (buffers:all))]
         [paths (map files:path all)])
    (fold-right
      (lambda (b path found rest)
        (%keep-root! b path found)
        (if (and (equal? found root) (buffers:live? b)) (cons b rest) rest))
      '() all paths (projects:find-marked (map %folder paths) '("config.dust")))))

(define (%port-number text)
  (and (fx<= 1 (string-length text) 5) (for-all (lambda (c) (char<=? #\0 c #\9)) (string->list text))
       (let ([n (string->number text 10)]) (and (<= 1 n 65535) n))))

;; A port file is read only from the project's own folder, and a link
;; there is not followed, so a file outside it never names where the
;; buffers' text is sent. One that cannot be read only loses the default,
;; so the user can still type an endpoint.
(define (%port-file-port root)
  (exists (lambda (name)
            (let ([path (string-append root name)])
              (and (file-regular? path #f)
                   (let ([text (guard (e [(i/o-error? e) #f]) (call-with-input-file path get-string-all))])
                     (and (string? text) (%port-number (%trim text)))))))
          (port-files)))

(define (%parse-endpoint text)
  (define (fail) (error 'stardust:connect (string-append "Not an address: " text)))
  (define (contact host port-text)
    (let ([port (%port-number port-text)])
      (unless (and port (fx> (string-length host) 0)) (fail))
      (lsp:make-tcp-contact host port)))
  (let* ([s (%trim text)] [n (string-length s)])
    (cond
      [(%port-number s) (contact "127.0.0.1" s)]
      [(and (fx> n 0) (char=? (string-ref s 0) #\[))
       (let ([close (let loop ([i 1]) (cond [(fx= i n) #f] [(char=? (string-ref s i) #\]) i] [else (loop (fx+ i 1))]))])
         (unless (and close (fx< (fx+ close 1) n) (char=? (string-ref s (fx+ close 1)) #\:)) (fail))
         (contact (substring s 1 close) (substring s (fx+ close 2) n)))]
      [else
       (let ([parts (%split s #\:)])
         (unless (fx= (length parts) 2) (fail))
         (contact (car parts) (cadr parts)))])))

(define (%loopback? host) (and (member host '("127.0.0.1" "::1" "localhost")) #t))

(define (%ask-endpoint root)
  (let* ([own (%going-own root)]
         [default (cond
                    [(hashtable-ref %endpoints root #f) => lsp:tcp-contact->string]
                    [(and own (%own-contact own)) (lsp:tcp-contact->string (%own-contact own))]
                    [(%port-file-port root) => (lambda (port) (format "127.0.0.1:~a" port))]
                    [else "127.0.0.1:1980"])]
         [answer (ask:line (format "Stardust for ~a at (default ~a): " root default) default)])
    (%parse-endpoint (if (string=? (%trim answer) "") default answer))))

(define (%connect-arguments)
  (let ([b (buffers:current)])
    (values b (%ask-endpoint (%root 'stardust:connect b)))))

(commands:define-command (connect [(b contact) (%connect-arguments)])
  "Serves the DUST buffers of B's project, the folder holding config.dust, from the Stardust listening at CONTACT, asking first when CONTACT is another machine or the project is connected elsewhere."
  (unless (lsp:tcp-contact? contact)
    (assertion-violation 'stardust:connect "not a TCP contact" contact))
  (%connect! (%root 'stardust:connect b) contact))

(define (%connect! root contact)
  (let ([host (lsp:tcp-contact-host contact)])
    (when (or (%loopback? host)
              (ask:yes-or-no? (format "~a is another machine; the connection is not encrypted or authenticated. Connect? " host)))
      (let ([running (%connection root)])
        (when (cond
                [(not running) #t]
                [(equal? (lsp:tcp-contact->string (lsp:connection-contact running)) (lsp:tcp-contact->string contact)) #t]
                [(ask:yes-or-no? (format "Disconnect ~a from ~a first? " root (lsp:connection-title running)))
                 (lsp:disconnect running)
                 #t]
                [else #f])
          (let ([buffers (%dust-buffers root)])
            (hashtable-set! %endpoints root contact)
            (%attach-all! root buffers)))))))

(define (%attach-all! root buffers) (for-each (lambda (b) (lsp:attach! b server root)) buffers))

(define (%say-connected c)
  (when (eq? (lsp:connection-server c) server)
    (let ([own (%own-serving c)])
      (ask:message (format "Stardust at ~a serves ~a~a" (lsp:tcp-contact->string (lsp:connection-contact c)) (lsp:connection-root c)
                           (if (and own (%temporary? (%own-buffer own))) " on a temporary database" ""))))))

;; Opening a file sends its text to no server the user has not chosen in
;; this session, other than one Tuna started for its project, whose port
;; came from that server's own output while it runs, so no other program
;; can hold it.
(define (%join-connection)
  (let* ([b (buffers:current)] [path (and b (files:path b))])
    (when path
      (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%join! b path))))))))

(define (%join! b path)
  (let ([root (%project-root path)])
    (%keep-root! b path root)
    (when (and (buffers:live? b) (files:path b) (modes:derived? (modes:major-mode b) dust:mode))
      (cond
        [(not (equal? path (files:path b))) (%join! b (files:path b))]
        [(not root) (void)]
        [(%connection root) (lsp:attach! b server root)]
        [(%joinable-own root)
         => (lambda (own)
              (hashtable-set! %endpoints root (%own-contact own))
              (lsp:attach! b server root))]))))

(define (%connection-of who b)
  (or (and b (find (lambda (c) (eq? (lsp:connection-server c) server)) (lsp:buffer-connections b)))
      (error who "Not connected to Stardust; C-c M-c connects")))

(commands:define-command (disconnect [c (%connection-of 'stardust:disconnect (buffers:current))])
  "Closes connection C to Stardust, releasing its project's buffers; the server keeps running, unless Tuna started it and C-u is given or its database is temporary, when it stops too."
  (let ([own (%own-serving c)])
    (cond
      [(and own (or (commands:prefix-argument) (%temporary? (%own-buffer own)))) (%stop! own)]
      [else
       (when own (%own-left?-set! own #t))
       (lsp:disconnect c)])))

(define (%ref v key) (let ([p (and (list? v) (assoc key v))]) (and p (cdr p))))

;; An evaluation or a load runs as long as the user lets it; C-g cancels
;; it. A server that does not serve the project refuses every file as
;; outside its namespace folder, which names neither the endpoint nor the
;; project, and the endpoint is often another project's server.
(define (%run who c command argument)
  (guard (e [(and (message-condition? e) (not (cancelled? e))
                  (%contains? (condition-message e) "outside the namespace directory"))
             (error who
                    (format "The Stardust at ~a does not serve ~a; C-c M-c connects to another"
                            (lsp:tcp-contact->string (lsp:connection-contact c)) (files:abbreviated-path (lsp:connection-root c))))])
    (lsp:request c "workspace/executeCommand" `(("command" . ,command) ("arguments" . ,(vector argument))) #f)))

(define (%contains? s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (string-length s))
           (or (string=? part (substring s i (fx+ i n))) (loop (fx+ i 1)))))))

(define (%comment?) (if (commands:prefix-argument) (not (comment-values?)) (comment-values?)))

(define (%uri b) (lsp:path->uri (files:path b)))

(define (%point-position c b p) (%ref (lsp:range c b p p) "start"))

(define (%evaluate who command place)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [c (%connection-of who b)])
    (%run who c command `(("uri" . ,(%uri b)) ,@(place c b view) ("comment" . ,(%comment?))))
    (void)))

(commands:define-command (evaluate-last-form)
  "Evaluates the form before point in the connection's session, from the buffer's unsaved text; each value shows as a hint, or with stardust:comment-values? the server writes it after its form as a comment, and C-u does the other."
  (%evaluate 'stardust:evaluate-last-form "stardust.forms.evaluate"
    (lambda (c b view) `(("position" . ,(%point-position c b (views:point view))) ("form" . "last")))))

(commands:define-command (evaluate-top-level-form)
  "Evaluates the top-level form around or before point in the connection's session, from the buffer's unsaved text; each value shows as a hint, or with stardust:comment-values? the server writes it after its form as a comment, and C-u does the other."
  (%evaluate 'stardust:evaluate-top-level-form "stardust.forms.evaluate"
    (lambda (c b view) `(("position" . ,(%point-position c b (views:point view))) ("form" . "outermost")))))

(commands:define-command (evaluate-region)
  "Evaluates the forms in the region in the connection's session, from the buffer's unsaved text; each value shows as a hint, or with stardust:comment-values? the server writes it after its form as a comment, and C-u does the other."
  (%evaluate 'stardust:evaluate-region "stardust.forms.evaluate"
    (lambda (c b view)
      (let ([p (views:point view)] [m (views:mark view)])
        (unless m (error 'stardust:evaluate-region "The mark is not set now, so there is no region"))
        `(("range" . ,(lsp:range c b (min p m) (max p m))))))))

;; Evaluate All loads the buffer's definitions before its calls; the
;; command given the buffer alone evaluates each form without the names
;; the others define.
(commands:define-command (evaluate-buffer)
  "Evaluates every form of the buffer's unsaved text in the connection's session; each value shows as a hint, or with stardust:comment-values? the server writes it after its form as a comment, and C-u does the other."
  (%evaluate 'stardust:evaluate-buffer "stardust.forms.evaluateAll" (lambda (c b view) '())))

(define (%buffer-command who command)
  (let* ([b (buffers:current)] [c (%connection-of who b)])
    (%run who c command `(("uri" . ,(%uri b))))))

(commands:define-command (load-namespace)
  "Loads the buffer's unsaved text as its namespace into the connection's session, which only this connection sees."
  (let ([result (%buffer-command 'stardust:load-namespace "stardust.namespaces.load")])
    (ask:message (format "Loaded ~a as ~a in this connection only; not published" (%ref result "path") (%ref result "alias")))))

;; After a conflict the server has asked the user whether to save anyway
;; or reload, and its own message tells what happened.
(commands:define-command (publish)
  "Saves the buffer's text, unsaved edits included, as its namespace's next revision in the database, which every client sees; Stardust then rewrites the file in its canonical form."
  (let ([result (%buffer-command 'stardust:publish "stardust.namespaces.save")])
    (cond
      [(equal? (%ref result "category") "conflict") (void)]
      [(string? (%ref result "error")) (error 'stardust:publish (%ref result "error"))]
      [else
       (for-each (lambda (n) (ask:message (format "Published ~a at revision ~a for every client" (%ref n "path") (%ref n "revision"))))
                 (let ([ns (%ref result "namespaces")]) (if (vector? ns) (vector->list ns) '())))])))

(commands:define-command (reset-session)
  "Clears the connection's session of what evaluating and loading put there."
  (%buffer-command 'stardust:reset-session "stardust.sessions.reset")
  (void))

;; Without comment false the server writes every value into the file as
;; a comment, and a live query's rows at every change. C-u turns
;; stardust:comment-values? over only on a lens, where it means nothing
;; else; a code action's C-u asks for its kind, and the server offers a
;; comment action of its own.
(define (%with-comment argument)
  (if (and (list? argument) (for-all pair? argument) (not (assoc "comment" argument)))
      (append argument (list (cons "comment" (if (eq? (commands:this-command) lsp:code-lens) (%comment?) (comment-values?)))))
      argument))

(define (%evaluate-entry command)
  (lambda (c arguments)
    (%run 'stardust c command (%with-comment (if (fx> (vector-length arguments) 0) (vector-ref arguments 0) '())))))


(define-record-type (%live %make-live %live?)
  (sealed #t)
  (fields connection subscription buffer (mutable tx) (mutable ended?)))

(define %lives '())

;; An event may come before the answer that names its subscription.
(define-record-type (%held %make-held %held?)
  (sealed #t)
  (fields connection subscription params))

(define %unclaimed '())

(define (%held-for? held c id) (and (eq? (%held-connection held) c) (equal? (%held-subscription held) id)))

(tables:define-table live-keymap "Keys in a live query's buffer.")

(hooks:define-hook live-mode-hook "Called in each buffer that turns on stardust:live-mode.")

(modes:define-major-mode live-mode
  (parent modes:special)
  (lighter "Stardust live")
  (keymap live-keymap)
  (hook live-mode-hook))

(commands:define-command (unsubscribe [b (views:buffer (views:command-view 'stardust:unsubscribe))])
  "Ends the live query buffer B shows."
  (let ([live (find (lambda (l) (eq? (%live-buffer l) b)) %lives)])
    (unless live (error 'stardust:unsubscribe "The buffer shows no live query"))
    (when (%live-ended? live) (error 'stardust:unsubscribe "The live query has ended"))
    (%run 'stardust:unsubscribe (%live-connection live) "stardust.queries.unsubscribe" `(("subscription" . ,(%live-subscription live))))
    (void)))

(ui:define-button %stop-button unsubscribe)

(define (%live-result-text b)
  (let ([text (document:text (buffers:document b))])
    (let loop ([i 0] [newlines 0])
      (cond
        [(fx= i (string-length text)) ""]
        [(char=? (string-ref text i) #\newline)
         (if (fx= newlines 1) (substring text (fx+ i 1) (string-length text)) (loop (fx+ i 1) (fx+ newlines 1)))]
        [else (loop (fx+ i 1) newlines)]))))

(define (%draw-live! live state rows-or-keep)
  (let ([b (%live-buffer live)])
    (when (buffers:live? b)
      (let ([result (or rows-or-keep (%live-result-text b))])
        (buffers:with-read-only-inhibited b
          (buffers:reconcile! b (document:enclosing (buffers:document b) 1)
            (list state "\n"
                  (%stop-button (list (cons 'key (if (%live-ended? live) "stopped" "stop")) (cons 'disabled (%live-ended? live))) "Stop")
                  "\n" result)))))))

(define (%result-text params)
  (let ([text (%ref params "result")])
    (cond
      [(not (string? text)) ""]
      [(and (fx> (string-length text) 0) (char=? (string-ref text (fx- (string-length text) 1)) #\newline)) text]
      [else (string-append text "\n")])))

(define (%event! live params)
  (cond
    [(eq? (%ref params "done") #t)
     (%live-ended?-set! live #t)
     (%draw-live! live
       (let ([failure (%ref params "error")])
         (cond
           [(string? failure) (string-append "ended: " failure)]
           [(%live-tx live) (format "ended · tx ~a" (%live-tx live))]
           [else "ended"]))
       #f)]
    [else
     (%live-tx-set! live (%ref params "tx"))
     (%draw-live! live
       (format "live · ~a ~a · tx ~a" (%ref params "rows") (if (eqv? (%ref params "rows") 1) "row" "rows") (%ref params "tx"))
       (%result-text params))]))

(define (%on-query-event c params)
  (let* ([id (%ref params "subscription")]
         [live (find (lambda (l) (and (eq? (%live-connection l) c) (equal? (%live-subscription l) id) (not (%live-ended? l)))) %lives)])
    (if live
        (%event! live params)
        (set! %unclaimed (cons (%make-held c id params) (remp (lambda (h) (%held-for? h c id)) %unclaimed))))))

(define (%open-live! c id name)
  (let* ([b (buffers:make (buffers:free-name (format "*stardust live: ~a*" name)) "")]
         [live (%make-live c id b #f #f)]
         [early (find (lambda (h) (%held-for? h c id)) %unclaimed)])
    (buffers:set-silent! b #t)
    (modes:set-major-mode live-mode b)
    (set! %lives (cons live %lives))
    (%draw-live! live "live · waiting for the first rows" "")
    (buffers:set-read-only! b #t)
    (when early
      (set! %unclaimed (remq early %unclaimed))
      (%event! live (%held-params early)))
    (layout:display-buffer b)
    b))

(define (%line-text doc line)
  (let* ([start (document:line-start doc line)]
         [end (let loop ([p start]) (if (or (fx>= p (document:length doc)) (eqv? (document:token doc p) #\newline)) p (loop (fx+ p 1))))])
    (document:text doc start end)))

;; A defquery's name names its live buffer; the server's answer names
;; only the subscription.
(define (%query-name b line)
  (let ([doc (buffers:document b)])
    (let loop ([line line])
      (and (fx>= line 1)
           (let ([text (%line-text doc line)])
             (if (and (fx> (string-length text) 0) (char=? (string-ref text 0) #\())
                 (let ([words (filter (lambda (w) (fx> (string-length w) 0)) (%split (substring text 1 (string-length text)) #\space))])
                   (and (pair? words) (pair? (cdr words)) (string=? (car words) "defquery")
                        (let ([name (cadr words)])
                          (let cut ([i 0])
                            (cond
                              [(fx= i (string-length name)) name]
                              [(memv (string-ref name i) '(#\[ #\( #\{ #\])) (substring name 0 i)]
                              [else (cut (fx+ i 1))])))))
                 (loop (fx- line 1))))))))

(define (%subscribe! c b line argument)
  (let* ([result (%run 'stardust:subscribe c "stardust.queries.subscribe" argument)] [id (%ref result "subscription")])
    (when (string? id)
      (%open-live! c id (or (and b (%query-name b line)) id)))))

(define (%file-uri? v) (and (string? v) (fx>= (string-length v) 7) (string=? (substring v 0 7) "file://")))

;; A code action's position carries no version, so it may name a line
;; the buffer no longer has; the subscription is made before its buffer
;; opens, so a failed name lookup would leave it running with no Stop.
(define (%subscribe-entry c arguments)
  (let* ([argument (%with-comment (if (fx> (vector-length arguments) 0) (vector-ref arguments 0) '()))]
         [uri (%ref argument "uri")]
         [b (and (%file-uri? uri) (files:buffer-visiting (lsp:uri->path uri)))]
         [line (%ref (%ref argument "position") "line")])
    (%subscribe! c b
      (if (and b (fixnum? line) (fx>= line 0)
               (fx< line (document:line (buffers:document b) (fx- (document:length (buffers:document b)) 1))))
          (fx+ line 1)
          0)
      argument)))

(commands:define-command (subscribe)
  "Shows the rows of the defquery at point in a buffer of their own, updated at every change to the database until stopped."
  (let* ([view (views:command-view 'stardust:subscribe)] [b (views:buffer view)] [c (%connection-of 'stardust:subscribe b)]
         [p (views:point view)])
    (%subscribe! c b (document:line (buffers:document b) p)
      `(("uri" . ,(%uri b)) ("position" . ,(%point-position c b p)) ("comment" . ,(%comment?))))))

(define (%connection-ended c)
  (for-each (lambda (live)
              (when (and (eq? (%live-connection live) c) (not (%live-ended? live)))
                (%live-ended?-set! live #t)
                (%draw-live! live "ended: connection closed" #f)))
            %lives)
  (set! %unclaimed (remp (lambda (h) (eq? (%held-connection h) c)) %unclaimed)))

(define (%live-killed b)
  (let ([live (find (lambda (l) (eq? (%live-buffer l) b)) %lives)])
    (when live
      (set! %lives (remq live %lives))
      (when (and (not (%live-ended? live)) (lsp:connection? (%live-connection live)))
        (call-as-owner %self
          (lambda ()
            (spawn-task
              (lambda (restore)
                ;; A failure means the connection is closing, and
                ;; the server ends the subscription with it.
                (guard (e [(not (cancelled? e)) (void)])
                  (%run 'stardust:unsubscribe (%live-connection live) "stardust.queries.unsubscribe"
                        `(("subscription" . ,(%live-subscription live)))))))))))))


;; A server Tuna started is a run in a buffer of stardust:server-mode, so
;; it is known again after a restart, when runs remakes that buffer.
(define-record-type (%own %make-own %own?)
  (sealed #t)
  (fields root buffer (mutable contact) (mutable timer) (mutable stopping?) (mutable left?) (mutable waiters)
          (mutable last-line) (mutable unusable)))

(define %owns '())

(define (%own-of-buffer b) (find (lambda (o) (eq? (%own-buffer o) b)) %owns))

(define (%going? o)
  (let ([b (%own-buffer o)]) (and (buffers:live? b) (not (runs:status b)))))

(define (%own-for root) (find (lambda (o) (and (equal? (%own-root o) root) (buffers:live? (%own-buffer o)))) %owns))

(define (%going-own root) (find (lambda (o) (and (equal? (%own-root o) root) (%going? o))) %owns))

(define (%joinable-own root)
  (let ([o (%going-own root)]) (and o (%own-contact o) (not (%own-left? o)) o)))

(define (%same-contact? a b) (equal? (lsp:tcp-contact->string a) (lsp:tcp-contact->string b)))

(define (%own-serving c)
  (let ([o (and (lsp:connection-root c) (%going-own (lsp:connection-root c)))])
    (and o (%own-contact o) (lsp:tcp-contact? (lsp:connection-contact c))
         (%same-contact? (%own-contact o) (lsp:connection-contact c))
         o)))

(define (%run-root b)
  (%with-slash (processes:options-directory (runs:options b))))

(define (%adopt! b)
  (or (%own-of-buffer b)
      (let ([o (%make-own (%run-root b) b #f #f #f #f '() #f #f)])
        (set! %owns (cons o %owns))
        o)))

(define (%server-buffer? b) (and (buffers:live? b) (modes:derived? (modes:major-mode b) server-mode)))

(define (%config-file b)
  (let loop ([words (let ([command (runs:command b)]) (if (list? command) command '()))])
    (cond
      [(or (null? words) (null? (cdr words))) #f]
      [(string=? (car words) "--config") (cadr words)]
      [else (loop (cdr words))])))

(define (%temporary-folder) (string-append (%with-slash (plugins:data-folder)) "stardust/"))

(define (%temporary? b)
  (let ([file (%config-file b)] [folder (%temporary-folder)])
    (and file (fx> (string-length file) (string-length folder))
         (string=? folder (substring file 0 (string-length folder))))))

(define (%config-label b)
  (cond
    [(%temporary? b) "temporary"]
    [(%config-file b) => files:abbreviated-path]
    [else "config.dust"]))

(define (%dust-string s)
  (list->string (fold-right (lambda (c acc) (if (memv c '(#\\ #\')) (cons* #\\ c acc) (cons c acc))) '() (string->list s))))

;; Stardust takes its namespace folder from beside its configuration
;; unless told, and a temporary configuration lives outside the project.
;; Port 0 leaves 1980 to the servers editors assume there. A plugin both
;; in the set and given settings cannot be decoded, so lsp and database
;; are selected by their settings alone.
(define (%temporary-config-text root)
  (format "{namespace-dir '~a'\n capabilities {filesystem true network true processes true\n               secure-random true streams true terminal true}\n plugins {<stdlib io planner blackholes objects> database {temporary true} lsp {port 0}}}\n"
          (%dust-string (string-append root "namespaces"))))

(define (%write-temporary-config! root)
  (let ([folder (%temporary-folder)])
    (unless (file-directory? folder) (mkdir folder #o700))
    (let ([path (format "~a~x.dust" folder (string-hash root))])
      (when (file-exists? path #f) (delete-file path))
      (call-with-port (open-file-output-port path (file-options) (buffer-mode block) (make-transcoder (utf-8-codec)))
        (lambda (p)
          (chmod path #o600)
          (put-string p (%temporary-config-text root))))
      path)))

(define (%delete-temporary-config! b)
  (when (%temporary? b)
    (guard (e [(i/o-error? e) (void)]) (delete-file (%config-file b)))))

(define (%server-name root) (format "*stardust run: ~a*" (files:abbreviated-path root)))

(define (%start-server! root config-file)
  (let ([b (call-as-owner %self
             (lambda ()
               (runs:start (%server-name root) (append (program) '("run") (if config-file (list "--config" config-file) '()))
                           (processes:options [directory root] [query-on-exit #f]) server-mode)))])
    (%begin! (%adopt! b))))

(define (%begin! o)
  (%own-contact-set! o #f)
  (%own-stopping?-set! o #f)
  (%own-left?-set! o #f)
  (%own-last-line-set! o #f)
  (%own-unusable-set! o #f)
  (let ([seconds (jack-in-timeout)])
    (%own-timer-set! o (call-as-owner %self (lambda () (timers:run-after seconds (lambda () (%timed-out! o seconds)))))))
  (ask:message (format "Starting stardust run in ~a…" (files:abbreviated-path (%own-root o)))))

(define (%timed-out! o seconds)
  (when (and (%going? o) (not (%own-contact o)))
    (layout:display-buffer (%own-buffer o))
    (ask:message (format "stardust run reported no port in ~a seconds; stopping it" seconds))
    (%stop! o)))

(define %port-line "stardust: warning: plugin lsp listens on ")

(define (%prefix? prefix s)
  (and (fx<= (string-length prefix) (string-length s)) (string=? prefix (substring s 0 (string-length prefix)))))

;; The address ends at the first space, so a line cut inside its port
;; is not read until the rest arrives.
(define (%listening-contact line)
  (and (%prefix? %port-line line)
       (let* ([rest (substring line (string-length %port-line) (string-length line))]
              [space (let loop ([i 0]) (cond [(fx= i (string-length rest)) #f] [(char=? (string-ref rest i) #\space) i] [else (loop (fx+ i 1))]))]
              [address (and space (substring rest 0 space))]
              [colon (and address (let loop ([i (fx- (string-length address) 1)]) (cond [(fx< i 0) #f] [(char=? (string-ref address i) #\:) i] [else (loop (fx- i 1))])))])
         (and colon
              (let* ([host (substring address 0 colon)]
                     [host (if (and (fx>= (string-length host) 2) (char=? (string-ref host 0) #\[)) (substring host 1 (fx- (string-length host) 1)) host)]
                     [port (%port-number (substring address (fx+ colon 1) (string-length address)))])
                (and port (fx> (string-length host) 0)
                     (lsp:make-tcp-contact (cond [(string=? host "0.0.0.0") "127.0.0.1"] [(string=? host "::") "::1"] [else host]) port)))))))

(define %earlier-output-lost "\n[Earlier output was not kept.]\n")

;; runs writes its note that earlier output was not kept just before
;; the first text replayed, so only that much is searched for it.
(define (%output-written b start end)
  (when (%server-buffer? b)
    (let ([o (%adopt! b)] [doc (buffers:document b)])
      (unless (or (%own-contact o) (%own-unusable o))
        (let* ([lines (%split (document:text doc (document:line-start doc (document:line doc start)) end) #\newline)]
               [said (filter (lambda (line) (fx> (string-length (%trim line)) 0)) lines)])
          (when (pair? said) (%own-last-line-set! o (list-ref said (fx- (length said) 1))))
          (cond
            [(exists %listening-contact lines) => (lambda (contact) (%listening! o contact))]
            [(%contains? (document:text doc (fxmax 0 (fx- start (string-length %earlier-output-lost))) start) %earlier-output-lost)
             (%own-unusable-set! o 'lost)
             (ask:message (%unusable-text o))
             (%refresh-lists!)]))))))

(define (%unusable-text o)
  (let ([root (files:abbreviated-path (%own-root o))] [unusable (%own-unusable o)])
    (if (eq? unusable 'lost)
        (format "Stardust for ~a runs, but its port is not known; C-c M-c connects to it" root)
        (format "The Stardust for ~a listens on ~a, not this machine; C-c M-c connects to it" root unusable))))

(define (%stop-timer! o)
  (when (%own-timer o)
    (timers:cancel! (%own-timer o))
    (%own-timer-set! o #f)))

;; The line may come from the project's own code, which shares the
;; server's output, so only this machine is connected to unasked.
(define (%listening! o contact)
  (%stop-timer! o)
  (cond
    [(%loopback? (lsp:tcp-contact-host contact))
     (%own-contact-set! o contact)
     (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%serve! o #f)))))]
    [else
     (%own-unusable-set! o (lsp:tcp-contact-host contact))
     (ask:message (%unusable-text o))])
  (%refresh-lists!))

;; A project connected elsewhere meanwhile stays so; C-c C-q, then
;; C-c M-j, moves it. The server may end too while the buffers are looked
;; for.
(define (%serve! o say?)
  (let* ([root (%own-root o)] [buffers (%dust-buffers root)] [c (%connection root)])
    (when (and (%going? o) (%own-contact o)
               (or (not c) (%same-contact? (lsp:connection-contact c) (%own-contact o))))
      (%own-left?-set! o #f)
      (hashtable-set! %endpoints root (%own-contact o))
      (%attach-all! root buffers)
      (when (and c say?) (%say-connected c))
      (%refresh-lists!))))

(define (%run-ended b end)
  (let ([o (%own-of-buffer b)])
    (when o
      (let ([contact (%own-contact o)] [stopping? (%own-stopping? o)] [line (%own-last-line o)])
        (%stop-timer! o)
        (%own-contact-set! o #f)
        (%own-stopping?-set! o #f)
        (%delete-temporary-config! b)
        (%wake! o)
        (unless (or contact (%own-unusable o) stopping? (eq? end 'stopped) (not (buffers:live? b)))
          (layout:display-buffer b)
          (ask:message
            (string-append
              (format "stardust run ended in ~a: ~a" (files:abbreviated-path (%own-root o)) (or line (processes:status-text end)))
              (if (and line (%contains? line "database file is locked"))
                  "; another Stardust has the database open: C-c M-c connects to it"
                  ""))))
        (%refresh-lists!)))))

(define (%wake! o)
  (let ([waiters (%own-waiters o)])
    (%own-waiters-set! o '())
    (for-each (lambda (resume) (resume void)) waiters)))

(define (%wait-for-end o seconds)
  (let* ([late? #f]
         [timer (timers:run-after seconds (lambda () (set! late? #t) (%wake! o)))])
    (guard (e [#t (timers:cancel! timer) (raise e)])
      (let loop ()
        (cond
          [(not (%going? o)) (timers:cancel! timer) #t]
          [late? #f]
          [else
           (suspend (lambda (resume) (%own-waiters-set! o (cons resume (%own-waiters o)))))
           (loop)])))))

;; SIGHUP, which runs:stop sends first, does not stop a Stardust serving
;; http, and its SIGKILL leaves the port file and a temporary database
;; behind; SIGTERM closes both. A second SIGTERM may cut short the
;; first's closing, so a server being stopped gets none.
(define (%ask-stop! o)
  (when (and (%going? o) (not (%own-stopping? o)))
    (%own-stopping?-set! o #t)
    (let ([c (%connection (%own-root o))])
      (when (and c (%own-serving c)) (lsp:disconnect c)))
    (let ([p (runs:process (%own-buffer o))])
      (when p (processes:signal! p (processes:signal term))))))

(define (%await-stop! o)
  (unless (or (not (%going? o)) (%wait-for-end o 10) (not (%going? o)))
    (runs:stop (%own-buffer o))
    (ask:message (format "The Stardust for ~a did not stop within 10 seconds of SIGTERM; stopped it"
                         (files:abbreviated-path (%own-root o))))))

(define (%stop! o)
  (%ask-stop! o)
  (%await-stop! o))

(define (%stop-all! owns)
  (for-each %ask-stop! owns)
  (for-each %await-stop! owns))

(define (%jack-in-arguments)
  (let* ([b (buffers:current)] [path (%visited-path 'stardust:jack-in b)] [root (%project-root path)])
    (values b
            (if (and root (commands:prefix-argument) (not (%going-own root)))
                (let ([choice (ask:choice "Stardust configuration: "
                                '(("config.dust" . project) ("Temporary database" . temporary) ("Another file…" . file)))])
                  (if (eq? choice 'file) (ask:file-name "Stardust configuration file: " root) choice))
                'project))))

(commands:define-command (jack-in [(b config) (%jack-in-arguments)])
  "Starts stardust run in the project of B, the folder holding config.dust, connects to it once it says its port, and serves the project's DUST buffers; CONFIG is project, for config.dust, temporary, for a temporary database, or a configuration file. Connects to a server Tuna started there already. With C-u, asks which configuration."
  (unless (or (memq config '(project temporary)) (string? config))
    (assertion-violation 'stardust:jack-in "not project, temporary or a file name" config))
  (let* ([path (%visited-path 'stardust:jack-in b)] [root (%project-root path)])
    (cond
      [root (%jack-in! root config)]
      [(not (eq? config 'project))
       (error 'stardust:jack-in (format "No config.dust above ~a; a temporary database or another configuration needs a project" path))]
      [else
       (let ([folder (%folder path)])
         (when (case (jack-in-without-config)
                 [(refuse) (error 'stardust:jack-in (format "No config.dust above ~a, and stardust:jack-in-without-config refuses" path))]
                 [(ask) (ask:yes-or-no?
                          (format "No config.dust above ~a; stardust run may write config.dust, namespaces/, sdks/, .agents/ and stardust.db in ~a. Start it? "
                                  path (files:abbreviated-path folder)))]
                 [else #t])
           (%start-server! folder #f)))])))

(define (%runs-with? b config)
  (cond
    [(eq? config 'temporary) (%temporary? b)]
    [(string? config) (equal? (%config-file b) (files:expanded-path config))]
    [else #t]))

;; A temporary database and a real one look alike in a buffer, so a
;; request for one is never served by the other.
(define (%jack-in! root config)
  (let ([own (%going-own root)] [c (%connection root)])
    (cond
      [(and c (not (%own-serving c)))
       (error 'stardust:jack-in (format "~a is served by ~a, which Tuna did not start; C-c C-q disconnects it"
                                        (files:abbreviated-path root) (lsp:connection-title c)))]
      [(and own (not (%runs-with? (%own-buffer own) config)))
       (error 'stardust:jack-in (format "~a already runs with ~a; C-c C-k in its log stops it first"
                                        (files:abbreviated-path root) (%config-label (%own-buffer own))))]
      [(and own (%own-contact own)) (%serve! own #t)]
      [(and own (%own-unusable own)) (ask:message (%unusable-text own))]
      [own (ask:message (format "stardust run is still starting in ~a" (files:abbreviated-path root)))]
      [else
       (%start-server! root
         (cond
           [(eq? config 'temporary) (%write-temporary-config! root)]
           [(string? config) (files:expanded-path config)]
           [else #f]))])))

(commands:define-command (jack-in-temporary [b (buffers:current)])
  "Starts stardust run for B's project on a temporary database, which the server deletes when it stops, with every capability granted and the project's namespaces folder, as stardust:jack-in does; disconnecting stops it."
  (let* ([path (%visited-path 'stardust:jack-in-temporary b)] [root (%project-root path)])
    (unless root
      (error 'stardust:jack-in-temporary (format "No config.dust above ~a; a temporary database needs a project" path)))
    (%jack-in! root 'temporary)))

(define (%server-root who)
  (let ([b (buffers:current)])
    (or (and b (%own-of-buffer b) (%own-root (%own-of-buffer b)))
        (%root who b))))

(define (%own-or-fail who root)
  (or (%own-for root)
      (error who (format "Tuna started no Stardust for ~a; C-c M-j starts one" (files:abbreviated-path root)))))

(commands:define-command (stop-server [root (%server-root 'stardust:stop-server)])
  "Disconnects ROOT's Stardust and stops the server Tuna started there with SIGTERM, so it closes its database, and after 10 seconds with runs:stop."
  (let ([o (%own-or-fail 'stardust:stop-server root)])
    (unless (%going? o)
      (error 'stardust:stop-server (format "The Stardust for ~a has ended" (files:abbreviated-path root))))
    (%stop! o)))

(commands:define-command (restart-server [root (%server-root 'stardust:restart-server)])
  "Stops the Stardust Tuna started for ROOT as stardust:stop-server does and starts it again with the same configuration, then serves the project's DUST buffers from its new port."
  (let* ([o (%own-or-fail 'stardust:restart-server root)] [b (%own-buffer o)])
    (%stop! o)
    (let ([temporary? (%temporary? b)])
      (when temporary? (%write-temporary-config! root))
      (call-as-owner %self (lambda () (runs:start (buffers:name b) (runs:command b) (runs:options b) server-mode)))
      (%begin! o)
      (when temporary?
        (ask:message (format "Starting stardust run in ~a on a new, empty temporary database…" (files:abbreviated-path root)))))))

(commands:define-command (show-server-log [root (%server-root 'stardust:show-server-log)])
  "Shows the output of the Stardust Tuna started for ROOT."
  (layout:display-buffer (%own-buffer (%own-or-fail 'stardust:show-server-log root))))

(tables:define-table server-keymap "Keys in the log of a Stardust that Tuna started.")

(hooks:define-hook server-mode-hook "Called in each buffer that turns on stardust:server-mode.")

(modes:define-major-mode server-mode
  (parent runs:mode)
  (lighter "Stardust")
  (keymap server-keymap)
  (hook server-mode-hook)
  (plugin-only #t))

(commands:define-command (%revert-server [b (buffers:current)])
  "Restarts the Stardust whose log B is, after asking."
  (when (ask:yes-or-no? (format "Restart the Stardust for ~a? " (files:abbreviated-path (%run-root b))))
    (restart-server (%run-root b))))

(define (%set-server-options)
  (options:set-local! buffers:revert-function %revert-server))

(define (%run-started b)
  (when (%server-buffer? b)
    (%adopt! b)
    (%refresh-lists!)))

(define (%kill-query b)
  (let ([o (%own-of-buffer b)])
    (or (not o) (not (%going? o))
        (and (ask:yes-or-no? (format "Stop the Stardust for ~a? " (files:abbreviated-path (%own-root o))))
             (begin (%stop! o) #t)))))

(define (%forget-killed b)
  (let ([o (%own-of-buffer b)])
    (when o
      (set! %owns (remq o %owns))
      (%refresh-lists!))))

(define (%quit-question verb)
  (when (and (eq? verb 'exit) (stop-servers-on-quit?))
    (%stop-all! (filter %going? %owns)))
  #f)

;; Finding a root waits, which a draw cannot, so the status line goes by
;; the one last found.
(define (%status-root b)
  (let ([path (and b (pair? %owns) (modes:derived? (modes:major-mode b) dust:mode) (files:path b))])
    (and path (exists (lambda (o) (%prefix? (%own-root o) path)) %owns)
         (let ([kept (eq-hashtable-ref %roots b #f)])
           (cond
             [(and kept (string=? (car kept) path)) (cdr kept)]
             [else
              (%keep-root! b path #f)
              (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%keep-root! b path (%project-root path))))))
              #f])))))

(define (show-server-status view)
  (let* ([root (%status-root (views:buffer view))] [o (and root (%own-for root))])
    (and o
         (cond
           [(not (%going? o)) "Stardust ended"]
           [(eq? (%own-unusable o) 'lost) "Stardust running, port unknown"]
           [(%own-unusable o) (format "Stardust on ~a, not connected" (%own-unusable o))]
           [(not (%own-contact o)) "Stardust starting"]
           [(%connection root) #f]
           [else "Stardust running, not connected"]))))

(tables:define-table %server-status-keymap "Clicks on the state of the Stardust Tuna started.")

(commands:define-command (%show-clicked-log [event (keys:command-event)])
  "Shows the log of the Stardust Tuna started for the clicked window's project."
  (let* ([view (layout:part-view (views:posn-node (keys:event-end event)))]
         [root (%status-root (views:buffer view))] [o (and root (%own-for root))])
    (when o (layout:display-buffer (%own-buffer o)))))

(ui:define-segment server-status (show show-server-status) (keymap %server-status-keymap))


(define-record-type (%server-row %make-server-row %server-row?)
  (sealed #t)
  (fields root own connection))

(define %list-rows (make-weak-eq-hashtable))

(tables:define-table servers-keymap "Keys in the list of Stardust servers.")

(hooks:define-hook servers-mode-hook "Called in each buffer that turns on stardust:servers-mode.")

(modes:define-major-mode servers-mode
  (parent modes:special)
  (lighter "Stardust servers")
  (keymap servers-keymap)
  (hook servers-mode-hook)
  (plugin-only #t))

(define (%server-rows)
  (let* ([conns (filter (lambda (c) (eq? (lsp:connection-server c) server)) (lsp:connections))]
         [roots (fold-left (lambda (acc root) (if (member root acc) acc (cons root acc))) '()
                  (append (map %own-root (filter (lambda (o) (buffers:live? (%own-buffer o))) %owns))
                          (filter values (map lsp:connection-root conns))))])
    (map (lambda (root)
           (%make-server-row root (%own-for root) (find (lambda (c) (equal? (lsp:connection-root c) root)) conns)))
         (list-sort string<? roots))))

(define (%row-state row)
  (let ([o (%server-row-own row)] [c (%server-row-connection row)])
    (cond
      [(and o (not (%going? o)))
       (let ([end (runs:status (%own-buffer o))])
         (if (memv end '(stopped 0)) "stopped" (processes:status-text end)))]
      [(and o (eq? (%own-unusable o) 'lost)) "port unknown"]
      [(and o (%own-unusable o)) (format "listening on ~a" (%own-unusable o))]
      [(and o (not (%own-contact o))) "starting"]
      [c "connected"]
      [else "listening"])))

(define (%row-endpoint row)
  (let ([o (%server-row-own row)] [c (%server-row-connection row)])
    (cond
      [c (lsp:tcp-contact->string (lsp:connection-contact c))]
      [(and o (%own-contact o)) (lsp:tcp-contact->string (%own-contact o))]
      [else ""])))

(define (%draw-server-row row)
  (let ([o (%server-row-own row)])
    (ui:row (ui:label (files:abbreviated-path (%server-row-root row)))
            (ui:label (%row-endpoint row))
            (ui:label (if o "Tuna" "not Tuna"))
            (ui:label (if o (%config-label (%own-buffer o)) ""))
            (ui:label (%row-state row)))))

(define (%servers-list-node b) (document:token (buffers:document b) 0))

(define (%fill-servers! b)
  (let ([rows (list->vector (%server-rows))])
    (eq-hashtable-set! %list-rows b rows)
    (ui:set-rows! b (%servers-list-node b) (vector-length rows)
      (lambda (i) (%draw-server-row (vector-ref rows i)))
      (lambda (i) (%show-row-log (vector-ref rows i))))))

(define (%refresh-lists!)
  (let ([b (buffers:find "*stardust servers*")])
    (when (and b (eq-hashtable-ref %list-rows b #f))
      (%fill-servers! b))))

(define (%show-row-log row)
  (let ([o (%server-row-own row)] [c (%server-row-connection row)])
    (cond
      [o (layout:display-buffer (%own-buffer o))]
      [c (lsp:show-events c)])))

(commands:define-command (list-servers)
  "Lists every connection to Stardust and every server Tuna started, one row per project, in *stardust servers*."
  (let ([b (or (buffers:find "*stardust servers*")
               (let ([b (buffers:make "*stardust servers*" (ui:list '((click . select))))])
                 (modes:set-major-mode servers-mode b)
                 b))])
    (%fill-servers! b)
    (layout:display-buffer b)))

(define (%selected-row who)
  (let* ([view (views:current)] [b (views:buffer view)] [rows (eq-hashtable-ref %list-rows b #f)]
         [i (and rows (ui:selected-row (%servers-list-node b) view))])
    (unless (and i (fx< i (vector-length rows)))
      (error who "No server at point"))
    (vector-ref rows i)))

(define (%refuse-outside who row)
  (unless (%server-row-own row)
    (error who (format "Tuna did not start the Stardust for ~a" (files:abbreviated-path (%server-row-root row))))))

(commands:define-command (%list-connect)
  "Connects the selected row's project: to the server Tuna started, or to an endpoint asked for."
  (let* ([row (%selected-row 'stardust:%list-connect)] [root (%server-row-root row)] [o (%server-row-own row)])
    (cond
      [(and o (%going? o)) (%jack-in! root 'project)]
      [o (restart-server root)]
      [else (%connect! root (%ask-endpoint root))])
    (%refresh-lists!)))

(commands:define-command (%list-disconnect)
  "Disconnects the selected row's project; its server keeps running."
  (let* ([row (%selected-row 'stardust:%list-disconnect)] [c (%server-row-connection row)])
    (unless (and c (lsp:connection? c))
      (error 'stardust:%list-disconnect (format "~a is not connected" (files:abbreviated-path (%server-row-root row)))))
    (let ([own (%own-serving c)]) (when own (%own-left?-set! own #t)))
    (lsp:disconnect c)
    (%refresh-lists!)))

(commands:define-command (%list-stop)
  "Stops the selected row's server, after asking, when Tuna started it."
  (let ([row (%selected-row 'stardust:%list-stop)])
    (%refuse-outside 'stardust:%list-stop row)
    (when (ask:yes-or-no? (format "Stop the Stardust for ~a? " (files:abbreviated-path (%server-row-root row))))
      (stop-server (%server-row-root row)))
    (%refresh-lists!)))

(commands:define-command (%list-restart)
  "Restarts the selected row's server when Tuna started it."
  (let ([row (%selected-row 'stardust:%list-restart)])
    (%refuse-outside 'stardust:%list-restart row)
    (restart-server (%server-row-root row))
    (%refresh-lists!)))

(commands:define-command (%list-redraw)
  "Lists the servers again."
  (%fill-servers! (views:buffer (views:current))))

(define (%connections-changed c) (%refresh-lists!))

(define (%set-servers-options)
  (options:set-local! buffers:revert-function %list-redraw))


(tables:set! lsp:commands "stardust.forms.evaluate" (%evaluate-entry "stardust.forms.evaluate"))
(tables:set! lsp:commands "stardust.forms.evaluateAll" (%evaluate-entry "stardust.forms.evaluateAll"))
(tables:set! lsp:commands "stardust.queries.subscribe" %subscribe-entry)
(tables:set! lsp:notification-handlers "stardust/queryEvent" %on-query-event)

(hooks:add! lsp:connected %say-connected)
(hooks:add! lsp:connected %connections-changed)
(hooks:add! lsp:ended %connection-ended)
(hooks:add! lsp:ended %connections-changed)
(hooks:add! dust:mode-hook %join-connection)
(hooks:add! buffers:killed %live-killed)
(hooks:add! buffers:killed %forget-killed)
(hooks:add! buffers:kill-queries %kill-query)
(hooks:add! runs:output-written %output-written)
(hooks:add! runs:started %run-started)
(hooks:add! runs:ended %run-ended)
(hooks:add! server-mode-hook %set-server-options)
(hooks:add! servers-mode-hook %set-servers-options)
;; Last, so a question answered no before it leaves the servers running.
(hooks:add! ending:questions %quit-question 100)

(tables:set! status-line:segments server-status (status-line:right 29))

(keys:bind! dust:keymap "C-c M-j" jack-in)
(keys:bind! dust:keymap "C-c M-r" restart-server)
(keys:bind! server-keymap "C-c C-k" stop-server)
(keys:bind! server-keymap "g" %revert-server)
(keys:bind! %server-status-keymap "<mouse-1>" %show-clicked-log)
(keys:bind! servers-keymap "c" %list-connect)
(keys:bind! servers-keymap "x" %list-disconnect)
(keys:bind! servers-keymap "k" %list-stop)
(keys:bind! servers-keymap "r" %list-restart)

(keys:bind! dust:keymap "C-c M-c" connect)
(keys:bind! dust:keymap "C-c C-q" disconnect)
(keys:bind! dust:keymap "C-c C-e" evaluate-last-form)
(keys:bind! dust:keymap "C-M-x" evaluate-top-level-form)
(keys:bind! dust:keymap "C-c C-r" evaluate-region)
(keys:bind! dust:keymap "C-c C-b" evaluate-buffer)
(keys:bind! dust:keymap "C-c C-l" load-namespace)
(keys:bind! dust:keymap "C-c C-s" publish)
(tables:set! mode-icons:icons live-mode 'stardust)
(tables:set! mode-icons:icons server-mode 'stardust)
(tables:set! mode-icons:icons servers-mode 'stardust)
(for-each (lambda (command) (tables:set! commands:command-modes command (list dust:mode)))
  (list reset-session subscribe))
(for-each (lambda (command) (tables:set! commands:command-modes command (list dust:mode server-mode)))
  (list stop-server restart-server))
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list jack-in connect jack-in-temporary list-servers show-server-log))
(tables:set! commands:command-modes unsubscribe (list live-mode))
