#!tuna
(import (lsp) (dust) (projects) (files) (buffers) (document) (views) (layout) (modes) (commands) (keys) (ask) (ui)
        (hooks) (options) (tables))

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

(define (%with-slash folder)
  (if (char=? (string-ref folder (fx- (string-length folder) 1)) #\/) folder (string-append folder "/")))

(define (%folder path)
  (let loop ([i (fx- (string-length path) 1)])
    (if (char=? (string-ref path i) #\/) (substring path 0 (fx+ i 1)) (loop (fx- i 1)))))

;; The endpoint is chosen for each project and kept only for the session,
;; so nothing connects after a restart until the user chooses again.
(define %endpoints (make-hashtable string-hash string=?))

(define (%contact-for root)
  (or (and root (hashtable-ref %endpoints root #f))
      (error 'stardust:server "No endpoint is chosen for this project; stardust:connect chooses one" root)))

(lsp:define-server server %contact-for (root '("config.dust")))

(define (%project-root path)
  (let ([root (projects:find-marked (%folder path) '("config.dust"))])
    (and root (%with-slash root))))

(define (%root who b)
  (let ([path (and b (files:path b))])
    (unless path (error who "The buffer visits no file"))
    (or (%project-root path) (error who (string-append "No config.dust above " path)))))

(define (%connection root)
  (find (lambda (c) (and (eq? (lsp:connection-server c) server) (equal? (lsp:connection-root c) root)))
        (lsp:connections)))

(define (%dust-buffers root)
  (filter (lambda (b)
            (let ([path (files:path b)])
              (and path (modes:derived? (modes:major-mode b) dust:mode) (equal? (%project-root path) root))))
          (buffers:all)))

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
  (let* ([remembered (hashtable-ref %endpoints root #f)]
         [port (and (not remembered) (%port-file-port root))]
         [default (cond [remembered (lsp:tcp-contact->string remembered)] [port (format "127.0.0.1:~a" port)] [else #f])]
         [answer (ask:line (if default (format "Stardust for ~a at (default ~a): " root default) (format "Stardust for ~a at: " root))
                           default)])
    (%parse-endpoint (if (and default (string=? (%trim answer) "")) default answer))))

(define (%connect-arguments)
  (let ([b (buffers:current)])
    (values b (%ask-endpoint (%root 'stardust:connect b)))))

(commands:define-command (connect [(b contact) (%connect-arguments)])
  "Serves the DUST buffers of B's project, the folder holding config.dust, from the Stardust listening at CONTACT, asking first when CONTACT is another machine or the project is connected elsewhere."
  (unless (lsp:tcp-contact? contact)
    (assertion-violation 'stardust:connect "not a TCP contact" contact))
  (let ([root (%root 'stardust:connect b)] [host (lsp:tcp-contact-host contact)])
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
          (hashtable-set! %endpoints root contact)
          (for-each (lambda (d) (lsp:attach! d server)) (%dust-buffers root)))))))

(define (%say-connected c)
  (when (eq? (lsp:connection-server c) server)
    (ask:message (format "Stardust at ~a serves ~a" (lsp:tcp-contact->string (lsp:connection-contact c)) (lsp:connection-root c)))))

;; Opening a file sends its text to no server the user has not chosen in
;; this session.
(define (%join-connection)
  (let* ([b (buffers:current)] [path (and b (files:path b))] [root (and path (%project-root path))])
    (when (and root (%connection root))
      (lsp:attach! b server))))

(define (%connection-of who b)
  (or (and b (find (lambda (c) (eq? (lsp:connection-server c) server)) (lsp:buffer-connections b)))
      (error who "Not connected to Stardust; C-c M-c connects")))

(commands:define-command (disconnect [c (%connection-of 'stardust:disconnect (buffers:current))])
  "Closes connection C to Stardust, releasing its project's buffers; the server keeps running."
  (lsp:disconnect c))

(define (%ref v key) (let ([p (and (list? v) (assoc key v))]) (and p (cdr p))))

;; An evaluation or a load runs as long as the user lets it; C-g cancels
;; it.
(define (%run c command argument)
  (lsp:request c "workspace/executeCommand" `(("command" . ,command) ("arguments" . ,(vector argument))) #f))

(define (%comment?) (and (commands:prefix-argument) #t))

(define (%uri b) (lsp:path->uri (files:path b)))

(define (%point-position c b p) (%ref (lsp:range c b p p) "start"))

(define (%evaluate who command place)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [c (%connection-of who b)])
    (%run c command `(("uri" . ,(%uri b)) ,@(place c b view) ("comment" . ,(%comment?))))
    (void)))

(commands:define-command (evaluate-last-form)
  "Evaluates the form before point in the connection's session, from the buffer's unsaved text; with C-u, the server writes each value after its form as a comment."
  (%evaluate 'stardust:evaluate-last-form "stardust.forms.evaluate"
    (lambda (c b view) `(("position" . ,(%point-position c b (views:point view))) ("form" . "last")))))

(commands:define-command (evaluate-top-level-form)
  "Evaluates the top-level form around or before point in the connection's session, from the buffer's unsaved text; with C-u, the server writes each value after its form as a comment."
  (%evaluate 'stardust:evaluate-top-level-form "stardust.forms.evaluate"
    (lambda (c b view) `(("position" . ,(%point-position c b (views:point view))) ("form" . "outermost")))))

(commands:define-command (evaluate-region)
  "Evaluates the forms in the region in the connection's session, from the buffer's unsaved text; with C-u, the server writes each value after its form as a comment."
  (%evaluate 'stardust:evaluate-region "stardust.forms.evaluate"
    (lambda (c b view)
      (let ([p (views:point view)] [m (views:mark view)])
        (unless m (error 'stardust:evaluate-region "The mark is not set now, so there is no region"))
        `(("range" . ,(lsp:range c b (min p m) (max p m))))))))

;; Evaluate All loads the buffer's definitions before its calls; the
;; command given the buffer alone evaluates each form without the names
;; the others define.
(commands:define-command (evaluate-buffer)
  "Evaluates every form of the buffer's unsaved text in the connection's session; with C-u, the server writes each value after its form as a comment."
  (%evaluate 'stardust:evaluate-buffer "stardust.forms.evaluateAll" (lambda (c b view) '())))

(define (%buffer-command who command)
  (let* ([b (buffers:current)] [c (%connection-of who b)])
    (%run c command `(("uri" . ,(%uri b))))))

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
;; a comment, and a live query's rows at every change. C-u asks for the
;; comment only on a lens, where it means nothing else; a code action's
;; C-u asks for its kind, and the server offers a comment action of its
;; own.
(define (%with-comment argument)
  (if (and (list? argument) (for-all pair? argument) (not (assoc "comment" argument)))
      (append argument (list (cons "comment" (and (eq? (commands:this-command) lsp:code-lens) (%comment?)))))
      argument))

(define (%evaluate-entry command)
  (lambda (c arguments)
    (%run c command (%with-comment (if (fx> (vector-length arguments) 0) (vector-ref arguments 0) '())))))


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
    (%run (%live-connection live) "stardust.queries.unsubscribe" `(("subscription" . ,(%live-subscription live))))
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
  (let* ([result (%run c "stardust.queries.subscribe" argument)] [id (%ref result "subscription")])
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
                  (%run (%live-connection live) "stardust.queries.unsubscribe"
                        `(("subscription" . ,(%live-subscription live)))))))))))))


(tables:set! lsp:commands "stardust.forms.evaluate" (%evaluate-entry "stardust.forms.evaluate"))
(tables:set! lsp:commands "stardust.forms.evaluateAll" (%evaluate-entry "stardust.forms.evaluateAll"))
(tables:set! lsp:commands "stardust.queries.subscribe" %subscribe-entry)
(tables:set! lsp:notification-handlers "stardust/queryEvent" %on-query-event)

(hooks:add! lsp:connected %say-connected)
(hooks:add! lsp:ended %connection-ended)
(hooks:add! dust:mode-hook %join-connection)
(hooks:add! buffers:killed %live-killed)

(keys:bind! dust:keymap "C-c M-c" connect)
(keys:bind! dust:keymap "C-c C-q" disconnect)
(keys:bind! dust:keymap "C-c C-e" evaluate-last-form)
(keys:bind! dust:keymap "C-M-x" evaluate-top-level-form)
(keys:bind! dust:keymap "C-c C-r" evaluate-region)
(keys:bind! dust:keymap "C-c C-b" evaluate-buffer)
(keys:bind! dust:keymap "C-c C-l" load-namespace)
(keys:bind! dust:keymap "C-c C-s" publish)
