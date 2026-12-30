#!tuna
(plugin ion)
(import (lsp) (languages) (modes) (prog) (projects) (files) (buffers) (document) (views) (commands) (keys) (ask) (faces)
        (indentation) (editing) (undo) (docs-at-point) (folding) (jsonrpc) (sexp) (syntax) (syntax-tree) (haml) (hooks) (options) (tables) (timers) (jobs) (syntax-highlighting) (processes)
        (only (json-rpc) json-rpc-error? json-rpc-error-code json-rpc-error-data) (only (json) json->string string->json)
        (only (host) host-real-path) (ion describe) (ion names))

(define %self (current-owner))

(tables:define-table keymap "Keys in Ion buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on ion:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "Ion")
  (keymap keymap)
  (hook mode-hook))

;; A quote starts a string only where a word could start, so a'b'c is one
;; word; one semicolon separates statements and two start a comment.
(languages:define-language "ion"
  (mode mode)
  (file-names "ion")
  (line-comments (";;"))
  (strings ("'''" "'''" word-start) ("'" "'" word-start) ("\"" "\"" (escape #\\) word-start))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "$#&?!-_.=<>+*/%:@^~|,`"))

(options:define-option program '("ion")
  (lambda (v) (and (list? v) (pair? v) (for-all (lambda (s) (and (string? s) (fx> (string-length s) 0))) v)))
  "The Ion program, with any arguments it takes first; editor follows them.")

(options:define-option comment-values? #f boolean?
  "Whether an evaluation writes each value below its line as a ;; => comment, rather than show it as a hint; C-u does the other.")

;; A live port is kept only for the session, per root as lsp keys its
;; connections, #f for files in no project.
(define %ports (make-hashtable equal-hash equal?))

(define (%contact root)
  (let ([port (hashtable-ref %ports root #f)])
    (if port (lsp:make-tcp-contact "127.0.0.1" port) (append (program) '("editor")))))

;; The docs at point ask for the hover themselves, to join it with what
;; ion/describe says rather than show one signature twice.
(lsp:define-server server %contact
  (initialization-options '(("ionPassive" . #t) ("ionInteractive" . #t)))
  (ignored-capabilities (lsp:capabilities hover)))

(define (%ref v . keys)
  (let loop ([v v] [keys keys])
    (cond
      [(null? keys) v]
      [(and (list? v) (assoc (car keys) v)) => (lambda (p) (loop (cdr p) (cdr keys)))]
      [else #f])))

(define (%connection-of b) (find (lambda (c) (eq? (lsp:connection-server c) server)) (lsp:buffer-connections b)))

(define (%connection who b)
  (or (and b (%connection-of b))
      (let ([port (and b (files:path b) (hashtable-ref %ports (%root who b) #f))])
        (error who (if port
                       (format "ion live on 127.0.0.1:~a is not connected; C-c M-c connects again, C-c C-q returns to the local server" port)
                       "No Ion server serves this buffer")))))

(define (%lines s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
      [(char=? (string-ref s i) #\return)
       (let ([next (if (and (fx< (fx+ i 1) (string-length s)) (char=? (string-ref s (fx+ i 1)) #\newline)) (fx+ i 2) (fx+ i 1))])
         (loop next next (cons (substring s start i) acc)))]
      [else (loop (fx+ i 1) start acc)])))

;; Each line's values in the server's order, the lines from last to
;; first, so writing below one leaves the lines above it in place.
(define (%groups results)
  (let ([groups (fold-left (lambda (acc r)
                             (let ([line (%ref r "line")] [value (%ref r "value")])
                               (if (and (fixnum? line) (fx>= line 0) (string? value))
                                   (let ([g (assv line acc)])
                                     (if g (begin (set-cdr! g (append (cdr g) (list value))) acc) (cons (list line value) acc)))
                                   acc)))
                           '() (if (vector? results) (vector->list results) '()))])
    (list-sort (lambda (a b) (fx> (car a) (car b))) groups)))

(buffers:define-layer %values (evaporate))

(define (%draw-value node view)
  (let ([label (document:node-attribute node 'label "")] [tooltip (document:node-attribute node 'tooltip #f)])
    (haml (:span.ion-value
            (views:draw-text view label
              (list (list 0 (string-length label)
                          `((face . (lsp.inlay-hint ,faces:shadow)) ,@(if tooltip `((title . ,tooltip)) '())))))))))

(buffers:define-kind %value (content atom) (draw %draw-value))

;; Several statements of one line give several values, and ; separates
;; statements.
(define (%value-datum values)
  (let* ([joined (join (map (lambda (v) (car (%lines v))) values) "; ")]
         [label (if (fx> (string-length joined) 60) (string-append (substring joined 0 59) "…") joined)])
    (%value (list (cons 'label (string-append " ⇒ " label))
                  (cons 'tooltip (and (not (equal? (join values "; ") label)) (join values "\n")))))))

(define (%line-end doc p)
  (let ([line (document:line doc p)] [last (fx- (document:length doc) 1)])
    (if (fx< line (document:line doc last)) (fx- (document:line-start doc (fx+ line 1)) 1) last)))

(define (%clear-lines! b start end)
  (let ([doc (buffers:document b)])
    (buffers:set-spans! (buffers:layer b %values) (document:line-start doc (document:line doc start)) (%line-end doc end) '())))

;; Line breaks added or taken at a line's start or end leave its text,
;; and so its hint.
(define (%after-edit b edit)
  (let* ([doc (buffers:document b)] [p (buffers:edit-start edit)]
         [removed (buffers:piece-text (buffers:edit-removed edit))] [inserted (buffers:piece-text (buffers:edit-inserted edit))]
         [end (fx+ p (string-length inserted))])
    (define (breaks? first?)
      (for-all (lambda (s) (or (string=? s "") (char=? #\newline (string-ref s (if first? 0 (fx- (string-length s) 1))))))
               (list removed inserted)))
    (unless (or (and (breaks? #t) (fx= end (%line-end doc end)))
                (and (breaks? #f) (let ([t (document:token doc (fx- p 1))]) (or (eqv? t #\newline) (not (char? t))))))
      (%clear-lines! b p end))))

(define (%show-values! c b version results range)
  (define (now p) (buffers:map-position b p version))
  (when (list? range)
    (let-values ([(s e) (lsp:range-bounds c b range version)])
      (when (and (now s) (now e)) (%clear-lines! b (now s) (now e)))))
  (for-each (lambda (g)
              (let*-values ([(s e) (lsp:range-bounds c b `(("start" ("line" . ,(car g)) ("character" . 0)) ("end" ("line" . ,(car g)) ("character" . 0))) version)]
                            [(s) (now s)])
                (when s
                  (%clear-lines! b s s)
                  (buffers:add-span! (buffers:layer b %values) s (%line-end (buffers:document b) s) `((after . ,(%value-datum (cdr g))))))))
            (%groups results)))

(define (%prefix? prefix s)
  (and (fx<= (string-length prefix) (string-length s)) (string=? prefix (substring s 0 (string-length prefix)))))

;; The comments are those Ion's own editors write: each value below its
;; line, replacing the comment an earlier evaluation left there, and a
;; blank line kept before the code that follows.
(define (%write-comments! b results)
  (undo:with-edit-group b
    (for-each
      (lambda (g)
        (let* ([doc (buffers:document b)] [lines (document:line doc (fx- (document:length doc) 1))] [line (fx+ (car g) 1)])
          (when (fx<= line lines)
            (let* ([text (lambda (l) (document:text doc (document:line-start doc l) (%line-end doc (document:line-start doc l))))]
                   [own (text line)]
                   [indent (substring own 0 (let loop ([i 0]) (if (and (fx< i (string-length own)) (memv (string-ref own i) '(#\space #\tab))) (loop (fx+ i 1)) i)))]
                   [last (let loop ([l line] [old? #f])
                           (if (and (fx< l lines)
                                    (let ([t (text (fx+ l 1))])
                                      (or (%prefix? (string-append indent ";; => ") t) (and old? (%prefix? (string-append indent ";;    ") t)))))
                               (loop (fx+ l 1) #t)
                               l))]
                   [comment (join (map (lambda (v) (string-append indent ";; => " (join (%lines v) (string-append "\n" indent ";;    "))))
                                        (cdr g))
                                   "\n")]
                   [new (string-append "\n" comment
                          (if (and (fx< last lines) (not (for-all (lambda (c) (memv c '(#\space #\tab))) (string->list (text (fx+ last 1))))))
                              "\n"
                              ""))]
                   [start (%line-end doc (document:line-start doc line))]
                   [end (%line-end doc (document:line-start doc last))])
              (unless (string=? new (document:text doc start end))
                (buffers:replace! b start end new))))))
      (%groups results))))

(define (%comment?) (if (commands:prefix-argument) (not (comment-values?)) (comment-values?)))

;; Evaluation runs as long as the user lets it; C-g cancels it. Results
;; are about the version evaluated, so comments are written only into
;; that text.
(define (%evaluate! who c b params)
  (let ([version (%ref params "textDocument" "version")] [comment? (%comment?)])
    (define (show! results range)
      (cond
        [(not comment?) (%show-values! c b version results range)]
        [(eqv? version (buffers:version b))
         (%show-values! c b version '#() range)
         (%write-comments! b results)]))
    (let ([answer (guard (e [(json-rpc-error? e)
                             (when (eqv? (json-rpc-error-code e) -32001)
                               (show! (%ref (json-rpc-error-data e) "results") #f)
                               (docs-at-point:ask-again))
                             (error who (condition-message e))])
                    (lsp:request c "ion/evaluate" params #f))])
      (when (and comment? (not (eqv? version (buffers:version b))))
        (error who "Ion evaluated an earlier version; the buffer was left unchanged"))
      (show! (%ref answer "results") (%ref answer "range"))
      (when (string? (%ref answer "value")) (ask:message (%ref answer "value")))
      ;; The session's values changed while point did not.
      (docs-at-point:ask-again))))

(define (%run who target)
  (let* ([view (views:command-view who)] [b (views:buffer view)] [c (%connection who b)] [place (target c b view)])
    (%evaluate! who c b `(("textDocument" ("uri" . ,(lsp:path->uri (files:path b))) ("version" . ,(buffers:version b))) ,@place))))

(define (%position c b view) (list (cons "position" (%ref (lsp:range c b (views:point view) (views:point view)) "start"))))

(define (%region who c b view)
  (let ([p (views:point view)] [m (views:mark view)])
    (unless (and m (not (fx= m p))) (error who "Select Ion code to evaluate"))
    (list (cons "range" (lsp:range c b (fxmin p m) (fxmax p m))))))

(commands:define-command (evaluate)
  "Evaluates the region, or the top-level form at point without one; each value shows as a hint at the end of its line and the last in the echo area, or with ion:comment-values? is written below its line as a ;; => comment, and C-u does the other."
  (%run 'ion:evaluate
    (lambda (c b view) (if (let ([m (views:mark view)]) (and m (not (fx= m (views:point view))))) (%region 'ion:evaluate c b view) (%position c b view)))))

(commands:define-command (evaluate-form)
  "Evaluates the top-level form at point, showing its values as ion:evaluate does."
  (%run 'ion:evaluate-form %position))

(commands:define-command (evaluate-region)
  "Evaluates the code in the region, showing its values as ion:evaluate does."
  (%run 'ion:evaluate-region (lambda (c b view) (%region 'ion:evaluate-region c b view))))

(commands:define-command (evaluate-buffer)
  "Evaluates the whole buffer, showing its values as ion:evaluate does."
  (%run 'ion:evaluate-buffer (lambda (c b view) '())))

;; A lens names the version it was made for, which the server refuses
;; once the buffer has changed.
(define (%lens c arguments)
  (let* ([params (and (vector? arguments) (fx> (vector-length arguments) 0) (vector-ref arguments 0))]
         [uri (%ref params "textDocument" "uri")]
         [b (and (string? uri) (fixnum? (%ref params "textDocument" "version")) (files:buffer-visiting (lsp:uri->path uri)))])
    (unless b (error 'ion "The lens names no buffer"))
    (%evaluate! 'ion c b params)))

;; Docs are asked for as point rests, so a server that cannot answer
;; gives none rather than a report each time.
(define (%describe-source view)
  (let* ([b (views:buffer view)] [c (and b (files:path b) (%connection-of b))])
    (and c
         (guard (e [(not (cancelled? e)) #f])
           (let* ([params (cons (cons "textDocument" (list (cons "uri" (lsp:path->uri (files:path b))))) (%position c b view))]
                  [ask (lambda (method) (guard (e [(not (cancelled? e)) #f]) (lsp:request c method params)))]
                  [result (ask "ion/describe")]
                  [contents (and (lsp:connection-capability c "hoverProvider")
                                 (not (enum-set-member? 'hover (lsp:ignored-capabilities)))
                                 (%ref (ask "textDocument/hover") "contents"))])
             (let-values ([(markdown echo)
                           (describe-docs (and (list? (%ref result "token")) result)
                             (if (string? contents) contents (%ref contents "value")))])
               (and markdown (docs-at-point:make-doc markdown (docs-at-point:doc-options [markdown] [echo echo])))))))))

(commands:define-command (describe)
  "Shows in *Docs* the docs of the command, package, binding or type at point, with the server's other docs there."
  (docs-at-point:ask-sources (views:command-view 'ion:describe)))

;; The names are asked for once a session for each program, and again once
;; its file changes, as a new release does.
(define %names-asked #f)

(define (%ion-output . arguments)
  (let* ([command (program)] [path (processes:program-path (car command))])
    (unless (and path (file-exists? path))
      (error 'ion:help (format "No Ion program ~a; ion:program names it" (car command))))
    ;; ion help also lists the modules of the folder it runs in, which would
    ;; be Tuna's own, and stale in the list kept; / has none.
    (let-values ([(status out err) (processes:run path (append (cdr command) arguments) #f
                                     (processes:options [directory "/"] [separate-stderr #t]))])
      (unless (eqv? status 0)
        (error 'ion:help (let ([said (%lines (utf8->string (if (fx= (bytevector-length err) 0) out err)))])
                           (format "ion help failed: ~a" (car said)))))
      (utf8->string out))))

(define (%program-state)
  (let* ([command (program)] [path (processes:program-path (car command))])
    (and path (file-exists? path)
         (let ([time (file-modification-time path)])
           (list command (host-real-path path) (time-second time) (time-nanosecond time))))))

(define (%names)
  (let ([state (%program-state)])
    (unless (and %names-asked (equal? state (car %names-asked)))
      (let ([output (%ion-output "help" "--json")])
        (set! %names-asked
          (cons state (guard (c [(not (cancelled? c)) (error 'ion:help "ion help gave no list of names")])
                        (name-candidates (string->json output)))))))
    (cdr %names-asked)))

(define (%name-at-point b p names)
  (let* ([doc (buffers:document b)] [start (document:line-start doc (document:line doc p))])
    (name-at (document:text doc start (%line-end doc p)) (fx- p start) names)))

(define (%read-name view)
  (let* ([names (%names)] [b (views:buffer view)]
         [default (and b (modes:derived? (modes:major-mode b) mode) (%name-at-point b (views:point view) names))]
         [name (ask:line-with-candidates (if default (format "Ion help (default ~a): " default) "Ion help: ") names default)])
    (when (string=? name "") (error 'ion:help "No name given"))
    name))

(commands:define-command (help [name (%read-name (views:command-view 'ion:help))])
  "Shows in *Docs* the docs of any name `ion help` knows, from the Ion program; the name at point is the default."
  (unless (string? name) (assertion-violation 'ion:help "not a string" name))
  (let* ([view (views:command-view 'ion:help)]
         [output (%ion-output "help" "--json" name)]
         [markdown (guard (c [(not (cancelled? c)) (error 'ion:help (format "ion help gave no docs of ~a" name))])
                     (entry-markdown name "" (string->json output) #f))])
    (docs-at-point:show view (list (docs-at-point:make-doc markdown (docs-at-point:doc-options [markdown] [echo #f]))))))

(define (%root who b)
  (let ([path (and b (files:path b))])
    (unless path (error who "The buffer visits no file"))
    (let ([project (projects:find (path-parent path))]) (and project (projects:root project)))))

;; A connection that failed or was lost released every buffer it served,
;; so each of the project's is served again, not only the current one.
(define (%serve! b)
  (let ([root (%root 'ion b)])
    (cond
      [(%connection-of b) => lsp:reconnect]
      [else
       (let ([all (filter (lambda (o) (and (files:path o) (modes:derived? (modes:major-mode o) mode))) (buffers:all))])
         (for-each
           (lambda (o project)
             (when (and (buffers:live? o) (equal? root (and project (projects:root project))))
               (lsp:attach! o server root)))
           all (projects:find (map (lambda (o) (path-parent (files:path o))) all))))])))

(define (%ask-port)
  (let ([n (string->number (ask:line "Trusted Ion live port on 127.0.0.1: "))])
    (unless (and (fixnum? n) (fx<= 1 n 65535)) (error 'ion:connect "Enter a port from 1 to 65535"))
    n))

(commands:define-command (connect [port (%ask-port)])
  "Serves the Ion buffers of the current buffer's project from the ion live listening on PORT of 127.0.0.1, until ion:disconnect; the server is sent their text, unsaved edits included."
  (unless (and (fixnum? port) (fx<= 1 port 65535)) (assertion-violation 'ion:connect "not a port from 1 to 65535" port))
  (let ([b (buffers:current)])
    (hashtable-set! %ports (%root 'ion:connect b) port)
    (%serve! b)))

(commands:define-command (disconnect)
  "Serves the current buffer's project from a local Ion server again; the ion live keeps running."
  (let* ([b (buffers:current)] [root (%root 'ion:disconnect b)])
    (unless (hashtable-contains? %ports root) (error 'ion:disconnect "Not connected to ion live"))
    (hashtable-delete! %ports root)
    (%serve! b)))

(commands:define-command (status)
  "Says the status of the ion live session serving the current buffer."
  (let ([c (%connection 'ion:status (buffers:current))])
    (unless (lsp:tcp-contact? (lsp:connection-contact c)) (error 'ion:status "Not connected to ion live; C-c M-c connects"))
    (ask:message (format "ion live ~a: ~a" (lsp:tcp-contact->string (lsp:connection-contact c)) (%status-words (lsp:request c "ion/status" '()))))))

;; version counts the session's evaluations and edit_ms is how long the
;; last took; the server's other fields are said by its own names.
(define (%status-words status)
  (join (map (lambda (field)
                (let ([key (car field)] [value (cdr field)])
                  (cond
                    [(equal? key "version") (format "~a evaluation~a" value (if (eqv? value 1) "" "s"))]
                    [(and (equal? key "edit_ms") (real? value)) (format "the last took ~,1f ms" value)]
                    [else (format "~a ~a" key (cond [(string? value) value] [(memv value '(null #())) "none"] [else (json->string value)]))])))
              (if (list? status) status '()))
         ", "))

;; The server gives each node's start and its text, cut at a line break or
;; 48 characters and then ending in …. A cut node in brackets or quotes
;; ends where they close, and any with its last child, as a statement
;; that only starts with a bracket does.
(define (%tree-node c b version ast)
  (define doc (buffers:document-at b version))
  (define (at line character)
    (let-values ([(start end) (let ([p `(("line" . ,line) ("character" . ,character))])
                                (lsp:range-bounds c b `(("start" . ,p) ("end" . ,p)) version))])
      start))
  (define (closing start text)
    (let* ([opening (if (%prefix? "#" text) 1 0)] [c (and (fx< opening (string-length text)) (string-ref text opening))]
           [l (and (memv c '(#\( #\[ #\{ #\" #\')) (fx= version (buffers:version b)) (syntax:lexeme-starting-at b (fx+ start opening)))]
           [last (and l (if (memv c '(#\" #\')) (and (not (syntax:lexeme-open-ended? l)) l) (syntax:match b l)))])
      (and last (syntax:lexeme-end last))))
  (define (cut? start text)
    (let ([last (fx- (string-length text) 1)])
      (and (fx>= last 0) (char=? (string-ref text last) #\…)
           (not (eqv? #\… (let ([p (fx+ start last)]) (and (fx< p (document:length doc)) (document:token doc p))))))))
  (let node ([n ast])
    (let* ([text (%ref n "text")] [start (at (%ref n "line") (%ref n "character"))] [children (map node (vector->list (%ref n "children")))]
           [end (if (cut? start text)
                    (let ([close (closing start text)] [last (and (pair? children) (syntax-tree:node-end (car (last-pair children))))])
                      (if (or close last) (fxmax (or close 0) (or last 0)) (%line-end doc start)))
                    (fx+ start (string-length text)))])
      (syntax-tree:make-node (%ref n "kind") start (fxmax start end) children))))

(define %server-trees
  (syntax-tree:make-source "Ion's language server"
    (lambda (b position)
      (let* ([c (%connection 'ion b)] [version (buffers:version b)]
             [result (lsp:request c "ion/describe" `(("textDocument" ("uri" . ,(lsp:path->uri (files:path b))))
                                                     ("position" . ,(%ref (lsp:range c b position position) "start"))))]
             [tree (%ref result "ast" "tree")])
        (and (list? tree) (buffers:document-at b version) (%tree-node c b version tree))))))
;; Keyed as %ports is, so files in no project share one choice.
(define %docs-hidden (make-hashtable equal-hash equal?))

;; What each view's folds of each buffer were brought to: shown, or
;; hidden at a version of the text, or stale once the buffer is served
;; anew. Each view has its own, since folds are a view's and views keep
;; them across restarts, which the choice does not outlast.
(define %docs-marks (make-ephemeron-eq-hashtable))

(define (%docs-mark v b)
  (let ([marks (eq-hashtable-ref %docs-marks v #f)])
    (and marks (eq-hashtable-ref marks b #f))))

(define (%set-docs-mark! v b mark)
  (let ([marks (or (eq-hashtable-ref %docs-marks v #f)
                   (let ([t (make-ephemeron-eq-hashtable)]) (eq-hashtable-set! %docs-marks v t) t))])
    (eq-hashtable-set! marks b mark)))

;; The folds of each view that edits reached since they were last matched
;; with the server's blocks: what they hide may be docs no more.
(define %docs-touched (make-ephemeron-eq-hashtable))

(define (%note-touched! v edit)
  (let* ([start (buffers:edit-start edit)]
         [end (fx+ start (string-length (buffers:piece-text (buffers:edit-inserted edit))))]
         [touched (eq-hashtable-ref %docs-touched v '())]
         [more (filter (lambda (f)
                         (and (fx<= (views:fold-start f) end) (fx<= start (views:fold-end f)) (not (memq f touched))))
                 (views:folds v))])
    (unless (null? more) (eq-hashtable-set! %docs-touched v (append more touched)))))

(define (%ion-file? b)
  (and (buffers:live? b) (files:path b) (modes:derived? (modes:major-mode b) mode)))

;; projects:find pauses and may run programs, too much for each scroll,
;; so a buffer's project is kept with the path it was found for.
(define %docs-roots (make-ephemeron-eq-hashtable))

(define (%docs-root b)
  (let ([path (files:path b)] [kept (eq-hashtable-ref %docs-roots b #f)])
    (if (and kept (string=? path (car kept)))
        (cdr kept)
        (let ([root (%root 'ion b)])
          (eq-hashtable-set! %docs-roots b (cons path root))
          root))))

;; The touched folds are opened where the server cannot say what they hide,
;; and the view is stale, so it hides them again once it can.
(define (%open-touched! v b)
  (let ([touched (eq-hashtable-ref %docs-touched v '())])
    (when (and (pair? touched) (memq v (views:showing b)))
      (eq-hashtable-delete! %docs-touched v)
      (views:replace-folds! v touched '())
      (%set-docs-mark! v b 'stale))))

;; The wait is lsp's before it sends changes, so typing asks once.
(define (%rematch-docs! v b)
  (timers:sleep (lsp:send-changes-delay))
  (when (and (%ion-file? b) (memq v (views:showing b)) (fixnum? (%docs-mark v b)))
    (let ([version (buffers:version b)])
      (if (guard (c [(not (cancelled? c)) (%open-touched! v b) (raise c)])
            (folding:refresh! b))
          ;; The choice may have changed while the server answered.
          (when (fixnum? (%docs-mark v b))
            (eq-hashtable-delete! %docs-touched v)
            (%set-docs-mark! v b version))
          (%open-touched! v b)))))

(define (%follow-docs! v b hide!)
  (when (and (%ion-file? b) (memq v (views:showing b)))
    (let ([root (%docs-root b)])
      (cond
        [(not (memq v (views:showing b))) (void)]
        [(hashtable-contains? %docs-hidden root)
         (let ([mark (%docs-mark v b)] [version (buffers:version b)])
           (cond
             [(eqv? mark version) (void)]
             [(fixnum? mark) (%rematch-docs! v b)]
             [(hide! v 'docs)
              (%set-docs-mark! v b version)
              ;; The choice may have changed while the server answered.
              (%follow-docs! v b hide!)]))]
        [(not (eq? (%docs-mark v b) 'shown))
         (folding:show-kind! v 'docs)
         (%set-docs-mark! v b 'shown)]))))

(define-record-type (%follow %make-follow %follow?)
  (sealed #t)
  (fields view buffer (mutable task) (mutable again?)))

;; A task that ended however it did, cancelled too, is under way no more.
(define %follows '())

(define (%follow-docs-soon! v b)
  (set! %follows (remp (lambda (f) (eq? (task-state (%follow-task f)) 'done)) %follows))
  (let ([under-way (find (lambda (f) (and (eq? (%follow-view f) v) (eq? (%follow-buffer f) b))) %follows)])
    (if under-way
        (%follow-again?-set! under-way #t)
        (let ([f (%make-follow v b #f #f)])
          (%follow-task-set! f
            (call-as-owner %self
              (lambda ()
                (spawn-task
                  (lambda (restore)
                    (let again ()
                      (%follow-again?-set! f #f)
                      ;; A connection that ends under the request is followed by
                      ;; the one that takes its place.
                      (guard (c [(not (cancelled? c)) (unless (jsonrpc:ended? c) (report c))])
                        ;; A place just jumped to in a file visited after the
                        ;; choice stays unfolded.
                        (%follow-docs! v b folding:hide-kind-sparing-cursors!))
                      (when (%follow-again? f) (again))))))))
          (set! %follows (cons f %follows))))))

(define (%follow-if-due v b)
  (when (and (%ion-file? b)
             (let ([kept (eq-hashtable-ref %docs-roots b #f)] [mark (%docs-mark v b)])
               (cond
                 [(not kept) (not (and (eq? mark 'shown) (zero? (hashtable-size %docs-hidden))))]
                 [(hashtable-contains? %docs-hidden (cdr kept)) (not (eqv? mark (buffers:version b)))]
                 [else (not (eq? mark 'shown))])))
    (%follow-docs-soon! v b)))

;; A view hiding docs must hear of a change to them from another view or
;; from disk, and one that could not hide, as of a text the server cannot
;; read, tries again as the text changes.
(define (%follow-edited b edit)
  (for-each (lambda (v)
              (when (fixnum? (%docs-mark v b)) (%note-touched! v edit))
              (%follow-if-due v b))
    (views:showing b)))

;; A server that starts serving a buffer knows its blocks anew.
(define (%follow-served b)
  (when (and (%ion-file? b) (%connection-of b))
    (for-each (lambda (v)
                (when (fixnum? (%docs-mark v b)) (%set-docs-mark! v b 'stale))
                (%follow-if-due v b))
      (views:showing b))))

;; A connection that was not ready when it took a buffer is once it says so.
(define (%follow-connected c)
  (for-each (lambda (b) (when (and (%ion-file? b) (memq c (lsp:buffer-connections b))) (%follow-served b)))
    (buffers:all)))

(commands:define-command (toggle-docs)
  "Hides the blocks of docs in the Ion buffers of the current buffer's project, each to its summary, or shows them again; buffers visited later follow until Tuna ends, and a block opened by hand stays open."
  (let* ([view (views:command-view 'ion:toggle-docs)] [b (views:buffer view)] [root (%root 'ion:toggle-docs b)]
         [hide? (not (hashtable-contains? %docs-hidden root))]
         [failed? #f])
    (when hide? (%connection 'ion:toggle-docs b))
    (if hide? (hashtable-set! %docs-hidden root #t) (hashtable-delete! %docs-hidden root))
    (for-each
      (lambda (o)
        (when (and (%ion-file? o) (equal? root (%docs-root o)))
          (for-each
            (lambda (v)
              (%set-docs-mark! v o #f)
              (guard (c [(not (cancelled? c)) (set! failed? #t) (unless (jsonrpc:ended? c) (report c))])
                (if hide?
                    (%follow-docs! v o folding:hide-kind!)
                    (begin (folding:show-kind! v 'docs) (%set-docs-mark! v o 'shown)))))
            (views:showing o))))
      ;; The buffer the command was given comes first, as it is looked at.
      (cons b (remq b (buffers:all))))
    (ask:message
      (cond
        ;; Another C-c C-t may have run while the server answered.
        [(not (hashtable-contains? %docs-hidden root)) "Docs are shown in this project"]
        [failed? "Docs are hidden in this project; Ion did not answer, so they fold as it does"]
        [(fixnum? (%docs-mark view b)) "Docs are hidden in this project"]
        [else "Docs are hidden in this project; they fold here once Ion can read this file"]))))

;; Indenting a region moves the lines above the one being indented, and
;; whether a line continues a statement is read from the columns as they
;; were written.
(define %written (make-thread-parameter #f))

(define (%written-document b)
  (let ([w (%written)])
    (if (and w (eq? (car w) b)) (cdr w) (buffers:document b))))

(define (%indenting-lines next b . range)
  (if (and (buffers:buffer? b) (modes:derived? (modes:major-mode b) mode))
      (parameterize ([%written (cons b (buffers:document b))])
        (apply next b range))
      (apply next b range)))

(define (%char doc p)
  (and (fx< -1 p (document:length doc))
       (let ([t (document:token doc p)]) (and (char? t) t))))

(define (%first doc line)
  (indentation:blanks-end doc (indentation:text-start doc line) (document:length doc)))

(define (%blank-line? doc line)
  (let ([c (%char doc (%first doc line))]) (or (not c) (char=? c #\newline))))

(define (%column b line) (indentation:column b (%first (buffers:document b) line)))

(define (%written-column b line)
  (let ([doc (%written-document b)])
    (document:column doc (%first doc line) (buffers:with-buffer b (views:tab-width)))))

(define (%class? lexeme class) (eq? (syntax:lexeme-class lexeme) class))

(define (%opening b p)
  (let ([openings (syntax:openings b p)])
    (and (pair? openings) (car (last-pair openings)))))

(define (%string-at b p)
  (let ([l (syntax:string-or-comment-at b p)])
    (and l (%class? l (syntax:class string)) l)))

(define (%closer? doc p) (and (memv (%char doc p) '(#\) #\] #\})) #t))

;; A { block holds statements; a #{ map, a list, a parameter list or a
;; group holds values, whose indentation says nothing.
(define (%brace? b open hash?)
  (let ([end (syntax:lexeme-end open)] [doc (buffers:document b)])
    (and (eqv? (%char doc (fx- end 1)) #\{) (eq? hash? (eqv? (%char doc (fx- end 2)) #\#)))))

(define (%block-opening? b open) (%brace? b open #f))

(define (%map-opening? b open) (%brace? b open #t))

;; The line a bracket opened on LINE is indented from: the one that starts
;; the outermost string or bracket open before LINE and closed by it, since
;; ) {, ' { and } else { go on with a statement that started above, and a
;; condition wrapped over several lines gives its block no depth of its own.
(define (%statement-line b line)
  (define doc (buffers:document b))
  (let up ([j line])
    (let ([s (indentation:text-start doc j)])
      (cond
        [(%string-at b s) => (lambda (l) (up (document:line doc (syntax:lexeme-start l))))]
        [else
         (let ([open (%opening b s)])
           (if (and open
                    (or (%closer? doc (%first doc j))
                        (let ([close (syntax:match b open)])
                          (and close (fx<= (document:line doc (syntax:lexeme-start close)) line)))))
               (up (document:line doc (syntax:lexeme-start open)))
               j))]))))

;; else and elseif are no commands, so a line starting with one continues
;; its if even where it was written as a statement of its own.
(define (%clause? doc p)
  (exists (lambda (word)
            (let ([end (fx+ p (string-length word))])
              (and (fx<= end (document:length doc))
                   (string=? word (document:text doc p end))
                   (memv (%char doc end) '(#f #\space #\newline #\{ #\()))))
    '("else" "elseif")))

;; Where to read the lines of the container from: past its opening
;; bracket, or at the top level the nearest line above LINE that starts a
;; statement in column 0, so a line costs its statement and not the file.
(define (%container-start b line open)
  (if open
      (syntax:lexeme-end open)
      (let ([doc (buffers:document b)])
        (let loop ([j (fx- line 1)])
          (if (fx< j 1)
              0
              (let ([s (indentation:text-start doc j)])
                (if (and (not (%blank-line? doc j)) (fx= (%written-column b j) 0)
                         (not (%string-at b s)) (not (%opening b s)))
                    s
                    (loop (fx- j 1)))))))))

;; Ion reads a line as going on with the statement above when it is
;; indented further than a line of the same block or top level above it,
;; comments included and blank lines not.
(define (%continues? b line open column)
  (and (fx> column 0)
       (let* ([doc (buffers:document b)] [from (%container-start b line open)])
         (let loop ([ls (syntax:lexemes b from (indentation:text-start doc line))] [depth 0])
           (and (pair? ls)
                (let* ([l (car ls)] [start (syntax:lexeme-start l)] [j (document:line doc start)])
                  (cond
                    [(%class? l (syntax:class close)) (loop (cdr ls) (fx- depth 1))]
                    [(and (fx= depth 0) (fx>= start from) (fx= start (%first doc j)) (fx< (%written-column b j) column)) #t]
                    [else (loop (cdr ls) (if (%class? l (syntax:class open)) (fx+ depth 1) depth))])))))))

;; A new line goes on where the line above continued a statement, unless
;; that line was a clause, after which the statement is most often done.
(define (%carries? b line open)
  (let ([doc (buffers:document b)])
    (and (fx> line 1) (not (%blank-line? doc (fx- line 1)))
         (let* ([above (%statement-line b (fx- line 1))]
                [s (indentation:text-start doc above)] [own (%opening b s)])
           (and (equal? (and own (syntax:lexeme-start own)) (and open (syntax:lexeme-start open)))
                (not (%clause? doc (%first doc above)))
                (%continues? b above open (%written-column b above)))))))

(define (%word doc p)
  (let loop ([q p])
    (if (let ([c (%char doc q)]) (and c (char-alphabetic? c)))
        (loop (fx+ q 1))
        (document:text doc p q))))

(define (%docs-block? b open)
  (and open (%block-opening? b open)
       (let ([doc (buffers:document b)] [start (syntax:lexeme-start open)])
         (or (string=? "doc" (%word doc (%first doc (%statement-line b (document:line doc start)))))
             (let skip ([p (syntax:lexeme-end open)])
               (let ([c (%char doc p)])
                 (if (memv c '(#\space #\newline)) (skip (fx+ p 1)) (eqv? c #\'))))))))

;; The docs a set, schema or doc block writes are Markdown that Ion's
;; formatter sets one level in, with the closing quote back at the
;; statement's column; any other string's lines align after its quote.
(define (%docs-string? b literal statement)
  (let* ([doc (buffers:document b)] [start (syntax:lexeme-start literal)] [end (syntax:lexeme-end literal)]
         [line (document:line doc start)] [word (%word doc (%first doc statement))])
    (define (followed?)
      (and (not (syntax:lexeme-open-ended? literal))
           (let ([p (indentation:blanks-end doc end (document:length doc))])
             (and (%char doc p) (not (memv (%char doc p) '(#\newline #\;)))))))
    (define (after-parameters?)
      (let ([before (document:text doc (%first doc line) (indentation:blanks-start doc 0 start))])
        (let ([n (string-length before)])
          (or (and (fx> n 0) (char=? (string-ref before (fx- n 1)) #\)))
              (let loop ([i 0])
                (and (fx< (fx+ i 1) n)
                     (or (and (char=? (string-ref before i) #\-) (char=? (string-ref before (fx+ i 1)) #\>))
                         (loop (fx+ i 1)))))))))
    (define (ends-line?)
      (let ([p (indentation:blanks-end doc (fx+ start 1) (document:length doc))])
        (memv (%char doc p) '(#f #\newline))))
    (cond
      [(member word '("set" "export")) (or (after-parameters?) (followed?))]
      [(string=? word "schema") #t]
      [(or (string=? word "text") (fx= start (%first doc line)))
       (and (ends-line?) (%docs-block? b (%opening b (indentation:text-start doc statement))))]
      [else #f])))

;; A '…' string's text loses the blanks up to the column after its quote,
;; so blanks past that are the string's own, and are kept relative to the
;; quote as the formatter keeps them. "…" and '''…''' keep every blank.
(define (%string-column b line literal)
  (let* ([doc (buffers:document b)] [start (syntax:lexeme-start literal)])
    (and (eqv? (%char doc start) #\')
         (not (and (eqv? (%char doc (fx+ start 1)) #\') (eqv? (%char doc (fx+ start 2)) #\')))
         (let* ([quote-line (document:line doc start)] [statement (%statement-line b quote-line)]
                [docs? (%docs-string? b literal statement)]
                [closing? (and (not (syntax:lexeme-open-ended? literal))
                               (fx= (%first doc line) (fx- (syntax:lexeme-end literal) 1)))])
           (if (and docs? closing?)
               (%column b statement)
               (let*-values
                   ([(base written-base)
                     (if docs?
                         (let ([step (indentation:step)])
                           (values (fx+ (%column b statement) step) (fx+ (%written-column b statement) step)))
                         (let ([quote-column (indentation:column b start)])
                           (values (fx+ quote-column 1)
                             (fx+ (%written-column b quote-line) (fx- quote-column (%column b quote-line)) 1))))])
                 (fx+ base (fxmax 0 (fx- (%written-column b line) written-base)))))))))

(define (%indentation-of b line)
  (let* ([doc (buffers:document b)] [s (indentation:text-start doc line)] [p (%first doc line)])
    (cond
      [(%string-at b s) => (lambda (literal) (%string-column b line literal))]
      [else
       (let ([open (%opening b s)])
         (if (%closer? doc p)
             (and open (%column b (%statement-line b (document:line doc (syntax:lexeme-start open)))))
             (let ([base (if open
                             (fx+ (%column b (%statement-line b (document:line doc (syntax:lexeme-start open))))
                                  (indentation:step))
                             0)])
               (cond
                 [(%value-follows? b line open base) (fx+ base (indentation:step))]
                 [(and (or (not open) (%block-opening? b open))
                       (or (%clause? doc p)
                           (%continues? b line open (%written-column b line))
                           (and (%blank-line? doc line) (%carries? b line open))))
                  (fx+ base (indentation:step))]
                 [else base]))))])))

(define (%words doc from to)
  (let ([text (document:text doc from to)])
    (let loop ([i (string-length text)] [end (string-length text)] [found '()])
      (let ([word (lambda () (if (fx< i end) (cons (substring text i end) found) found))])
        (cond
          [(fx= i 0) (word)]
          [(indentation:blank? (string-ref text (fx- i 1))) (loop (fx- i 1) (fx- i 1) (word))]
          [else (loop (fx- i 1) end found)])))))

(define (%set-without-value? words)
  (member (if (null? words) words (reverse (cdr (reverse words)))) '(("set") ("export" "set"))))

(define (%key? words)
  (and (fx= (length words) 1)
       ;; <name> is a flag, a key that takes no value.
       (not (char=? #\< (string-ref (car words) 0)))
       (not (exists (lambda (c) (memv c '(#\( #\) #\[ #\] #\{ #\} #\' #\" #\;))) (string->list (car words))))))

;; A line that is only a key waiting for its value, set NAME or a map's
;; key, has the value one step further in, as the formatter wraps it.
(define (%value-follows? b line open base)
  (let ([doc (buffers:document b)])
    (and (fx> line 1) (not (%blank-line? doc (fx- line 1)))
         (let* ([above (fx- line 1)] [s (indentation:text-start doc above)] [own (%opening b s)])
           (and (equal? (and own (syntax:lexeme-start own)) (and open (syntax:lexeme-start open)))
                (not (%string-at b s))
                (fx= (%column b above) base)
                (let* ([from (%first doc above)]
                       [words (%words doc from (let end ([p from]) (if (memv (%char doc p) '(#f #\newline)) p (end (fx+ p 1)))))])
                  (cond
                    [(or (not open) (%block-opening? b open)) (%set-without-value? words)]
                    [(%map-opening? b open) (%key? words)]
                    [else #f])))))))

;; The columns ion --format would give, read from the text alone, so an
;; unfinished file indents as a finished one does.
(define (%indenter b position)
  (buffers:with-buffer b
    (%indentation-of b (document:line (buffers:document b) position))))

;; A closing bracket typed at its line's start moves to its column, as
;; Ion reads a line after one left indented as part of its statement.
(define (%self-insert next n char)
  (next n char)
  (when (memv char '(#\) #\] #\}))
    (let* ([view (views:current)] [b (and view (views:buffer view))])
      (when (and b (modes:derived? (modes:major-mode b) mode) (buffers:with-buffer b (editing:electric-indent)))
        (for-each
          (lambda (c)
            (let* ([doc (buffers:document b)] [p (views:cursor-point c)] [line (document:line doc p)])
              (when (and (fx= (fx- p n) (%first doc line))
                         (not (syntax:string-or-comment-at b (fx- p 1))))
                (guard (e [(indentation:indenter-error? e) (void)])
                  (indentation:line! b p)))))
          (views:cursors view))))))

;; #( and #{ open Ion's parameter lists and maps, which a space would split.
(define (%space-before-pair? b p open)
  (not (and (member open '("(" "{")) (eqv? #\# (document:token (buffers:document b) (fx- p 1))))))

;; An Ion buffer is coloured by its server, so the highlighter colours only
;; Ion code shown elsewhere, such as in the docs.
(define (%highlight-input buffer language data)
  (if (modes:derived? (modes:major-mode buffer) mode) 'none 'code))

(jobs:define-worker (%highlighter input emit receive)
  (import (syntax-highlighting job) (ion highlight))
  (serve input emit receive make-highlight))

;; The server formats a save with 2 spaces whatever it is sent, and C-c C-f
;; sends the tab width.
(define (%set-up)
  (options:set-local! views:tab-width 2)
  (options:set-local! indentation:step 2)
  (hooks:add-local! buffers:after-edit %after-edit)
  (hooks:add-local! buffers:after-edit %follow-edited)
  (hooks:add-local! docs-at-point:sources %describe-source -10)
  (hooks:add-local! sexp:space-before-pair? %space-before-pair?))

(hooks:add! mode-hook %set-up)
(hooks:add! views:drawn-ranges-changed %follow-if-due)
(hooks:add! lsp:managed %follow-served)
(hooks:add! lsp:connected %follow-connected)
(hooks:add! syntax-tree:sources (lambda (b) (and (%connection-of b) %server-trees)) -10)
(hooks:add! lsp:managed (lambda (b) (when (modes:derived? (modes:major-mode b) mode) (syntax-tree:changed b))))

(tables:set! indentation:indenters mode %indenter)
(advice-add! indentation:lines! %indenting-lines)
(advice-add! editing:self-insert %self-insert)
(tables:set! syntax-highlighting:highlighters mode
  (syntax-highlighting:make-highlighter %highlighter (list syntax-highlighting:faces) %highlight-input))
(tables:set! lsp:language-servers "ion" (list server))
(tables:set! lsp:semantic-token-types "boolean" faces:constant)
(tables:set! lsp:semantic-token-types "escapeSequence" faces:string.escape)
(tables:set! lsp:semantic-token-types "punctuation" faces:punctuation)
(tables:set! lsp:commands "ion.evaluateAll" %lens)
(tables:set! lsp:commands "ion.evaluateForm" %lens)

(keys:bind! keymap "C-c C-c" evaluate)
(keys:bind! keymap "C-c C-e" evaluate-form)
(keys:bind! keymap "C-c C-r" evaluate-region)
(keys:bind! keymap "C-c C-k" evaluate-buffer)
(keys:bind! keymap "C-c C-d" describe)
(keys:bind! keymap "C-c C-a" help)
(keys:bind! keymap "C-c C-f" lsp:format-buffer)
(keys:bind! keymap "C-c C-t" toggle-docs)
(keys:bind! keymap "C-c M-c" connect)
(keys:bind! keymap "C-c C-q" disconnect)
(tables:set! commands:command-modes status (list mode))
(tables:set! commands:command-modes toggle-docs (list mode))
(tables:set! commands:command-modes connect #t)
(tables:set! commands:command-modes help #t)
