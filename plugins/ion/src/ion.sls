#!tuna
(plugin ion)
(import (lsp) (languages) (modes) (prog) (projects) (files) (buffers) (document) (views) (commands) (keys) (ask) (faces)
        (undo) (docs-at-point) (sexp) (jsonrpc) (syntax) (syntax-tree) (haml) (hooks) (options) (tables)
        (only (json-rpc) json-rpc-error? json-rpc-error-code json-rpc-error-data) (only (json) json->string) (ion describe))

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
  (strings ("'" "'" word-start) ("\"" "\"" (escape #\\) word-start))
  (brackets ("(" ")") ("[" "]") ("{" "}"))
  (symbol-characters "$#&?!-_.=<>+*/%:@^~|,`"))

(options:define-option program '("ion")
  (lambda (v) (and (list? v) (pair? v) (for-all (lambda (s) (and (string? s) (fx> (string-length s) 0))) v)))
  "The Ion program, with any arguments it takes first; editor follows them.")

(options:define-option comment-values? #f boolean?
  "Whether an evaluation writes each value below its line as a ;; => comment, rather than show it as a hint; C-u does the other.")

(options:define-option format-on-save? #t boolean?
  "Whether saving an Ion buffer formats it through its server first; a missing, slow or failing server leaves the text as it is.")

;; A live port is kept only for the session, per root as lsp keys its
;; connections, #f for files in no project.
(define %ports (make-hashtable equal-hash equal?))

(define (%contact root)
  (let ([port (hashtable-ref %ports root #f)])
    (if port (lsp:make-tcp-contact "127.0.0.1" port) (append (program) '("editor")))))

(lsp:define-server server %contact
  (initialization-options '(("ionPassive" . #t) ("ionInteractive" . #t))))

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
                               (show! (%ref (json-rpc-error-data e) "results") #f))
                             (error who (condition-message e))])
                    (lsp:request c "ion/evaluate" params #f))])
      (when (and comment? (not (eqv? version (buffers:version b))))
        (error who "Ion evaluated an earlier version; the buffer was left unchanged"))
      (show! (%ref answer "results") (%ref answer "range"))
      (when (string? (%ref answer "value")) (ask:message (%ref answer "value"))))))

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
           (let ([result (lsp:request c "ion/describe" (cons (cons "textDocument" (list (cons "uri" (lsp:path->uri (files:path b))))) (%position c b view)))])
             (and (list? (%ref result "token"))
                  (docs-at-point:make-doc (describe-markdown result)
                    (docs-at-point:doc-options [markdown] [echo #f] [thing (format "~a ~a" (%ref result "token" "kind") (%ref result "token" "text"))]))))))))

(commands:define-command (describe)
  "Shows in *Docs* the docs of the command, package, binding or type at point, with the server's other docs there."
  (docs-at-point:ask-sources (views:command-view 'ion:describe)))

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

;; A save waits for its formatting, so a server that is slow to answer
;; is given a second and the text saved as it is.
(define (%format-before-save b)
  (let ([c (%connection-of b)])
    (when (and (format-on-save?) c (lsp:connection-capability c "documentFormattingProvider"))
      (guard (e [(not (cancelled? e))
                 (ask:message (string-append "Ion formatting failed: " (if (message-condition? e) (condition-message e) "error")))])
        (options:with ([jsonrpc:request-timeout 1]) (lsp:format-buffer b))))))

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
;; #( and #{ open Ion's parameter lists and maps, which a space would split.
(define (%space-before-pair? b p open)
  (not (and (member open '("(" "{")) (eqv? #\# (document:token (buffers:document b) (fx- p 1))))))

;; Ion's formatter indents a continued statement by the tab size it is
;; sent, and Ion's own editors send 4.
(define (%set-up)
  (options:set-local! views:tab-width 4)
  (hooks:add-local! buffers:after-edit %after-edit)
  (hooks:add-local! files:before-save %format-before-save)
  (hooks:add-local! docs-at-point:sources %describe-source)
  (hooks:add-local! sexp:space-before-pair? %space-before-pair?))

(hooks:add! mode-hook %set-up)
(hooks:add! syntax-tree:sources (lambda (b) (and (%connection-of b) %server-trees)) -10)
(hooks:add! lsp:managed (lambda (b) (when (modes:derived? (modes:major-mode b) mode) (syntax-tree:changed b))))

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
(keys:bind! keymap "C-c C-f" lsp:format-buffer)
(keys:bind! keymap "C-c M-c" connect)
(keys:bind! keymap "C-c C-q" disconnect)
(tables:set! commands:command-modes status (list mode))
(tables:set! commands:command-modes connect #t)
