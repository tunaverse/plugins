#!tuna
(plugin (database form))
(import (buffers) (document) (views) (layout) (editing) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (files) (ask) (icons) (ui) (haml) (web) (text)
        (database shown) (database settings) (database settings-text) (database driver) (database definitions) (database connections) (database session) (database reach) (database look) (database structure) (database connecting))

(define %self (current-owner))

(tables:define-table keymap "Keys in the form of a connection.")
(tables:define-table choice-keymap "Clicks on one of several choices.")
(hooks:define-hook mode-hook "Called in the form of a connection when its mode is set.")
(modes:define-major-mode mode (lighter "Connection") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; choices maps each question with a few answers to the one chosen. old is
;; the definition being changed, or #f. result is what the last test or
;; save came to: #f, or a list of ok, wait or bad and a text. login is
;; what the last URL read gave, the only password a form has. url is that
;; URL as it is shown, and refusal why it was not taken, or #f.
(define-record-type (%form %make-form form?) (sealed #t) (fields buffer old (mutable choices) (mutable result) (mutable login) (mutable url) (mutable refusal)))

(define %forms (make-ephemeron-eq-hashtable))
(define (in view) (and view (views:buffer view) (eq-hashtable-ref %forms (views:buffer view) #f)))
(define (%here who) (or (in (views:current)) (error who "Not in the form of a connection")))

(define (%choice form name) (cdr (assq name (%form-choices form))))

;;; What it is made of

;; What is copied from a terminal often ends its line, so a line's end is let
;; in and then taken out.
(define (%one-line? node edit)
  (if (exists (lambda (c) (memv c '(#\newline #\return #\tab))) (string->list (%without-end (document:text (buffers:piece-document (buffers:edit-inserted edit))))))
      "A field holds one line"
      #t))

(define (%line-end? c) (memv c '(#\newline #\return)))
(define (%without-end s) (let loop ([n (string-length s)]) (if (and (fx> n 0) (%line-end? (string-ref s (fx- n 1)))) (loop (fx- n 1)) (substring s 0 n))))

(define (%fixed node edit) "Text goes in the fields")

(define (%current? node view) (let ([p (views:point view)]) (and (fx< (document:node-start node) p) (fx<= p (fx- (document:node-end node) 1)))))

(define (%draw-page node view) (haml (:div.database-form (views:draw-children view node))))
(define (%draw-title node view) (haml (:h1 (views:draw-children view node))))
(define (%draw-entry node view)
  (haml (:div.database-entry (:span (document:node-attribute node 'label)) (:span.database-inputs (views:draw-children view node))
          (when (document:node-attribute node 'told) (:span.database-hint (document:node-attribute node 'told))))))
(define (%draw-input node view)
  (let ([hint (document:node-attribute node 'hint)] [empty? (fx= 2 (fx- (document:node-end node) (document:node-start node)))])
    (haml
      (:span.database-question
        (when (document:node-attribute node 'before) (:span.database-muted (document:node-attribute node 'before)))
        (:span.database-input ([aria-current (and (%current? node view) "true")] [aria-label (symbol->string (document:node-attribute node 'name))]
                               [style "--database-input-size:" (document:node-attribute node 'size)])
          (views:draw-children view node)
          (when (and empty? hint) (:span.database-input-hint hint)))))))
(define (%draw-choices node view)
  (let* ([form (in view)] [name (document:node-attribute node 'name)] [now (and form (%choice form name))] [told (and form (%told-instead form name))])
    (haml (:span.database-choices ([aria-current (and (%current-atom? node view) "true")])
            (if told
                (haml (:span.database-told told))
                (map (lambda (c)
                       (haml (:button.database-choice ([type "button"] [tabindex "-1"] [aria-pressed (if (eq? now (car c)) "true" "false")]
                                                       [data-tuna-at (views:keymap-mark choice-keymap (symbol->string (or (car c) 'none)))])
                               (cdr c))))
                     (document:node-attribute node 'of)))))))

;; libpq asks a server for encryption over the network and nowhere else,
;; so there is nothing to choose where it does not.
(define (%told-instead form name)
  (and (eq? name 'encryption)
       (let* ([values (%all-values form)] [host (or (%given values 'host) "")])
         (case (%choice form 'way)
           [(ssh)
            (let ([bastion (or (%given values 'ssh) "the SSH host")])
              (string-append "The tunnel carries it to " bastion ", encrypted by ssh."
                (if (or (string=? host "") (database/connections:itself? host)) "" (format " From there to ~a it is not encrypted." host))))]
           [(direct) (and (local-sockets? host) "The server is on this computer, and is reached by a socket and not the network.")]
           [else #f]))))
(define (%current-atom? node view) (fx= (views:point view) (document:node-start node)))
(define (%draw-end node view)
  (let* ([form (in view)] [result (and form (%form-result form))])
    (haml
      (:div.database-buttons
        (database/look:button save "Save and connect" "C-c C-c" "Save the connection and connect  C-c C-c" "database-primary")
        (database/look:button test "Test" "C-c C-t" "Try to connect  C-c C-t")
        (database/look:button cancel "Cancel" "C-c C-k" "Leave the form  C-c C-k"))
      (when result
        (:div.database-form-result ([data-state (symbol->string (car result))])
          (case (car result) [(ok) (icons:icon 'check "done")] [(bad) (icons:icon 'error "failed")] [else ""]) (:span (cadr result)))))))

(buffers:define-kind %page (content nodes) (consent %fixed) (draw %draw-page))
(buffers:define-kind %title (consent %fixed) (stops none) (draw %draw-title))
(buffers:define-kind %entry (whole) (consent %fixed) (stops children) (draw %draw-entry))
(buffers:define-kind %input (inline) (isolating) (consent %one-line?) (draw %draw-input))
(buffers:define-kind %choices (content atom) (inline) (draw %draw-choices))
(buffers:define-kind %end (content atom) (stops none) (draw %draw-end))

(define (%field name size hint text . before) (%input (list (cons 'key name) (cons 'name name) (cons 'size size) (cons 'hint hint) (cons 'before (and (pair? before) (car before)))) text))
(define (%row key label told . contents) (apply %entry (list (cons 'key key) (cons 'label label) (cons 'told told)) (append contents (list "\n"))))
(define (%one-of name . choices) (%choices (list (cons 'key name) (cons 'name name) (cons 'of choices))))

(define %container-hint
  (string-append "A container on this computer, of Docker or Podman. Its address is looked up each time, so it may change."
    (if (memq (machine-type) '(ta6osx tarm64osx))
        " On a Mac, Docker Desktop and Podman keep that address to their own virtual machine: publish the container's port and connect directly to this computer."
        "")))

(define %encryptions '((prefer . "When offered") (disable . "Off") (require . "Required") (verify-full . "Required, server verified")))

(define (%datums form values)
  (define (v name) (cond [(assq name values) => cdr] [else ""]))
  (define kind (%choice form 'kind))
  (define way (%choice form 'way))
  (append
    (list (%title '((key . title)) (if (%form-old form) (string-append "Change " (database/definitions:name (%form-old form))) "New connection") "\n")
          (%row 'kind "Kind" #f (%one-of 'kind '(postgres . "PostgreSQL") '(sqlite . "SQLite file"))))
    (if (eq? kind 'sqlite)
        (list (%row 'path "File" "The file that holds the database. Visiting one with C-x C-f adds it too." (%field 'path "28rem" "~/shop.db" (v 'path))))
        (list (%row 'url "URL" "Paste one to fill in what is below. What is shown here is all that counts: PG* variables fill in a new form, and nothing after."
                (%field 'url "30rem" "postgresql://user@host/database" (v 'url)))))
    (list (%row 'name "Name" #f (%field 'name "12rem" #f (v 'name))))
    (if (eq? kind 'sqlite)
        '()
        (append
          (list (%row 'way "Connect" #f (%one-of 'way '(direct . "Directly") '(ssh . "Through SSH") '(container . "To a container"))))
          (case way
            [(ssh) (list (%row 'ssh "SSH host" "Any name ssh knows, with ~/.ssh/config and its agent: ssh itself makes the tunnel. The host below is as that machine sees it."
                           (%field 'ssh "18rem" "user@host" (v 'ssh))))]
            [(container) (list (%row 'container "Container" %container-hint (%field 'container "18rem" "its name" (v 'container))))]
            [else '()])
          (list
            (if (eq? way 'container)
                (%row 'port "Port" #f (%field 'port "4.5rem" "5432" (v 'port)))
                (%row 'host "Host" #f (%field 'host "18rem" "this computer" (v 'host))
                  ;; Else the end of one field and the start of the next
                  ;; are one place, and typing goes to the wrong one.
                  " "
                  (%field 'port "4.5rem" "5432" (v 'port) "port")))
            (%row 'dbname "Database" #f (%field 'dbname "12rem" "the user's name" (v 'dbname)))
            (%row 'user "User" #f (%field 'user "12rem" "your own name" (v 'user))))
          (list
            (%row 'password "Password"
              (case (%choice form 'password)
                [(kept) "It is asked for when Tuna connects first, and kept in a file only you can read."]
                [(file) "Looked up in .pgpass by the host, port, database and user shown here, and asked for where it has none."]
                [else #f])
              (%one-of 'password '(ask . "Ask when connecting") '(file . "From .pgpass") '(kept . "Keep it in Tuna"))))
          (list (%row 'encryption "Encryption" #f (apply %one-of 'encryption %encryptions)))
          (if (%given values 'others)
              (list (%row 'others "Other settings" #f (%field 'others "30rem" "name=value" (v 'others))))
              '())))
    (list (%row 'environment "Environment"
            "Production opens read-only and is marked on every buffer. Read-only guards against mistakes. It does not stop someone hostile: only the rights the server gives this user do."
            (%one-of 'environment '(#f . "None") '(development . "Development") '(staging . "Staging") '(production . "Production")))
          (%end '((key . end))))))

;;; Reading the fields

(define (%nodes form)
  (let ([found '()])
    (let walk ([node (document:token (buffers:document (%form-buffer form)) 0)])
      (document:for-each-child node (document:node-start node) (document:node-end node)
        (lambda (child at)
          (when (document:node? child)
            (cond
              [(document:node-attribute child 'name #f) (set! found (cons child found))]
              [(not (document:atom? child)) (walk child)])))))
    (reverse found)))

(define (%input? n) (not (document:atom? n)))

(define (%text-in n) (document:text (document:node-document n) (fx+ (document:node-start n) 1) (fx- (document:node-end n) 1)))

(define (%values form)
  (map (lambda (n) (cons (document:node-attribute n 'name) (%text-in n))) (filter %input? (%nodes form))))

(define (%merged new old) (append new (remp (lambda (p) (assq (car p) new)) old)))

;; Every field ever typed in is kept, so one that a choice takes away has
;; its text again when it comes back.
(define %kept (make-ephemeron-eq-hashtable))
(define (%all-values form) (%merged (%values form) (eq-hashtable-ref %kept form '())))

;; Undoing is for what was typed: it cannot take back a choice, which is no
;; text.
(define (%write! form values)
  (eq-hashtable-set! %kept form values)
  (buffers:with-silent-edits (%form-buffer form)
    (buffers:reconcile! (%form-buffer form) (document:token (buffers:document (%form-buffer form)) 0) (%datums form values))))

(define (%go-to! form view name)
  (let ([n (find (lambda (n) (eq? name (document:node-attribute n 'name))) (%nodes form))])
    (when n
      (views:set-point! view (if (%input? n) (fx- (document:node-end n) 1) (document:node-start n)))
      (views:set-mark! view
        (and (eq? name 'name) (not (string=? "" (%text-in n))) (equal? (%text-in n) (eq-hashtable-ref %offered-names form #f))
             (fx+ (document:node-start n) 1))))))

(define (%place-now form view)
  (and view (%place-at form (views:point view))))

(define (%place-at form p)
  (let loop ([nodes (%nodes form)] [i 0])
    (cond [(null? nodes) #f] [(and (fx<= (document:node-start (car nodes)) p) (fx< p (document:node-end (car nodes)))) i] [else (loop (cdr nodes) (fx+ i 1))])))

(define (%trimmed s)
  (let* ([chars (string->list s)] [strip (lambda (l) (let loop ([l l]) (if (and (pair? l) (char-whitespace? (car l))) (loop (cdr l)) l)))]) (list->string (reverse (strip (reverse (strip chars)))))))

(define (%given values name) (let ([v (assq name values)]) (and v (let ([s (%trimmed (cdr v))]) (and (not (string=? s "")) s)))))

(define %own-fields '("host" "port" "dbname" "user" "sslmode"))

(define (%settings-of form values way)
  (let ([others (read-settings (or (%given values 'others) ""))])
    (for-each
      (lambda (s) (when (or (member (car s) %own-fields) (secret-setting? (car s))) (error 'database (format "~a cannot be among the other settings" (car s)))))
      others)
    (append
      (filter cdr
        (list (cons "host" (and (not (eq? way 'container)) (%given values 'host))) (cons "port" (%given values 'port))
              (cons "dbname" (%given values 'dbname)) (cons "user" (%given values 'user))
              (cons "sslmode" (if (eq? way 'ssh) "disable" (symbol->string (%choice form 'encryption))))))
      others)))

(define (%definition-of form trying?)
  (define values (%all-values form))
  (define (need name what) (or (%given values name) (begin (%go-to! form (views:current) name) (error 'database/form (string-append what " is missing")))))
  (let* ([kind (%choice form 'kind)] [name (if trying? "a connection being tried" (need 'name "The name"))] [problem (database/definitions:name-problem name)])
    (when problem (%go-to! form (views:current) 'name) (error 'database/form problem))
    (when (and (database/definitions:named name) (not (and (%form-old form) (string=? name (database/definitions:name (%form-old form))))))
      (%go-to! form (views:current) 'name)
      (error 'database/form (format "There is a connection ~a already" name)))
    (if (eq? kind 'sqlite)
        (let ([path (files:expanded-path (need 'path "The file"))])
          (unless (file-regular? path) (%go-to! form (views:current) 'path) (error 'database/form (format "There is no file ~a" path)))
          (database/definitions:make name 'sqlite (list (cons "path" path)) 'direct (%choice form 'environment) 'ask))
        (let* ([way (%choice form 'way)] [settings (%settings-of form values way)])
          (database/definitions:check-settings settings)
          (database/definitions:make name 'postgres settings
            (case way [(ssh) (list 'ssh (need 'ssh "The SSH host"))] [(container) (list 'container (need 'container "The container's name"))] [else 'direct])
            (%choice form 'environment) (%choice form 'password))))))

;;; A URL fills in the rest

(define (%choose! form name v) (%form-choices-set! form (map (lambda (c) (if (eq? name (car c)) (cons name v) c)) (%form-choices form))))

(define (%password-for form d)
  (let ([l (%form-login form)]) (and l (database/definitions:password-for l (database/definitions:identity d)))))

(define (%filled! form values settings)
  (define (s name) (or (setting-of settings name) ""))
  (define others (remp (lambda (s) (member (car s) %own-fields)) settings))
  (%choose! form 'encryption
    (case (string->symbol (s "sslmode"))
      [(disable) 'disable] [(require) 'require] [(allow prefer) 'prefer]
      ;; The form has no weaker name for a server that is to prove itself.
      [(verify-ca verify-full) 'verify-full]
      ;; None given is no wish to go without, and such a certificate is of
      ;; no use otherwise.
      [else (let ([now (%choice form 'encryption)]) (cond [(string=? "system" (s "sslrootcert")) 'verify-full] [(eq? now 'disable) 'prefer] [else now]))]))
  (%merged (list (cons 'host (s "host")) (cons 'port (s "port")) (cons 'dbname (s "dbname")) (cons 'user (s "user")) (cons 'others (settings-text others))) values))

;; A password goes from the field as soon as it is read, and from a URL
;; that is refused too: nobody should see it there. A URL or a password
;; setting in any other field was meant for this one.
(define (%take-url! form view)
  (let* ([values (%all-values form)] [place (%place-now form view)]
         [astray (find (lambda (v) (and (not (eq? 'url (car v))) (%holds-secret? (cdr v)))) values)]
         [values (if astray (%merged (list (cons 'url (cdr astray)) (cons (car astray) "")) values) values)] [url (%given values 'url)])
    (when (or astray (not (equal? url (%form-url form))))
      (%form-refusal-set! form #f)
      (%form-url-set! form url)
      (when url
        (guard (c [(and (message-condition? c) (not (cancelled? c)))
                   (let ([shown (database/definitions:shown-refused-url url)])
                     (%form-refusal-set! form (condition-text c))
                     (%form-result-set! form (list 'bad (condition-text c)))
                     (%form-url-set! form shown)
                     (%write! form (%merged (list (cons 'url shown)) values)))])
          (let-values ([(settings password) (database/definitions:read-url url)])
            (when password (%choose! form 'password 'kept))
            (%form-result-set! form #f)
            (let* ([shown (database/definitions:shown-url url)] [given (%given values 'name)] [of (lambda (name) (or (setting-of settings name) ""))]
                   [name (%free-name (if (string=? "" (of "dbname")) (of "host") (of "dbname")) (of "host"))]
                   [values (%merged (list (cons 'url shown) (cons 'name (or given name))) (%filled! form values settings))])
              (unless given (eq-hashtable-set! %offered-names form name))
              (%form-url-set! form shown)
              ;; The URL names a server as this computer sees it, whatever
              ;; way is chosen.
              (%form-login-set! form
                (and password
                     (database/definitions:login (server-identity (connection-settings (%settings-of form values 'direct)) 'direct) password)))
              (%write! form values))))
        (%restore-place! form view place)))))

(define (%holds-secret? text)
  (let* ([text (string-downcase text)] [n (string-length text)])
    (define (at? part i) (and (fx<= (fx+ i (string-length part)) n) (string=? part (substring text i (fx+ i (string-length part))))))
    (define (assigned? i) (and (fx< i n) (or (char=? #\= (string-ref text i)) (and (char-whitespace? (string-ref text i)) (assigned? (fx+ i 1))))))
    (let loop ([i 0])
      (and (fx< i n)
           (or (at? "://" i)
               (exists (lambda (name) (and (at? name i) (assigned? (fx+ i (string-length name))))) secret-settings)
               (loop (fx+ i 1)))))))

(define (%take-form! form view)
  (%take-url! form view)
  (when (%form-refusal form)
    (%go-to! form view 'url)
    (error 'database/form (%form-refusal form))))

(define %offered-names (make-ephemeron-eq-hashtable))

(define (%free-name name host)
  (cond [(not (database/definitions:named name)) name] [(string=? host "") ""] [(not (database/definitions:named (string-append name " at " host))) (string-append name " at " host)] [else ""]))

(define (%restore-place! form view place)
  (when place (let ([nodes (%nodes form)]) (when (fx< place (length nodes)) (%go-to! form view (document:node-attribute (list-ref nodes place) 'name))))))

;;; Moving and choosing

(define (%move! who n)
  (let* ([form (%here who)] [view (views:current)] [at (%place-now form view)])
    (%take-url! form view)
    (let* ([nodes (%nodes form)] [k (length nodes)] [to (list-ref nodes (fxmodulo (fx+ (or at 0) n) k))])
      (%go-to! form view (document:node-attribute to 'name)))))

(commands:define-command (next-field) "Goes to the next field or choice." (%move! 'database/form:next-field 1))
(commands:define-command (previous-field) "Goes to the field or choice before." (%move! 'database/form:previous-field -1))

(define (%to-edge! who edge fallback)
  (let* ([form (%here who)] [view (views:current)] [at (%place-now form view)] [n (and at (list-ref (%nodes form) at))])
    (if (and n (%input? n)) (views:set-point! view (edge n)) (fallback))))

(commands:define-command (beginning-of-field) "Goes to the start of the field."
  (%to-edge! 'database/form:beginning-of-field (lambda (n) (fx+ (document:node-start n) 1)) (lambda () (commands:run editing:move-beginning-of-line))))
(commands:define-command (end-of-field) "Goes to the end of the field."
  (%to-edge! 'database/form:end-of-field (lambda (n) (fx- (document:node-end n) 1)) (lambda () (commands:run editing:move-end-of-line))))

(define (%choose-in-place! form view name v)
  (%take-url! form view)
  (%choose! form name v)
  (%form-result-set! form #f)
  (%write! form (%all-values form))
  (%go-to! form view name))

(define (%choice-here form view) (let* ([at (%place-now form view)] [n (and at (list-ref (%nodes form) at))]) (and n (document:atom? n) n)))

(define (%step-choice! who by fallback)
  (let* ([form (%here who)] [view (views:current)] [n (%choice-here form view)])
    (cond
      [(not n) (fallback)]
      [(%told-instead form (document:node-attribute n 'name)) => (lambda (told) (error who told))]
      [else
        (let* ([of (map car (document:node-attribute n 'of))] [name (document:node-attribute n 'name)] [now (%choice form name)]
               [i (let loop ([l of] [i 0]) (if (or (null? l) (eq? now (car l))) i (loop (cdr l) (fx+ i 1))))])
          (%choose-in-place! form view name (list-ref of (fxmodulo (fx+ i by) (length of)))))])))

(commands:define-command (choose-next) "On choices, chooses the one after; in a field, goes a letter on." (%step-choice! 'database/form:choose-next 1 (lambda () (commands:run editing:forward-char))))
(commands:define-command (choose-previous) "On choices, chooses the one before; in a field, goes a letter back." (%step-choice! 'database/form:choose-previous -1 (lambda () (commands:run editing:backward-char))))
(commands:define-command (choose-or-type) "On choices, chooses the one after; in a field, types a space." (%step-choice! 'database/form:choose-or-type 1 (lambda () (commands:run editing:self-insert))))

(commands:define-command (choose-clicked [event (keys:command-event)])
  "Chooses the choice clicked."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [form (in view)] [node (views:posn-node posn)])
    (layout:select! view)
    (when form
      (let ([v (string->symbol (views:posn-part posn))]) (%choose-in-place! form view (document:node-attribute node 'name) (if (eq? v 'none) #f v))))))

(commands:define-command (select-place [event (keys:command-event)])
  "Selects the view clicked and goes to the field clicked."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [form (in view)])
    (layout:select! view)
    (when (and form (views:posn-point posn))
      (%take-url! form view)
      (views:set-point! view (views:posn-point posn)))))

;; A URL is read as it is pasted, and one typed as soon as point is out of
;; its field, so that no password waits in the form.
(define (%read-urls! command)
  (let ([selected (layout:selected-view)])
    (vector-for-each
      (lambda (form)
        (when (buffers:live? (%form-buffer form))
          (let ([view (find (lambda (v) (eq? v selected)) (views:showing (%form-buffer form)))])
            (when (or (not view) (memq command (list editing:paste editing:yank editing:yank-pop)) (not (%typing? form view)))
              (when (exists (lambda (v) (exists %line-end? (string->list (cdr v)))) (%values form))
                (%write! form (map (lambda (v) (cons (car v) (list->string (remp %line-end? (string->list (cdr v)))))) (%all-values form))))
              (%take-url! form view)))))
      (hashtable-values %forms))))

(define (%typing? form view)
  (let* ([at (%place-now form view)] [n (and at (list-ref (%nodes form) at))])
    (and n (%input? n) (or (eq? 'url (document:node-attribute n 'name)) (%holds-secret? (%text-in n))))))

;;; Testing and saving

(define (%about-text d about)
  (define (of key) (cond [(assq key about) => cdr] [else #f]))
  (string-append (if (eq? 'sqlite (database/definitions:kind d)) "SQLite " "PostgreSQL ") (or (of 'version) "") " answered"))

(commands:define-command (test)
  "Tries to connect with what the form says, and says what came of it."
  (let* ([form (%here 'database/form:test)] [view (views:current)])
    (%take-form! form view)
    (let* ([d (%definition-of form #t)] [start (current-time 'time-utc)])
      (%form-result-set! form (list 'wait (string-append "Connecting to " (database/look:host-text d) "…")))
      (let ([c (database/connections:open-apart d (%form-login form))])
        (define (close!) (database/connections:close-apart! c))
        (guard (x [#t (close!)
                      (let ([x (if (and (cancelled? x) (condition? (cancelled-reason x))) (cancelled-reason x) x)])
                        (%form-result-set! form (if (cancelled? x) (list 'bad "Stopped") (list 'bad (database/look:failure-text x)))))
                      (when (cancelled? x) (raise x))])
          (let ([about (database/session:call (database/connections:lookups c) #f (lambda (link tell) (link-about link)))])
            (%form-result-set! form
              (list 'ok (format "~a in ~a~a" (%about-text d about) (database/look:milliseconds-text (database/look:seconds-since start)) (%way-text d about))))
            (close!)))))))

(hooks:define-hook renamed "Called with the old and the new name of a connection that was given another, while both name one.")

(define (%way-text d about)
  (let ([encrypted (assq 'encrypted? about)] [reach (database/definitions:reach d)])
    (string-append (cond [(not encrypted) ""] [(cdr encrypted) ", encrypted"] [else ", not encrypted"])
      (if (pair? reach) (format (if (eq? 'ssh (car reach)) ", through ~a" ", in the container ~a") (cadr reach)) ""))))

(hooks:define-hook saved "Called with the definition a form has saved, in the view of the form.")

(commands:define-command (save)
  "Saves the connection and connects."
  (let* ([form (%here 'database/form:save)] [view (views:current)])
    (%take-form! form view)
    (let* ([d (%definition-of form #f)] [name (database/definitions:name d)] [old (%form-old form)] [password (%password-for form d)])
      (when old
        (let* ([old-name (database/definitions:name old)]
               ;; Their rows are another's, by the same name or not.
               [another? (not (and (string=? old-name name) (equal? (database/definitions:settings old) (database/definitions:settings d))
                                   (equal? (database/definitions:reach old) (database/definitions:reach d))))])
          (unless (database/connecting:may-leave-all? old-name "Save this and connect anew" another?)
            (error 'database/form:save "The connection is as it was"))
          (for-each (lambda (c) (when (string=? old-name (database/definitions:name (database/connections:definition c))) (database/connections:close! c))) (database/connections:all))
          (when another? (database/structure:forget-connection! old-name))))
      (database/definitions:put! d)
      ;; What belongs to it by its name goes over before the old one goes.
      (when (and old (not (string=? (database/definitions:name old) name)))
        (renamed (database/definitions:name old) name)
        (database/definitions:remove! old))
      (when password (database/definitions:keep-password! d (database/definitions:identity d) password))
      (let ([b (%form-buffer form)])
        (saved d)
        (when (buffers:live? b) (buffers:kill! b))))))

(commands:define-command (cancel)
  "Leaves the form with nothing saved."
  (let ([form (%here 'database/form:cancel)])
    (layout:quit-view)
    (buffers:kill! (%form-buffer form))))

;;; The buffer

(define (%first-values old)
  (let ([reach (database/definitions:reach old)] [s (lambda (key) (or (database/definitions:setting old key) ""))])
    (list (cons 'name (database/definitions:name old)) (cons 'path (s "path"))
          (cons 'ssh (if (and (pair? reach) (eq? 'ssh (car reach))) (cadr reach) "")) (cons 'container (if (and (pair? reach) (eq? 'container (car reach))) (cadr reach) "")))))

(define (%first-choices old)
  (list (cons 'kind (if old (database/definitions:kind old) 'postgres))
        (cons 'way (let ([r (if old (database/definitions:reach old) 'direct)]) (if (pair? r) (car r) r)))
        (cons 'password (cond [old (database/definitions:password old)] [(file-exists? (string-append (or (getenv "HOME") "") "/.pgpass")) 'file] [else 'ask]))
        (cons 'encryption 'prefer)
        (cons 'environment (and old (database/definitions:environment old)))))

(define (show! old)
  (let* ([title (if old (format "*connection ~a*" (database/definitions:name old)) "*new connection*")]
         [b (or (buffers:find title)
                (call-as-owner %self
                  (lambda ()
                    (let* ([b (buffers:make title (%page '()))] [form (%make-form b old (%first-choices old) #f #f #f #f)])
                      (eq-hashtable-set! %forms b form)
                      (modes:set-major-mode mode b)
                      (buffers:with-buffer b (options:set-local! files:offer-save? #f views:wrap-lines #t editing:delete-selection #t
                                          ;; Any field may be given a password by mistake.
                                          keys:secret? #t))
                      (%write! form
                        (cond
                          [(not old) (%filled! form '() (psql-settings))]
                          [(eq? 'postgres (database/definitions:kind old)) (%filled! form (%first-values old) (database/definitions:settings old))]
                          [else (%first-values old)]))
                      b))))])
    (layout:switch-to-buffer b)
    (let ([form (eq-hashtable-ref %forms b #f)] [view (layout:selected-view)])
      (%go-to! form view (cond [old 'name] [(eq? 'sqlite (%choice form 'kind)) 'path] [else 'url])))))

(tables:set! mode-icons:icons mode '(interface plug))
(hooks:add! commands:after-command %read-urls!)
(keys:bind! choice-keymap "<mouse-1>" choose-clicked)
(keys:bind! choice-keymap "<double-mouse-1>" choose-clicked)
(database/look:ignore-presses! choice-keymap)
