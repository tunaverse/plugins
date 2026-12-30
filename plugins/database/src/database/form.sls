#!tuna
(plugin (database form))
(import (ui form) (buffers) (document) (views) (layout) (editing) (commands) (keys) (modes) (mode-icons) (hooks) (options) (tables) (files) (icons) (haml)
        (database shown) (database settings) (database settings-text) (database driver) (database definitions) (database connections) (database session) (database reach) (database look) (database structure) (database connecting))

(define %self (current-owner))

(tables:define-table keymap "Keys in the form of a connection.")
(hooks:define-hook mode-hook "Called in the form of a connection when its mode is set.")
(modes:define-major-mode mode (parent ui/form:mode) (lighter "Connection") (keymap keymap) (hook mode-hook) (plugin-only #t))

;; old is the definition being changed, or #f. result is what the last test
;; or save came to: #f, or a list of ok, wait or bad and a text. login is
;; what the last URL read gave, the only password a form has. url is that
;; URL as it is shown, and refusal why it was not taken, or #f. chosen are
;; the choices that result is of.
(define-record-type (%connection %make-connection %connection?) (sealed #t) (fields old (mutable result) (mutable login) (mutable url) (mutable refusal) (mutable chosen)))

(define %connections (make-ephemeron-eq-hashtable))
(define (%about form) (eq-hashtable-ref %connections form #f))
(define (in view) (let ([form (ui/form:in view)]) (and form (%about form) form)))
(define (%here who) (or (in (views:current)) (error who "Not in the form of a connection")))

(define (%choice form name) (ui/form:value form name))

;;; What it is made of

;; libpq asks a server for encryption over the network and nowhere else,
;; so there is nothing to choose where it does not.
(define (%told-instead form)
  (let ([host (or (ui/form:given form 'host) "")])
    (case (%choice form 'way)
      [(ssh)
       (let ([bastion (or (ui/form:given form 'ssh) "the SSH host")])
         (string-append "The tunnel carries it to " bastion ", encrypted by ssh."
           (if (or (string=? host "") (database/connections:itself? host)) "" (format " From there to ~a it is not encrypted." host))))]
      [(direct) (and (local-sockets? host) "The server is on this computer, and is reached by a socket and not the network.")]
      [else #f])))

(define (%draw-result node view)
  (let* ([form (in view)] [result (and form (%connection-result (%about form)))])
    (if result
        (haml (:div.database-form-result ([data-state (symbol->string (car result))])
                (case (car result) [(ok) (icons:icon 'check "done")] [(bad) (icons:icon 'error "failed")] [else ""]) (:span (cadr result))))
        '())))

(buffers:define-kind %result (content atom) (inline) (stops none) (draw %draw-result))

(define %container-hint
  (string-append "A container on this computer, of Docker or Podman. Its address is looked up each time, so it may change."
    (if (memq (machine-type) '(ta6osx tarm64osx))
        " On a Mac, Docker Desktop and Podman keep that address to their own virtual machine: publish the container's port and connect directly to this computer."
        "")))

(define %encryptions '((prefer . "When offered") (disable . "Off") (require . "Required") (verify-full . "Required, server verified")))

(define (%rows form)
  (define kind (%choice form 'kind))
  (define way (%choice form 'way))
  (define old (%connection-old (%about form)))
  (append
    (list (ui/form:title (if old (string-append "Change " (database/definitions:name old)) "New connection"))
          (ui/form:row "Kind" (ui/form:one-of 'kind '((postgres . "PostgreSQL") (sqlite . "SQLite file")))))
    (if (eq? kind 'sqlite)
        (list (ui/form:row "File" (ui/form:text 'path "28rem" "~/shop.db")
                (ui/form:note "The file that holds the database. Visiting one with C-x C-f adds it too.")))
        (list (ui/form:row "URL" (ui/form:text 'url "30rem" "postgresql://user@host/database")
                (ui/form:note "Paste one to fill in what is below. What is shown here is all that counts: PG* variables fill in a new form, and nothing after."))))
    (list (ui/form:row "Name" (ui/form:text 'name "12rem" #f)))
    (if (eq? kind 'sqlite)
        '()
        (append
          (list (ui/form:row "Connect" (ui/form:one-of 'way '((direct . "Directly") (ssh . "Through SSH") (container . "To a container")))))
          (case way
            [(ssh) (list (ui/form:row "SSH host" (ui/form:text 'ssh "18rem" "user@host")
                           (ui/form:note "Any name ssh knows, with ~/.ssh/config and its agent: ssh itself makes the tunnel. The host below is as that machine sees it.")))]
            [(container) (list (ui/form:row "Container" (ui/form:text 'container "18rem" "its name") (ui/form:note %container-hint)))]
            [else '()])
          (list
            (if (eq? way 'container)
                (ui/form:row "Port" (ui/form:text 'port "4.5rem" "5432"))
                (ui/form:row "Host" (ui/form:text 'host "18rem" "this computer") (ui/form:text 'port "4.5rem" "5432" "port")))
            (ui/form:row "Database" (ui/form:text 'dbname "12rem" "the user's name"))
            (ui/form:row "User" (ui/form:text 'user "12rem" "your own name"))
            (apply ui/form:row "Password" (ui/form:one-of 'password '((ask . "Ask when connecting") (file . "From .pgpass") (kept . "Keep it in Tuna")))
              (case (%choice form 'password)
                [(kept) (list (ui/form:note "It is asked for when Tuna connects first, and kept in a file only you can read."))]
                [(file) (list (ui/form:note "Looked up in .pgpass by the host, port, database and user shown here, and asked for where it has none."))]
                [else '()]))
            (ui/form:row "Encryption" (ui/form:one-of 'encryption %encryptions (%told-instead form))))
          (if (or (ui/form:given form 'others) (eq? 'others (ui/form:place form)))
              (list (ui/form:row "Other settings" (ui/form:text 'others "30rem" "name=value")))
              '())))
    (list (ui/form:row "Environment" (ui/form:one-of 'environment '((#f . "None") (development . "Development") (staging . "Staging") (production . "Production")))
            (ui/form:note "Production opens read-only and is marked on every buffer. Read-only guards against mistakes. It does not stop someone hostile: only the rights the server gives this user do."))
          (ui/form:row "" (ui/form:button save "Save and connect" "C-c C-c" #t) (ui/form:button test "Test" "C-c C-t") (ui/form:button cancel "Cancel" "C-c C-k"))
          (ui/form:row "" (%result '((key . result)))))))

;;; Reading the fields

(define %text-names '(url path name ssh container host port dbname user others))
(define %choice-names '(kind way password encryption environment))
(define (%texts form) (map (lambda (name) (cons name (ui/form:value form name))) %text-names))

(define (%merged new old) (append new (remp (lambda (p) (assq (car p) new)) old)))

(define (%go-to! form view name) (views:with-view view (ui/form:go-to! form name)))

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
              (cons "sslmode" (if (eq? way 'ssh) "disable" (symbol->string (cond [(assq 'encryption values) => cdr] [else (%choice form 'encryption)]))))))
      others)))

(define (%definition-of form trying?)
  (define values (%texts form))
  (define (need name what) (or (%given values name) (begin (%go-to! form (views:current) name) (error 'database/form (string-append what " is missing")))))
  (let* ([kind (%choice form 'kind)] [name (if trying? "a connection being tried" (need 'name "The name"))] [problem (database/definitions:name-problem name)])
    (when problem (%go-to! form (views:current) 'name) (error 'database/form problem))
    (when (and (database/definitions:named name) (not (and (%connection-old (%about form)) (string=? name (database/definitions:name (%connection-old (%about form)))))))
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

(define (%password-for form d)
  (let ([l (%connection-login (%about form))]) (and l (database/definitions:password-for l (database/definitions:identity d)))))

(define (%filled settings now)
  "Returns the values of the fields that SETTINGS fill, where NOW is the encryption chosen before."
  (define (s name) (or (setting-of settings name) ""))
  (define others (remp (lambda (s) (member (car s) %own-fields)) settings))
  (list (cons 'host (s "host")) (cons 'port (s "port")) (cons 'dbname (s "dbname")) (cons 'user (s "user")) (cons 'others (settings-text others))
    (cons 'encryption
      (case (string->symbol (s "sslmode"))
        [(disable) 'disable] [(require) 'require] [(allow prefer) 'prefer]
        ;; The form has no weaker name for a server that is to prove itself.
        [(verify-ca verify-full) 'verify-full]
        ;; None given is no wish to go without, and such a certificate is of
        ;; no use otherwise.
        [else (cond [(string=? "system" (s "sslrootcert")) 'verify-full] [(eq? now 'disable) 'prefer] [else now])]))))

;; A password goes from the field as soon as it is read, and from a URL
;; that is refused too: nobody should see it there. A URL or a password
;; setting in any other field was meant for this one.
(define (%take-url! form view)
  (let* ([values (%texts form)] [place (and view (ui/form:field-at form view))]
         [astray (find (lambda (v) (and (not (eq? 'url (car v))) (%holds-secret? (cdr v)))) values)]
         [values (if astray (%merged (list (cons 'url (cdr astray)) (cons (car astray) "")) values) values)] [url (%given values 'url)])
    (when (or astray (not (equal? url (%connection-url (%about form)))))
      (%connection-refusal-set! (%about form) #f)
      (%connection-url-set! (%about form) url)
      (when url
        (guard (c [(and (message-condition? c) (not (cancelled? c)))
                   (let ([shown (database/definitions:shown-refused-url url)])
                     (%connection-refusal-set! (%about form) (condition-text c))
                     (%connection-result-set! (%about form) (list 'bad (condition-text c)))
                     (%connection-url-set! (%about form) shown)
                     (ui/form:set-values! form (%merged (list (cons 'url shown)) values)))])
          (let-values ([(settings password) (database/definitions:read-url url)])
            (%connection-result-set! (%about form) #f)
            (let* ([shown (database/definitions:shown-url url)] [of (lambda (name) (or (setting-of settings name) ""))]
                   [values (%merged (cons (cons 'url shown) (%filled settings (%choice form 'encryption))) values)])
              (%connection-url-set! (%about form) shown)
              ;; The URL names a server as this computer sees it, whatever
              ;; way is chosen.
              (%connection-login-set! (%about form)
                (and password
                     (database/definitions:login (server-identity (connection-settings (%settings-of form values 'direct)) 'direct) password)))
              (ui/form:set-values! form (if password (cons '(password . kept) values) values))
              (ui/form:offer! form 'name (%free-name (if (string=? "" (of "dbname")) (of "host") (of "dbname")) (of "host")))
              (ui/form:update! form))))
        (when place (%go-to! form view place))))))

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
  (when (%connection-refusal (%about form))
    (%go-to! form view 'url)
    (error 'database/form (%connection-refusal (%about form)))))

(define (%free-name name host)
  (cond [(not (database/definitions:named name)) name] [(string=? host "") ""] [(not (database/definitions:named (string-append name " at " host))) (string-append name " at " host)] [else ""]))

;; A URL is read as it is pasted, and one typed as soon as point is out of
;; its field, so that no password waits in the form.
(define (%read-urls! command)
  (let ([selected (layout:selected-view)])
    (vector-for-each
      (lambda (form)
        (when (buffers:live? (ui/form:buffer form))
          (%forget-result! form)
          (let ([view (find (lambda (v) (eq? v selected)) (views:showing (ui/form:buffer form)))])
            (when (or (not view) (memq command (list editing:paste editing:yank editing:yank-pop)) (not (%typing? form view)))
              (%take-url! form view)))))
      (hashtable-keys %connections))))

(define (%typing? form view)
  (let* ([name (ui/form:field-at form view)] [text (and name (ui/form:value form name))])
    (and (string? text) (or (eq? 'url name) (%holds-secret? text)))))

;; What a test came to is of the choices it was made with.
(define (%forget-result! form)
  (let ([now (map (lambda (name) (%choice form name)) %choice-names)] [about (%about form)])
    (unless (equal? now (%connection-chosen about))
      (%connection-chosen-set! about now)
      (%connection-result-set! about #f))))

;;; Testing and saving

(define (%about-text d about)
  (define (of key) (cond [(assq key about) => cdr] [else #f]))
  (string-append (if (eq? 'sqlite (database/definitions:kind d)) "SQLite " "PostgreSQL ") (or (of 'version) "") " answered"))

(commands:define-command (test)
  "Tries to connect with what the form says, and says what came of it."
  (let* ([form (%here 'database/form:test)] [view (views:current)])
    (%take-form! form view)
    ;; What the URL chose is no change after this test.
    (%forget-result! form)
    (let* ([d (%definition-of form #t)] [start (current-time 'time-utc)])
      (%connection-result-set! (%about form) (list 'wait (string-append "Connecting to " (database/look:host-text d) "…")))
      (let ([c (database/connections:open-apart d (%connection-login (%about form)))])
        (define (close!) (database/connections:close-apart! c))
        (guard (x [#t (close!)
                      (let ([x (if (and (cancelled? x) (condition? (cancelled-reason x))) (cancelled-reason x) x)])
                        (%connection-result-set! (%about form) (if (cancelled? x) (list 'bad "Stopped") (list 'bad (database/look:failure-text x)))))
                      (when (cancelled? x) (raise x))])
          (let ([about (database/session:call (database/connections:lookups c) #f (lambda (link tell) (link-about link)))])
            (%connection-result-set! (%about form)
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
    (let* ([d (%definition-of form #f)] [name (database/definitions:name d)] [old (%connection-old (%about form))] [password (%password-for form d)])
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
      (saved d)
      (when (buffers:live? (ui/form:buffer form)) (ui/form:close! form)))))

(commands:define-command (cancel)
  "Leaves the form with nothing saved."
  (ui/form:close! (%here 'database/form:cancel)))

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

(define (%make title old)
  (let* ([about (%make-connection old #f #f #f #f #f)]
         [form (ui/form:make title mode
                 (%merged
                   (cond [(not old) (%filled (psql-settings) 'prefer)] [(eq? 'postgres (database/definitions:kind old)) (%filled (database/definitions:settings old) 'prefer)] [else '()])
                   (append (if old (%first-values old) '()) (%first-choices old)))
                 (lambda (form)
                   (unless (%about form) (eq-hashtable-set! %connections form about))
                   (%rows form)))])
    ;; Any field may be given a password by mistake.
    (buffers:with-buffer (ui/form:buffer form) (options:set-local! keys:secret? #t))
    form))

(define (show! old)
  (let* ([title (if old (format "*connection ~a*" (database/definitions:name old)) "*new connection*")] [b (buffers:find title)]
         [form (or (and b (ui/form:of-buffer b)) (call-as-owner %self (lambda () (%make title old))))])
    (ui/form:show! form)
    (%go-to! form (layout:selected-view) (cond [old 'name] [(eq? 'sqlite (%choice form 'kind)) 'path] [else 'url]))))

(tables:set! mode-icons:icons mode '(interface plug))
(hooks:add! commands:after-command %read-urls!)
