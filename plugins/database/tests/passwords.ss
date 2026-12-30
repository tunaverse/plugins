#!tuna
(import (tuna) (test) (web) (clipboard) (test-runner) (test-user) (eval-test caught-reports) (buffers) (document) (views) (layout) (commands) (kill-ring) (lossage)
        (database) (database definitions) (database passwords) (database connections) (database structure) (database tree) (database form)
        (database-test shop) (database-test listener))

;; right is the server a password is given for, and wrong the one that
;; must never hear of it.
(define right (database-test/listener:listen!))
(define wrong (database-test/listener:listen!))

(define texts database-test/shop:texts)
(define elements database-test/shop:elements)
(define press! test-user:press!)
(define (type! text) (web:post-input! (test-user:client) (list (cons "type" "paste") (cons "text" text))) (test-user:settle))
(define (contains? text part) (let ([n (string-length part)]) (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))
(define (on? name) (lambda (e) (equal? "true" (test-user:element-attribute e name))))

(let ([bin (string-append (getenv "HOME") "/bin")])
  (mkdir bin)
  (call-with-output-file (string-append bin "/docker") (lambda (p) (put-string p "#!/bin/sh\necho 'true 127.0.0.1'\n")))
  (chmod (string-append bin "/docker") #o755)
  (putenv "PATH" (string-append bin ":" (getenv "PATH"))))

;;; What is done in the form

(define (go-to! name)
  (define (here?)
    (or (exists (lambda (e) (equal? name (test-user:element-attribute e "data-name"))) (filter (on? "aria-current") (elements "ui-form-input")))
        (let ([now (filter (on? "aria-current") (elements "ui-form-choices"))]) (and (pair? now) (member name (map test-user:element-text (test-user:elements (car now) "ui-form-choice")))))))
  (let loop ([left 20])
    (unless (here?)
      (when (= left 0) (error 'go-to! "no such field" name))
      (press! "TAB")
      (loop (- left 1)))))

(define (pressed) (map test-user:element-text (filter (on? "aria-pressed") (elements "ui-form-choice"))))

(define (fill! name text)
  (go-to! name)
  (press! "C-a C-k")
  (type! text))

(define (choose! label) (go-to! label) (let loop () (unless (member label (pressed)) (press! "<right>") (loop))))

(define (url user more port) (format "postgresql://~a@127.0.0.1:~a/rev~a" user (database-test/listener:listener-port port) more))

(define (question) (texts "minibuffer-question"))
(define (answered?)
  (or (pair? (question)) (pair? (texts "database-notice"))
      (exists (lambda (t) (not (contains? t "Connecting"))) (texts "database-form-result"))))

(define (connect! keys)
  (test-user:press! keys)
  (test-runner:wait-until (lambda () (test-user:settle) (answered?))))

(define (do! step)
  (case (car step)
    [(paste) (fill! "url" (apply url (cdr step)))]
    [(leave) (press! "TAB")]
    [(port) (fill! "port" (number->string (database-test/listener:listener-port (cadr step))))]
    [(type) (fill! (cadr step) (caddr step))]
    [(choose) (choose! (cadr step))]
    [(undo) (go-to! (cadr step)) (database-test/shop:refused-by (lambda () (test-user:press! "C-/")))]
    [(test) (connect! "C-c C-t") (leave-question!)]
    [(answer) (connect! "C-c C-t") (type! (cadr step)) (test-user:press! "RET") (test-runner:wait-until (lambda () (test-user:settle) (answered?))) (leave-question!)]
    [(save) (fill! "name" "till") (connect! "C-c C-c") (leave-question!)]
    [(edit) (commands:run database/tree:edit-connection (database/definitions:named "till")) (database-test/shop:rest!)]))

(define (leave-question!)
  (let loop ()
    (when (pair? (question))
      (eval-test/caught-reports:during (lambda () (test-user:press! "C-g") (test-runner:wait-until (lambda () (test-user:settle) (null? (question))))))
      (loop)))
  (database-test/shop:rest!))

(define (after steps)
  (for-each database-test/listener:forget! (list right wrong))
  (commands:run database/tree:add-connection)
  (database-test/shop:rest!)
  (for-each do! steps)
  (let ([kept (let ([d (database/definitions:named "till")]) (and d (database/definitions:kept-password d (database/definitions:identity d))))])
    (when (pair? (texts "ui-form")) (press! "C-c C-k"))
    (for-each database/connections:close! (database/connections:all))
    (database/structure:forget-connection! "till")
    (for-each database/definitions:remove! (database/definitions:all))
    (database-test/shop:rest!)
    (list (database-test/listener:listener-got right) (database-test/listener:listener-got wrong) kept)))

(define given "app:secret")

(test "a password goes to the server and the user it was given for, and to another database there"
  (check-equal? '((("app" "secret")) () #f) (after `((paste ,given "" ,right) (test))))
  (check-equal? '((("app" "secret")) () #f) (after `((paste ,given "" ,right) (type "dbname" "other") (test))))
  (check-equal? '((("app" "secret")) () #f) (after `((paste ,given "" ,right) (port ,wrong) (port ,right) (test))))
  (check-equal? "secret" (caddr (after `((paste ,given "" ,right) (save))))))

(define (at port text) (format text (database-test/listener:listener-port port)))

(test "in no order of pasting, typing, undoing, choosing, testing and saving does another server or user get it"
  (for-each
    (lambda (steps)
      (let* ([result (after steps)] [what (map (lambda (step) (map (lambda (x) (cond [(eq? x right) 'right] [(eq? x wrong) 'wrong] [else x])) step)) steps)])
        (check-equal? (list what '() '()) (list what (remove '("app" "secret") (car result)) (cadr result)))
        ;; That it was asked shows that the steps came to the server.
        (check-equal? (list what #t) (list what (or (< 0 (database-test/listener:listener-asked wrong)) (< 0 (database-test/listener:listener-asked right)))))
        ;; What is kept is what the server saved last was given.
        (check-equal? (list what #f) (list what (caddr result)))))
    `(((paste ,given "" ,right) (leave) (paste "other" "" ,wrong) (test))
      ((paste ,given "" ,right) (leave) (paste "app" "" ,wrong) (test))
      ((paste ,given "" ,right) (leave) (paste "app" "" ,wrong) (save))
      ((paste ,given "" ,right) (port ,wrong) (test))
      ((paste ,given "" ,right) (port ,wrong) (save))
      ((paste ,given "" ,right) (type "host" "localhost") (port ,wrong) (test))
      ((paste ,given "" ,right) (port ,wrong) (port ,right) (port ,wrong) (test))
      ((paste "app" "?password=secret" ,right) (port ,wrong) (test))
      ((port ,wrong) (paste ,given "" ,right) (port ,wrong) (test))
      ((type "host" ,(url given "" right)) (port ,wrong) (test))
      ((type "name" ,(url given "" right)) (paste "other" "" ,right) (test))
      ((paste ,given "?sslmode=require" ,right) (choose "When offered") (test))
      ((paste ,given "?channel_binding=require" ,right) (paste "app" "" ,right) (test))
      ((paste ,given "" ,right) (type "user" "other") (test))
      ((paste ,given "" ,right) (type "user" "other") (save))
      ((paste ,given "" ,right) (leave) (paste "other" "" ,right) (test))
      ((paste ,given "" ,right) (port ,wrong) (undo "port") (port ,wrong) (test))
      ((paste ,given "" ,right) (leave) (paste "other" "" ,wrong) (undo "url") (port ,wrong) (test))
      ((paste "app" "" ,wrong) (leave) (paste ,given "" ,right) (undo "url") (test))
      ((paste ,given "" ,right) (test) (port ,wrong) (test))
      ((paste ,given "" ,right) (test) (paste "other" "" ,wrong) (test) (save))
      ((paste ,given "" ,right) (port ,wrong) (test) (save))
      ((paste "app" "" ,right) (answer "secret") (port ,wrong) (test))
      ((paste "app" "" ,right) (answer "secret") (port ,wrong) (save))
      ((paste ,given "" ,right) (leave) (type "url" "postgresql://x:y@127.0.0.1:nonsense/z") (type "url" "") (port ,wrong) (test))
      ((paste ,given "" ,right) (choose "To a container") (type "container" "box") (port ,wrong) (test))
      ((choose "To a container") (type "container" "box") (paste ,given "" ,right) (port ,wrong) (test))
      ((choose "To a container") (paste ,given "" ,right) (type "container" "box") (port ,wrong) (save))
      ((paste ,given "" ,right) (type "dbname" ,(at wrong "host=127.0.0.1 port=~a")) (test))
      ((paste ,given "" ,right) (type "dbname" ,(at wrong "postgresql://127.0.0.1:~a/x")) (test))
      ((paste ,given "" ,right) (save) (edit) (port ,wrong) (test) (save))
      ((paste ,given "" ,right) (save) (edit) (port ,wrong) (save))
      ((paste ,given "" ,right) (save) (edit) (type "user" "other") (save))
      ((paste ,given "" ,right) (save) (edit) (paste "app" "" ,wrong) (save))
      ((paste ,given "" ,right) (save) (edit) (test) (port ,wrong) (test) (save)))))

(define (form!) (for-each database-test/listener:forget! (list right wrong)) (commands:run database/tree:add-connection) (database-test/shop:rest!))
(define (last l) (car (reverse l)))
(define (result) (let ([found (texts "database-form-result")]) (if (null? found) "" (car found))))

(define (told) (texts "ui-form-instead"))
(define (written) (car (texts "ui-form")))

(test "a URL or other setting with an address of its own, or with a service, is refused: nothing is sent and no password stays"
  (for-each
    (lambda (more why)
      (form!)
      (fill! "url" (url given more wrong))
      (check-equal? (list more #t #f) (list more (contains? (result) why) (contains? (written) "secret")))
      (database-test/shop:refused-by (lambda () (press! "C-c C-t")))
      (press! "C-c C-k"))
    '("?hostaddr=127.0.0.1" "?service=wrong") '("hostaddr cannot be used" "A service cannot be used"))
  (form!)
  (fill! "url" (url "app" "?application_name=x" wrong))
  (fill! "others" "hostaddr=127.0.0.1")
  (check (contains? (database-test/shop:refused-by (lambda () (press! "C-c C-t"))) "hostaddr cannot be used"))
  (check-equal? 0 (database-test/listener:listener-asked wrong))
  (check (not (member "By a service" (texts "ui-form-choice"))))
  (press! "C-c C-k"))

(test "a URL pasted or typed over another is refused, and the password of neither is left"
  (for-each
    (lambda (put!)
      (form!)
      (fill! "url" (url "app" "" right))
      (go-to! "url")
      (press! "C-e")
      (put! (url "app:secret-twice" "" wrong))
      (press! "TAB")
      (check-equal? '(#t #f) (list (contains? (result) "a second URL") (contains? (written) "secret")))
      (database-test/shop:refused-by (lambda () (press! "C-c C-c")))
      (check-equal? '() (database/definitions:all))
      (check-equal? 0 (database-test/listener:listener-asked wrong))
      (press! "C-c C-k"))
    (list type! test-user:type!)))

(test "a password among libpq's settings, in any field, is taken out, and is not saved"
  (for-each
    (lambda (field text)
      (for-each
        (lambda (put!)
          (form!)
          (go-to! field)
          (press! "C-a C-k")
          (put! text)
          (press! "TAB")
          (check-equal? (list field text #f #t) (list field text (contains? (written) "secret") (contains? (result) "postgresql://")))
          (fill! "name" "settings")
          (database-test/shop:refused-by (lambda () (press! "C-c C-c")))
          (check-equal? (list field text '()) (list field text (database/definitions:all)))
          (press! "C-c C-k"))
        (list type! test-user:type!)))
    '("host" "host" "dbname" "user")
    '("host=127.0.0.1 port=1 password=secret-KV" "host=h password = 'secret it is'" "x;PASSWORD=secret" "user=u sslpassword=secret")))

(test "the words on encryption tell what will be asked for"
  (form!)
  (check-equal? '("The server is on this computer, and is reached by a socket and not the network.") (told))
  (fill! "host" "/tmp/none,db.example")
  (check-equal? '(() #t) (list (told) (and (member "When offered" (pressed)) #t)))
  (fill! "host" "")
  (fill! "url" (url "app" "" right))
  (check-equal? '(() #t) (list (told) (and (member "When offered" (pressed)) #t)))
  (connect! "C-c C-t")
  (leave-question!)
  (check-equal? 1 (database-test/listener:listener-offered right))
  (choose! "Off")
  (connect! "C-c C-t")
  (leave-question!)
  (check-equal? 1 (database-test/listener:listener-offered right))
  (choose! "Through SSH")
  (fill! "ssh" "bastion")
  (check-equal? '("The tunnel carries it to bastion, encrypted by ssh.") (told))
  (fill! "host" "db.internal")
  (check-equal? '("The tunnel carries it to bastion, encrypted by ssh. From there to db.internal it is not encrypted.") (told))
  (fill! "host" "127.example.com")
  (check-equal? '("The tunnel carries it to bastion, encrypted by ssh. From there to 127.example.com it is not encrypted.") (told))
  (fill! "host" "127.0.0.2")
  (check-equal? '("The tunnel carries it to bastion, encrypted by ssh.") (told))
  (press! "C-c C-k"))

(test "a URL in any field, or one cut short, leaves none of its password, and nothing is tried beside one that was refused"
  (for-each
    (lambda (field text in-url)
      (form!)
      (fill! field text)
      (check-equal? (list field text in-url #f) (list field text (car (texts "ui-form-input")) (contains? (written) "secret")))
      (press! "C-c C-k")
      (form!)
      (go-to! field)
      (press! "C-a C-k")
      (test-user:type! text)
      (press! "TAB")
      (check-equal? (list field text in-url #f) (list field text (car (texts "ui-form-input")) (contains? (written) "secret")))
      (press! "C-c C-k"))
    '("host" "dbname" "user" "port" "name" "url" "url" "host" "host")
    '("postgresql://app:secret@h/rev" "postgresql://app:secret@h/rev" "postgresql://app:secret@h/rev" "postgresql://app:secret@h/rev" "postgresql://app:secret@h/rev"
      "postgresql://app:secret-cut" "postgresql://app:secret-cut/rev" "postgresql://app:secret-cut" "http://app:secret@h/")
    '("postgresql://app@h/rev" "postgresql://app@h/rev" "postgresql://app@h/rev" "postgresql://app@h/rev" "postgresql://app@h/rev" "postgresql://app" "postgresql://app" "postgresql://app" "http://app@h/"))
  (form!)
  (fill! "url" "postgresql://app:secret-cut")
  (for-each
    (lambda (key) (check (contains? (database-test/shop:refused-by (lambda () (press! key))) "The URL has something other than a port after a colon")))
    '("C-c C-t" "C-c C-c"))
  (press! "C-c C-k"))

(test "a line's end after a URL, as a terminal copies it, is left out"
  (form!)
  (fill! "url" (string-append (url "app:secret" "" right) "\n"))
  (check-equal? (list (url "app" "" right) "rev" "127.0.0.1") (list-head (texts "ui-form-input") 3))
  (press! "C-c C-k"))

(test "what Test came to stays when Test itself read the URL typed"
  (for-each
    (lambda (user more)
      (form!)
      (fill! "url" (url user more right))
      (connect! "C-c C-t")
      (leave-question!)
      (check-equal? 1 (length (texts "database-form-result")))
      (press! "C-c C-k"))
    '("app" "app:secret") '("?sslmode=require" "")))

(test "a kept password left behind is not sent to another server by the same name"
  (let ([d (lambda (port) (database/definitions:make "Left" 'postgres (list (cons "host" "127.0.0.1") (cons "port" (number->string (database-test/listener:listener-port port))) (cons "user" "app")) 'direct #f 'kept))])
    (database/passwords:keep! "Left" (database/definitions:identity (d right)) "secret")
    (for-each database-test/listener:forget! (list right wrong))
    (form!)
    (fill! "url" (url "app" "" wrong))
    (choose! "Keep it in Tuna")
    (fill! "name" "Left")
    (connect! "C-c C-c")
    (check-equal? '(1 ()) (list (database-test/listener:listener-asked wrong) (database-test/listener:listener-got wrong)))
    (leave-question!)
    (for-each database/connections:close! (database/connections:all))
    (database/structure:forget-connection! "Left")
    (for-each database/definitions:remove! (database/definitions:all))))

(test "a setting libpq would refuse is refused by its name, with no password left in sight and none sent"
  (for-each
    (lambda (more name)
      (form!)
      (fill! "url" (url given more right))
      (check-equal? (list more #t #f) (list more (contains? (result) name) (contains? (car (texts "ui-form")) "secret")))
      (press! "C-c C-k"))
    '("?sslmode=Require" "?sslmode=VERIFY-FULL" "?sslmode=verify_full" "?sslmode=requre" "?channel_binding=on" "?sslnegotiation=direct" "?sslrootcert=system&sslmode=require" "?connect_timeout=soon"
      "?gssencmode=no" "?require_auth=scram" "?ssl_min_protocol_version=1.2" "?pass=secret" "?passwd=secret" "?PASSWORD=secret" "?scram_client_key=secret")
    '("sslmode" "sslmode" "sslmode" "sslmode" "channel_binding" "sslmode" "sslmode" "connect_timeout" "gssencmode" "require_auth" "ssl_min_protocol_version" "pass" "passwd" "The URL has a setting" "scram_client_key"))
  (check-equal? '(0 0) (map database-test/listener:listener-asked (list right wrong)))
  (check-equal? '("Required, server verified" "When offered" "When offered" "Required")
    (map (lambda (mode)
           (form!)
           (fill! "url" (url "app" (string-append "?sslmode=" mode) right))
           (let ([now (list-ref (pressed) 3)]) (press! "C-c C-k") now))
      '("verify-ca" "allow" "prefer" "require"))))

(define (everything-under folder)
  (apply append
    (map (lambda (name)
           (let ([path (string-append folder "/" name)])
             (cond [(file-symbolic-link? path) '()] [(file-directory? path) (everything-under path)] [(file-regular? path) (list path)] [else '()])))
         (directory-list folder))))

(define (holds? path text)
  ;; A file being saved is renamed into place, so it may be gone by now.
  (let* ([bytes (guard (c [(i/o-file-does-not-exist-error? c) #f]) (call-with-port (open-file-input-port path) get-bytevector-all))])
    (and (bytevector? bytes) (contains? (bytevector->string bytes (make-transcoder (latin-1-codec))) text))))

(define (being-saved? path)
  (let ([n (string-length path)]) (and (> n 4) (string=? ".new" (substring path (- n 4) n)))))

(test "a password pasted or typed in the form is in no kill, undo, record of keys nor file, and leaves the form as it is left"
  (form!)
  (fill! "url" (url "app:hush-pasted" "" right))
  ;; Read as it was pasted.
  (check (not (contains? (car (texts "ui-form")) "hush")))
  (fill! "host" "postgresql://app:hush-elsewhere@h/d")
  (press! "C-a C-k")
  (database-test/shop:refused-by (lambda () (press! "C-/")))
  (check (not (contains? (car (texts "ui-form")) "hush")))
  (go-to! "url")
  (press! "C-a C-k")
  (test-user:type! (url "app:hush-typed" "" right))
  (let ([b (views:buffer (layout:selected-view))])
    (press! "C-SPC C-a M-w")
    (layout:switch-to-buffer (buffers:make (buffers:free-name "elsewhere") "text"))
    (press! "C-f")
    (check (not (let ([d (buffers:document b)]) (contains? (document:text d 0 (document:length d)) "hush"))))
    (check-equal? '() (filter (lambda (e) (contains? (kill-ring:text e) "hush")) (kill-ring:entries)))
    (check (not (contains? (apply string-append (filter (lambda (k) (and (string? k) (= 1 (string-length k)))) (lossage:recent-keys))) "hush")))
    ;; What was saved before this is on disk once this is.
    (kill-ring:push! (list "the last kill"))
    (test-runner:wait-until (lambda () (exists (lambda (path) (holds? path "the last kill")) (everything-under (string-append (getenv "HOME") "/.local")))))
    ;; What is still being saved is read once it is in its place.
    (test-user:settle)
    (test-runner:wait-until (lambda () (not (exists being-saved? (everything-under (string-append (getenv "HOME") "/.local"))))))
    (check-equal? '() (filter (lambda (path) (holds? path "hush")) (append (everything-under (string-append (getenv "HOME") "/.local")) (let ([cache (string-append (getenv "HOME") "/.cache")]) (if (file-directory? cache) (everything-under cache) '())))))
    (layout:switch-to-buffer b)
    (press! "C-c C-k")))

(test "a new form begins with what psql would use here, in sight, and one of a saved connection with that connection's own"
  (form!)
  (check-equal? '("" "" "this computer" "5432" "the user's name" "your own name") (cons "" (cdr (texts "ui-form-input"))))
  (check (member "Ask when connecting" (pressed)))
  (press! "C-c C-k")
  (call-with-output-file (string-append (getenv "HOME") "/.pgpass") (lambda (p) (put-string p "")))
  (for-each putenv '("PGHOST" "PGHOSTADDR" "PGPORT" "PGUSER" "PGSSLMODE" "PGSSLROOTCERT" "PGPASSWORD") '("db.example" "127.0.0.9" "6432" "me" "require" "/a file" "hush"))
  (form!)
  (check-equal? '("db.example" "6432" "the user's name" "me" "sslrootcert='/a file'") (cddr (texts "ui-form-input")))
  (check-equal? '("From .pgpass" "Required") (list-head (cddr (pressed)) 2))
  (check (not (contains? (written) "hush")))
  (press! "C-c C-k")
  (let ([d (database/definitions:make "saved" 'postgres '(("host" . "h") ("sslmode" . "prefer") ("options" . "-c a=b")) 'direct #f 'ask)])
    (database/definitions:put! d)
    (commands:run database/tree:edit-connection d)
    (database-test/shop:rest!)
    (check-equal? '("saved" "h" "5432" "the user's name" "your own name" "options='-c a=b'") (cdr (texts "ui-form-input")))
    (check-equal? '("Ask when connecting" "When offered") (list-head (cddr (pressed)) 2))
    (press! "C-c C-k")
    (database/definitions:remove! d)))

(for-each database-test/listener:close! (list right wrong))
