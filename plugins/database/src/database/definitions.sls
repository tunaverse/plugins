#!tuna
(plugin (database definitions))
(import (saved) (hooks) (database passwords) (database settings) (only (database postgres) settings-refusal) (only (database url) read-postgres-url url-without-password refused-without-password))

(hooks:define-hook changed "Called with no arguments after a definition was added, changed or removed.")

;; settings is a list of (name . value) in strings: libpq's own names for
;; PostgreSQL, and path alone for SQLite. reach is direct, (ssh HOST) or
;; (container NAME). password is ask, file, which looks in .pgpass, or
;; kept.
(define-record-type (%definition %make-definition definition?)
  (sealed #t)
  (fields name kind settings reach environment password))

(define environments '(#f development staging production))

(define (%printable? s) (for-all (lambda (c) (not (char<=? c #\x1F))) (string->list s)))

;; The name begins the names of buffers, where a database of the same
;; server comes after a slash.
(define (name-problem text)
  (unless (string? text) (assertion-violation 'database/definitions:name-problem "not a string" text))
  (cond
    [(string=? text "") "A connection needs a name"]
    [(memv #\/ (string->list text)) "A name cannot have a slash in it"]
    [(or (not (%printable? text)) (char-whitespace? (string-ref text 0)) (char-whitespace? (string-ref text (fx- (string-length text) 1))))
     "A name cannot begin or end with a space"]
    [else #f]))

;; ssh would take a name that begins with a dash for an option.
(define (%computer? s)
  (and (string? s) (fx> (string-length s) 0) (not (char=? #\- (string-ref s 0))) (for-all (lambda (c) (char<? #\space c #\delete)) (string->list s))))

(define (%container? s)
  (and (string? s) (fx> (string-length s) 0)
       (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\_ #\. #\-)))) (string->list s))
       (not (memv (string-ref s 0) '(#\. #\-)))))

(define (%setting? s)
  (and (pair? s) (string? (car s)) (string? (cdr s)) (not (secret-setting? (car s))) (%printable? (cdr s))
       (fx> (string-length (car s)) 0)
       (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\0 c #\9) (char=? c #\_))) (string->list (car s)))))

(define (%settings? kind v)
  (and (list? v)
       (if (eq? kind 'sqlite)
           (and (fx= (length v) 1) (pair? (car v)) (equal? "path" (caar v)) (string? (cdar v)) (path-absolute? (cdar v)))
           (for-all %setting? v))))

(define (%reach? kind v)
  (or (eq? v 'direct)
      (and (eq? kind 'postgres) (list? v) (fx= (length v) 2)
           (case (car v) [(ssh) (%computer? (cadr v))] [(container) (%container? (cadr v))] [else #f])
           #t)))

(define (%valid? d)
  (and (definition? d) (string? (%definition-name d)) (not (name-problem (%definition-name d)))
       (memq (%definition-kind d) '(postgres sqlite)) (%settings? (%definition-kind d) (%definition-settings d))
       (%reach? (%definition-kind d) (%definition-reach d)) (memq (%definition-environment d) environments)
       (memq (%definition-password d) '(ask file kept)) #t))

(define (make name kind settings reach environment password)
  (let ([d (%make-definition name kind settings reach environment password)])
    (unless (%valid? d)
      (assertion-violation 'database/definitions:make "not a connection" name kind reach environment password))
    d))

(define (%check who d) (unless (definition? d) (assertion-violation who "not a definition" d)))

(define (name d) (%check 'database/definitions:name d) (%definition-name d))
(define (kind d) (%check 'database/definitions:kind d) (%definition-kind d))
(define (settings d) (%check 'database/definitions:settings d) (%definition-settings d))
(define (reach d) (%check 'database/definitions:reach d) (%definition-reach d))
(define (environment d) (%check 'database/definitions:environment d) (%definition-environment d))
(define (password d) (%check 'database/definitions:password d) (%definition-password d))

(define (setting d key)
  (%check 'database/definitions:setting d)
  (cond [(assoc key (%definition-settings d)) => cdr] [else #f]))

(define (server-text d) (place-text (%definition-settings d) (%definition-reach d)))

(define (place-text settings reach)
  (let ([host (setting-of settings "host")])
    (cond
      [(eq? reach 'direct) (if (and host (not (local-sockets? host))) host "this computer")]
      [(eq? 'ssh (car reach)) (format "~a through ~a" (or host "localhost") (cadr reach))]
      [else (format "container ~a" (cadr reach))])))

(define (check-settings settings)
  (let ([refusal (settings-refusal (connection-settings settings))]) (when refusal (error 'database refusal))))

(define (read-url text)
  (unless (string? text) (assertion-violation 'database/definitions:read-url "not a string" text))
  (let-values ([(settings password) (read-postgres-url text)])
    (let ([bad (find (lambda (s) (not (%setting? s))) settings)])
      ;; A password with a question mark in it is read as a setting.
      (when bad
        (error 'database
          (if (secret-setting? (car bad))
              (format "The URL sets ~a, which cannot be kept with a connection" (car bad))
              "The URL has a setting that cannot be kept with a connection")))
      (check-settings settings)
      (values settings password))))

(define (shown-url text)
  (unless (string? text) (assertion-violation 'database/definitions:shown-url "not a string" text))
  (url-without-password text))

(define (shown-refused-url text)
  (unless (string? text) (assertion-violation 'database/definitions:shown-refused-url "not a string" text))
  (refused-without-password text))

(define (%definition->datum d)
  (list (%definition-name d) (%definition-kind d) (%definition-settings d) (%definition-reach d) (%definition-environment d) (%definition-password d)))

(define (%datum->definition v) (apply %make-definition v))

(saved:define-saved all '() (lambda (v) (and (list? v) (for-all %valid? v)))
  (lambda (v) (map %definition->datum v)) (lambda (v) (map %datum->definition v)))

(define (named text) (find (lambda (d) (string=? text (%definition-name d))) (all)))

(define (login? v) (%login? v))

;; A password with the identity of the server it was given for, which can
;; be had only for that one.
(define-record-type %login (sealed #t) (fields server password))

(define-values ()
  (begin
    (record-writer (record-type-descriptor %login) (lambda (r port write) (put-string port "#<database login>")))
    (values)))

(define (login server password)
  (unless (and (pair? server) (string? password)) (assertion-violation 'database/definitions:login "not a server and a password"))
  (make-%login server password))

(define (password-for l server)
  (unless (login? l) (assertion-violation 'database/definitions:password-for "not a login" l))
  (and (equal? (%login-server l) server) (%login-password l)))

(define (identity d)
  (%check 'database/definitions:identity d)
  (server-identity (connection-settings (%definition-settings d)) (%definition-reach d)))

(define (%same-server? a b) (guard (c [(not (cancelled? c)) #f]) (equal? (identity a) (identity b))))

(define (kept-password d server)
  (%check 'database/definitions:kept-password d)
  (and (eq? 'kept (%definition-password d)) (database/passwords:kept (%definition-name d) server)))

(define (keep-password! d server password)
  (%check 'database/definitions:keep-password! d)
  (let ([saved (named (%definition-name d))])
    (when (and saved (eq? 'kept (%definition-password saved)) (%same-server? saved d))
      (database/passwords:keep! (%definition-name d) server password))))

(define (put! d)
  (%check 'database/definitions:put! d)
  (let ([old (named (%definition-name d))])
    (unless (and (eq? 'kept (%definition-password d)) (or (not old) (%same-server? old d)))
      (database/passwords:forget! (%definition-name d))))
  (saved:set! all
    (if (named (%definition-name d))
        (map (lambda (old) (if (string=? (%definition-name old) (%definition-name d)) d old)) (all))
        (append (all) (list d))))
  (changed))

(define (remove! d)
  (%check 'database/definitions:remove! d)
  (database/passwords:forget! (%definition-name d))
  (saved:set! all (remp (lambda (old) (string=? (%definition-name old) (%definition-name d))) (all)))
  (changed))
