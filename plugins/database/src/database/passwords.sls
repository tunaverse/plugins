#!tuna
(plugin (database passwords))
(import (plugins))

(define %folder (string-append (plugins:data-folder) "/database/passwords"))

;; A connection's name may be one a file cannot have, such as "..".
(define (%file name)
  (string-append %folder "/"
    (apply string-append
      (map (lambda (b)
             (let ([c (integer->char b)])
               (if (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\- #\_))) (string c) (format "%~2,'0x" b))))
           (bytevector->u8-list (string->utf8 name))))))

(define (%check who name) (unless (string? name) (assertion-violation who "not a connection's name" name)))

(define (%make-folder! path)
  (unless (file-directory? path)
    (%make-folder! (path-parent path))
    (guard (c [(file-directory? path) (void)]) (mkdir path #o700))))

(define (%check-server who server) (unless (pair? server) (assertion-violation who "not a server's identity" server)))

;; The file names the server the password is for, and gives it for no
;; other: its own name outlasts the definition, and a Mac's disk takes
;; Shop and shop for one.
(define (kept name server)
  (%check 'database/passwords:kept name)
  (%check-server 'database/passwords:kept server)
  (let ([file (%file name)])
    (and (file-exists? file)
         (let ([kept (guard (c [(not (cancelled? c)) #f])
                       (call-with-port (open-file-input-port file (file-options) (buffer-mode block) (native-transcoder)) read))])
           (and (list? kept) (fx= (length kept) 2) (string? (cadr kept)) (equal? server (car kept)) (cadr kept))))))

;; Written beside the old one and then put in its place, so that nobody
;; reads half of it.
(define (keep! name server password)
  (%check 'database/passwords:keep! name)
  (%check-server 'database/passwords:keep! server)
  (unless (string? password) (assertion-violation 'database/passwords:keep! "not a password"))
  (%make-folder! %folder)
  (chmod %folder #o700)
  (let* ([file (%file name)] [new (format "~a.~a.new" file (get-process-id))])
    (delete-file new #f)
    (guard (c [#t (delete-file new #f) (raise c)])
      (call-with-port
        (open-file-output-port new (file-options perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write) (buffer-mode block) (native-transcoder))
        (lambda (port) (write (list server password) port)))
      (rename-file new file))))

;; What .pgpass, or another file so written, says for a server, or #f, as
;; libpq reads it, for where libpq is given another name of the server.
;; file is #f for the user's own.
(define (in-pgpass file host port database user)
  (define (part line i)
    (let loop ([i i] [letters '()])
      (cond
        [(or (fx>= i (string-length line)) (char=? #\: (string-ref line i))) (values (list->string (reverse letters)) (fx+ i 1) (equal? letters '(#\*)))]
        [(and (char=? #\\ (string-ref line i)) (fx< (fx+ i 1) (string-length line))) (loop (fx+ i 2) (cons (string-ref line (fx+ i 1)) letters))]
        [else (loop (fx+ i 1) (cons (string-ref line i) letters))])))
  (define (password-in line)
    (let match ([wanted (list host port database user)] [i 0])
      (let-values ([(text next any?) (part line i)])
        (cond [(null? wanted) text] [(or any? (string=? text (car wanted))) (match (cdr wanted) next)] [else #f]))))
  (let ([file (or file (string-append (or (getenv "HOME") "") "/.pgpass"))])
    (and (file-regular? file) (fx= 0 (fxand #o077 (get-mode file)))
         (call-with-port (open-file-input-port file (file-options) (buffer-mode block) (native-transcoder))
           (lambda (port)
             (let loop ()
               (let ([line (get-line port)])
                 (cond
                   [(eof-object? line) #f]
                   [(and (not (string=? line "")) (not (char=? #\# (string-ref line 0))) (password-in line)) => (lambda (p) (and (not (string=? p "")) p))]
                   [else (loop)]))))))))

(define (forget! name)
  (%check 'database/passwords:forget! name)
  (delete-file (%file name) #f)
  (void))
