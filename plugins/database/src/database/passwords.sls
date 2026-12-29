#!tuna
(plugin (database passwords))
(import (plugins) (database private-files))

(define (%file name) (private-file (string-append (plugins:data-folder) "/database/passwords") name))

(define (%check who name) (unless (string? name) (assertion-violation who "not a connection's name" name)))

(define (%check-server who server) (unless (pair? server) (assertion-violation who "not a server's identity" server)))

;; The file names the server the password is for, and gives it for no
;; other: its own name outlasts the definition, and a Mac's disk takes
;; Shop and shop for one.
(define (kept name server)
  (%check 'database/passwords:kept name)
  (%check-server 'database/passwords:kept server)
  (let* ([text (read-private-file (%file name))] [kept (and text (guard (c [(not (cancelled? c)) #f]) (read (open-input-string text))))])
    (and (list? kept) (fx= (length kept) 2) (string? (cadr kept)) (equal? server (car kept)) (cadr kept))))

(define (keep! name server password)
  (%check 'database/passwords:keep! name)
  (%check-server 'database/passwords:keep! server)
  (unless (string? password) (assertion-violation 'database/passwords:keep! "not a password"))
  (write-private-file! (%file name) (format "~s" (list server password))))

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
