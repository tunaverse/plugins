#!tuna
(plugin (database reach))
(import (processes) (askpass) (program-requests) (database driver))

(define %self (current-owner))

(define (%refuse message . arguments)
  (raise (failure-of 'lost #f (apply format message arguments) #f #f #f)))

(define (%lines text)
  (let loop ([i 0] [from 0] [lines '()])
    (cond
      [(fx= i (string-length text)) (reverse (cons (substring text from i) lines))]
      [(memv (string-ref text i) '(#\newline #\return)) (loop (fx+ i 1) (fx+ i 1) (cons (substring text from i) lines))]
      [else (loop (fx+ i 1) from lines)])))

(define (%last-line text)
  (fold-left (lambda (last line) (if (for-all char-whitespace? (string->list line)) last line)) #f (%lines text)))

;;; Through ssh

;; A socket in a folder only the user can enter, where a port would be open
;; to every user of this computer.
(define-record-type (%tunnel %make-tunnel tunnel?)
  (sealed #t)
  (fields folder process (mutable open?) (mutable said)))

(define (%new-folder)
  (let ([bytes (call-with-port (open-file-input-port "/dev/urandom") (lambda (p) (get-bytevector-n p 8)))]
        [parent (let ([runtime (getenv "XDG_RUNTIME_DIR")]) (if (and runtime (file-directory? runtime)) runtime "/tmp"))])
    (let ([folder (format "~a/tuna-database-~(~{~2,'0x~}~)" parent (bytevector->u8-list bytes))])
      (mkdir folder #o700)
      folder)))

(define (%delete-folder! folder)
  (when (file-directory? folder)
    (for-each (lambda (name) (delete-file (string-append folder "/" name) #f)) (directory-list folder))
    (delete-directory folder #f)))

(define (%socket folder port) (format "~a/.s.PGSQL.~a" folder port))

;; host is what the computer reached calls the server: a name, an address
;; or, as libpq has it, the folder of a socket.
(define (%target host port)
  (cond
    [(char=? #\/ (string-ref host 0)) (%socket host port)]
    [(memv #\: (string->list host)) (format "[~a]:~a" host port)]
    [else (format "~a:~a" host port)]))

(define %ready "tuna-database-ready")

;; A login of its own, since one shared with others would keep the forward
;; after this ssh has ended. ssh runs LocalCommand once it listens.
(define (%ssh-arguments computer folder host port)
  (list "-N" "-T" "-S" "none" "-o" "ClearAllForwardings=no" "-o" "RemoteCommand=none" "-o" "ForwardAgent=no" "-o" "ForwardX11=no"
        "-o" "PermitLocalCommand=yes" "-o" (string-append "LocalCommand=echo " %ready) "-o" "ServerAliveInterval=10"
        "-o" "ServerAliveCountMax=3" "-L" (format "~a:~a" (%socket folder port) (%target host port)) "--" computer))

(define (said t)
  (unless (tunnel? t) (assertion-violation 'database/reach:said "not a tunnel" t))
  (%tunnel-said t))

(define (open-tunnel computer host port)
  (unless (and (string? computer) (string? host) (fx> (string-length host) 0) (string? port))
    (assertion-violation 'database/reach:open-tunnel "not a computer, a host and a port" computer host port))
  (unless (processes:program-path "ssh") (%refuse "ssh is not installed"))
  (let ([folder (%new-folder)] [task (current-task)] [requests (program-requests:output-wrapper)]
        [process #f] [tunnel #f] [said #f] [resume #f])
    (define (go-on! . arguments) (when resume (let ([r resume]) (set! resume #f) (r void))))
    (define (heed-output line end) (when (and (string? line) (string=? line %ready)) (go-on!)))
    (define (heed-error line end)
      (when (and (string? line) (not (for-all char-whitespace? (string->list line))))
        (set! said line)
        (when tunnel (%tunnel-said-set! tunnel line))))
    (define (ended! status)
      (program-requests:program-ended! requests)
      (when tunnel (%tunnel-open?-set! tunnel #f))
      (%delete-folder! folder)
      (go-on!))
    (define (start!)
      (processes:start "ssh" (%ssh-arguments computer folder host port) (requests (processes:line-receiver heed-output)) ended!
        (processes:options [separate-stderr #t] [query-on-exit #f]
                           [environment (append (program-requests:environment) (askpass:environment))])
        (requests (processes:line-receiver heed-error))))
    (dynamic-wind
      void
      (lambda ()
        (suspend
          (lambda (r)
            (set! resume r)
            (set! process (call-as-owner %self start!))))
        (unless (and (not (processes:status process)) (file-exists? (%socket folder port)))
          (%refuse "ssh to ~a: ~a" computer (or said "it could not listen for connections")))
        (set! tunnel (%make-tunnel folder process #t said)))
      (lambda ()
        (unless (or tunnel (memq (task-state task) '(paused woken)))
          (if process (processes:stop! process) (%delete-folder! folder)))))
    tunnel))

(define (tunnel-open? t)
  (unless (tunnel? t) (assertion-violation 'database/reach:tunnel-open? "not a tunnel" t))
  (%tunnel-open? t))

(define (tunnel-host t)
  (unless (tunnel? t) (assertion-violation 'database/reach:tunnel-host "not a tunnel" t))
  (%tunnel-folder t))

(define (close-tunnel! t)
  (unless (tunnel? t) (assertion-violation 'database/reach:close-tunnel! "not a tunnel" t))
  (when (%tunnel-open? t)
    (%tunnel-open?-set! t #f)
    (processes:stop! (%tunnel-process t))
    (%delete-folder! (%tunnel-folder t))))

;;; To a container

(define %inspection "{{.State.Running}}{{range .NetworkSettings.Networks}} {{.IPAddress}}{{end}}")

(define (%words text)
  (let loop ([chars (string->list text)] [word '()] [words '()])
    (define (with-word) (if (null? word) words (cons (list->string (reverse word)) words)))
    (cond
      [(null? chars) (reverse (with-word))]
      [(char-whitespace? (car chars)) (loop (cdr chars) '() (with-word))]
      [else (loop (cdr chars) (cons (car chars) word) words)])))

(define (container-address name)
  (unless (string? name) (assertion-violation 'database/reach:container-address "not a container's name" name))
  (let ([programs (filter processes:program-path '("docker" "podman"))])
    (when (null? programs) (%refuse "neither docker nor podman is installed"))
    (let loop ([programs programs] [found #f])
      (if (null? programs)
          (%refuse "~a" (or found (format "there is no container ~a" name)))
          (let-values ([(status output errors)
                        (call-as-owner %self
                          (lambda ()
                            (processes:run (car programs) (list "container" "inspect" "--format" %inspection "--" name) #f
                              (processes:options [separate-stderr #t]))))])
            (let ([words (%words (utf8->string output))])
              (cond
                [(not (eqv? status 0)) (loop (cdr programs) (or found (let ([line (%last-line (utf8->string errors))]) (and line (format "~a: ~a" (car programs) line)))))]
                [(not (equal? (car words) "true")) (%refuse "the container ~a is not running" name)]
                [(null? (cdr words)) (%refuse "the container ~a has no address this computer can reach; publish its port and connect to localhost" name)]
                [else (cadr words)])))))))
