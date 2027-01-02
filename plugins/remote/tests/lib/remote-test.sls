#!tuna
(plugin remote-test)
(import (options) (ask) (processes) (remote) (only (plugins files) runtime-folder) (only (store) make-folders!) (plugins) (processes-test holding))

;; An ssh that reaches a folder of the test's home in place of another
;; computer, and there a program that does in Scheme what the released one
;; does in C, on systems that one does not run on too.
(define box (string-append (getenv "HOME") "/box"))

(define %bin (string-append (getenv "HOME") "/bin"))

;; Where the pretended computer has its sockets, whose paths are limited.
;; Two Tunas reach one such computer when REMOTE_TEST_SOCKETS names it.
(define sockets (or (getenv "REMOTE_TEST_SOCKETS") (string-append (runtime-folder) "/" (plugins:instance-key))))

(define %program
  '(begin
     (import (chezscheme) (net) (net unix) (only (process) spawn-process process-options) (only (remote-server main) serve-forever))
     (define program (car (command-line-arguments)))
     (define what (cadr (command-line-arguments)))
     (define arguments (cddr (command-line-arguments)))
     (define (path id ending) (string-append (getenv "TUNA_TMPDIR") "/" id ending))
     (define (connected id) (guard (c [#t #f]) (unix-connect (path id ".socket"))))
     (define (beside-home id ending) (string-append (path-parent (getenv "HOME")) "/" id ending))
     (define (pid-of id) (call-with-input-file (beside-home id ".pid") get-line))
     (define (say line) (display line) (newline) (flush-output-port (current-output-port)))
     (define (started id)
       (when (file-exists? (path id ".socket")) (delete-file (path id ".socket")))
       (unless (file-directory? (getenv "TUNA_TMPDIR")) (mkdir (getenv "TUNA_TMPDIR") #o700))
       ;; The runner deletes a test's home when its file has ended, also when
       ;; that failed or ran out of time, so this ends what the test left. A
       ;; holder ends once its folder is gone.
       (spawn-process "sh"
         (list "-c"
           (format "'~a' --serve ~a 2>>'~a' & echo $! > '~a'; while [ -e '~a' ]; do sleep 1; done; rm -rf '~a'; pkill -KILL -f 'serve ~a'"
             program id (beside-home id ".log") (beside-home id ".pid") program (getenv "TUNA_TMPDIR") id))
         (process-options [stdin 'null] [stdout 'null] [stderr 'null] [new-session #t]))
       (let wait ([n 0])
         (or (connected id)
             (begin
               (when (> n 1000) (error 'connect "the server did not start"))
               (sleep (make-time 'time-duration 10000000 0))
               (wait (+ n 1))))))
     ;; Chez's own exit waits for a thread that reads.
     (define leave (begin (load-shared-object #f) (foreign-procedure "_exit" (int) void)))
     (define (relay s)
       (let ([in (standard-input-port)] [out (standard-output-port)]
             [carries (string->number (or (getenv "REMOTE_TEST_CARRIES") ""))])
         (fork-thread
           (lambda ()
             (let loop ()
               (let ([bytes (get-bytevector-some in)])
                 (when (and carries (bytevector? bytes))
                   (when (< carries (bytevector-length bytes)) (sleep (make-time 'time-duration 0 20)) (leave 0))
                   (set! carries (- carries (bytevector-length bytes))))
                 (when (or (eof-object? bytes) (guard (c [#t #t]) (socket-send s bytes) #f)) (leave 0))
                 (loop)))))
         (let loop ()
           (let ([bytes (guard (c [#t (eof-object)]) (socket-receive s 65536))])
             (when (eof-object? bytes) (leave 0))
             (put-bytevector out bytes)
             (flush-output-port out)
             (loop)))))
     (define (end! id)
       (let ([s (connected id)])
         (when s
           (socket-send s #vu8(0 0 0 8 #x81 #xd9 1 #x18 #x63 101 110 100))
           (unless (socket-wait-input s 5)
             (say (string-append "stuck " id))
             (cond
               [(equal? "end" (get-line (current-input-port)))
                (system (string-append "kill -KILL " (pid-of id)))
                (say (string-append "ended " id))]
               [else (say (string-append "stays " id))])))))
     (cond
       [(string=? what "--serve")
        (command-line (list program))
        (serve-forever program (path (car arguments) ".socket"))]
       [(string=? what "end") (for-each end! arguments)]
       [else
        (let ([s (or (connected (car arguments)) (started (car arguments)))])
          (say "ready")
          (relay s))])))

(define (write-text! path text) (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define (read-text path) (call-with-input-file path (lambda (p) (let ([text (get-string-all p)]) (if (eof-object? text) "" text)))))

;; The pretended computer is Linux on x86-64, whichever runs the tests.
(define %linux (string-append (getenv "HOME") "/linux"))

(define (%write-program! path text)
  (write-text! path text)
  (chmod path #o755))

(define (sha256 path)
  (let-values ([(status output errors) (processes:run "sha256sum" (list path))])
    (substring (utf8->string output) 0 64)))

(define program (string-append (getenv "HOME") "/server"))

;; The programs put on the pretended computer.
(define (programs)
  (filter (lambda (name) (fx= 64 (string-length name))) (directory-list (string-append box "/.cache/tuna-remote-server"))))

(define (ssh-first! shell-line)
  (%write-program! (string-append %bin "/ssh")
    (string-append "#!/bin/sh\necho login >> \"$HOME/logins\"; echo \"$*\" | grep -o 'connect [0-9a-f]*' >> \"$HOME/ids\"\nPATH=" %linux ":$PATH\n" shell-line "\n"
      "while [ \"$1\" != -- ]; do shift; done\n"
      "export HOME=" box " SHELL=/bin/sh ENV=" box "/.shrc TUNA_TMPDIR=" sockets "; cd; echo $$ > ../line-pid; exec sh -c \"$3\"\n")))

;; The next connection carries no more than BYTES to the server and then says
;; nothing more, as before a cut is seen.
(define (carry-first! bytes) (ssh-first! (format "export REMOTE_TEST_CARRIES=~a" bytes)))

(define (logins)
  (let ([file (string-append (getenv "HOME") "/logins")])
    (if (file-exists? file) (quotient (string-length (read-text file)) 6) 0)))

(define (ids)
  (call-with-input-file (string-append (getenv "HOME") "/ids")
    (lambda (p) (let loop () (let ([line (get-line p)]) (if (eof-object? line) '() (cons (substring line 8 (string-length line)) (loop))))))))

(define (last-id) (car (reverse (ids))))

(define (%signal! signal pid-file)
  (let* ([text (read-text pid-file)] [pid (substring text 0 (- (string-length text) 1))])
    (if (string=? signal "-STOP")
        (processes-test/holding:stop-until-continued! (string->number pid))
        (processes:run "kill" (list signal pid)))))

(define (signal-server! signal) (%signal! signal (string-append (getenv "HOME") "/" (last-id) ".pid")))

(define (kill-server!) (signal-server! "-KILL"))

;; What the connection holds is lost, or, with -STOP, it says nothing
;; more; the server lives.
(define (signal-line! signal) (%signal! signal (string-append (getenv "HOME") "/line-pid")))

(define %kill (foreign-procedure "kill" (int int) int))

(define (kill-self!) (%kill ((foreign-procedure "getpid" () int)) 9))

;; As macOS refuses a signal to a program that is ending; the program ends
;; here all the same. No winder takes the advice off, since one also runs
;; at each pause of THUNK.
(define (refusing-kills thunk)
  (define (refuse next process name) (next process name) (error 'processes:signal! "not permitted"))
  (advice-add! processes:signal! refuse)
  (guard (c [#t (advice-remove! processes:signal! refuse) (raise c)])
    (let ([result (thunk)])
      (advice-remove! processes:signal! refuse)
      result)))

(define %asked '())

(define (answer! reply)
  (options:set! ask:yes-or-no-reader (lambda (question) (set! %asked (cons question %asked)) (reply))))

(define (take-asked!) (let ([questions (reverse %asked)]) (set! %asked '()) questions))

;; Ends what a Tuna whose home was HOME left on the pretended computer: a
;; holder whose folder is gone ends.
(define (clean-up! home)
  (processes:run "sh"
    (list "-c" "for f in \"$1\"/*.pid; do kill -KILL $(cat \"$f\"); done; rm -rf \"$(cat \"$1/sockets\")\"" "sh" home)))

(define (set-up!)
  (write-text! (string-append (getenv "HOME") "/sockets") sockets)
  (for-each (lambda (folder) (unless (file-directory? folder) (mkdir folder))) (list box %bin %linux))
  (make-folders! sockets #o700)
  ;; An interactive sh reads the file that ENV names. macOS's sh is bash,
  ;; whose prompt is another, and which passes no PS1 on when it runs a
  ;; script.
  (write-text! (string-append box "/.shrc") "PS1='$ '\n")
  (%write-program! (string-append %linux "/uname") "#!/bin/sh\ncase $1 in -s) echo Linux;; -m) echo x86_64;; esac\n")
  (putenv "PATH" (string-append %bin ":" (getenv "PATH")))
  (ssh-first! ":")
  (let ([script (string-append (getenv "HOME") "/program.ss")] [tuna (car (command-line))])
    (write-text! script (format "(library-directories '~s)\n~s\n" (library-directories) %program))
    (%write-program! program
      (format "#!/bin/sh\ncase $1 in --script) exec '~a' \"$@\";; esac\nexec '~a' --script '~a' \"$0\" \"$@\"\n" tuna tuna script)))
  (options:set! remote:server-program (cons program (sha256 program))))

(options:set! ask:message-writer (lambda (text) (void)))
