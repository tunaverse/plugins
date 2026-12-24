#!tuna
(import (options) (ask) (processes) (remote))

;; An ssh that reaches a folder of the test's home in place of another
;; computer, and there a server that speaks through its input and output,
;; so it ends as the connection does.
(define box (string-append (getenv "HOME") "/box"))

(define %bin (string-append (getenv "HOME") "/bin"))

(define %serve
  '(begin
     (import (chezscheme) (remote-server serving))
     (let ([in (standard-input-port)] [out (standard-output-port)])
       (put-bytevector out (string->utf8 "ready\n"))
       (flush-output-port out)
       (serve-connection! (make-server (lambda () (exit 0)))
         (lambda () (get-bytevector-some in))
         (lambda (bytes) (put-bytevector out bytes) (flush-output-port out))
         void))))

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

(define (ssh-first! shell-line)
  (%write-program! (string-append %bin "/ssh")
    (string-append "#!/bin/sh\necho login >> \"$HOME/logins\"; echo \"$*\" | grep -o 'connect [0-9a-f]*' >> \"$HOME/ids\"\nPATH=" %linux ":$PATH\n" shell-line "\n"
      "while [ \"$1\" != -- ]; do shift; done\n"
      "export HOME=" box "; cd; echo $$ > ../server-pid; exec sh -c \"$3\"\n")))

(define (logins)
  (let ([file (string-append (getenv "HOME") "/logins")])
    (if (file-exists? file) (quotient (string-length (read-text file)) 6) 0)))

(define (ids)
  (call-with-input-file (string-append (getenv "HOME") "/ids")
    (lambda (p) (let loop () (let ([line (get-line p)]) (if (eof-object? line) '() (cons line (loop))))))))

(define (signal-server! signal)
  (processes:run "kill" (list signal (let ([pid (read-text (string-append (getenv "HOME") "/server-pid"))]) (substring pid 0 (- (string-length pid) 1))))))

(define (kill-server!) (signal-server! "-KILL"))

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

(define (set-up!)
  (mkdir box)
  (mkdir %bin)
  (mkdir %linux)
  (%write-program! (string-append %linux "/uname") "#!/bin/sh\ncase $1 in -s) echo Linux;; -m) echo x86_64;; esac\n")
  (putenv "PATH" (string-append %bin ":" (getenv "PATH")))
  (ssh-first! ":")
  (let ([script (string-append (getenv "HOME") "/serve.ss")])
    (write-text! script (format "(library-directories '~s)\n~s\n" (library-directories) %serve))
    (%write-program! program (format "#!/bin/sh\nexec '~a' --script '~a'\n" (car (command-line)) script)))
  (options:set! remote:server-program (cons program (sha256 program))))

(options:set! ask:message-writer (lambda (text) (void)))
