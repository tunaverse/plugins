#!tuna
(plugin downloads-test)
(import (options) (tables) (ask) (processes) (test-runner) (downloads) (downloads-test server))

;; A test file another test launches has a home of its own two folders
;; below the launching test's, and shares its fixtures and downloads.
(define %base (getenv "HOME"))

(define (base) %base)

(define (launched!)
  (set! %base (path-parent (path-parent (getenv "HOME"))))
  (putenv "XDG_CACHE_HOME" (string-append %base "/.cache")))

(define (downloads-folder) (string-append (base) "/.cache/tuna/downloads"))

(define (version-folder name version) (format "~a/~a/~a" (downloads-folder) name version))

(define (run! program . arguments)
  (let-values ([(status output errors) (processes:run program arguments)])
    (unless (eqv? status 0) (errorf 'downloads-test:run! "~a ~s: ~a" program arguments (utf8->string output)))
    (utf8->string output)))

(define (write-file! path text)
  (let make ([folder (path-parent path)])
    (unless (or (string=? folder "") (file-directory? folder))
      (make (path-parent folder))
      (mkdir folder)))
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define (read-file path)
  (let ([text (call-with-input-file path get-string-all)])
    (if (eof-object? text) "" text)))

(define (sha256 path) (substring (run! "sha256sum" path) 0 64))

(define (size path) (call-with-port (open-file-input-port path) port-length))

(define (fixture name) (string-append (base) "/fixtures/" name))

;; A launched test's Tuna downloads from the launching test's server, so
;; the port is kept in a file the two share.
(define %server #f)

(define (port-file) (string-append (base) "/server-port"))

(define (serve!)
  (set! %server (start-file-server (string-append (base) "/fixtures")))
  (on-exit (lambda () (file-server-stop! %server)))
  (write-file! (port-file) (number->string (file-server-port %server))))

(define (host) (format "127.0.0.1:~a" (call-with-input-file (port-file) read)))

(define (fixture-name path) (substring path (string-length (fixture "")) (string-length path)))

(define address
  (case-lambda
    [(path) (address "files" path)]
    [(route path) (format "http://~a/~a/~a" (host) route (fixture-name path))]))

(define (requests route path) (file-server-requests %server route (fixture-name path)))

(define (open-gates!) (file-server-open-gates! %server))

(define (archive! name files)
  (let ([folder (fixture (string-append name ".d"))] [path (fixture name)])
    (for-each (lambda (file) (write-file! (string-append folder "/" (car file)) (cdr file))) files)
    (apply run! "tar" "-czf" path "-C" folder (map car files))
    path))

(define (unpacked-size files) (apply + (map (lambda (file) (string-length (cdr file))) files)))

(define (file-entry path name) (downloads:file (address path) (sha256 path) (size path) name))

(define tool-files '(("bin/tool" . "#!/bin/sh\necho tool\n") ("share/notes.txt" . "notes\n")))

(define (tool-archive) (fixture "tool.tar.gz"))

(define (make-tool-archive!) (archive! "tool.tar.gz" tool-files))

(define define-tool!
  (case-lambda
    [(version) (define-tool! version "files")]
    [(version route)
     (let ([entry (lambda ()
                    (downloads:archive (address route (tool-archive)) (sha256 (tool-archive)) (size (tool-archive))
                      (unpacked-size tool-files) "bin/tool"))])
       (tables:set! downloads:artifacts 'test:tool
         (downloads:artifact "the test tool" version
           [linux-x86_64 (entry)] [linux-aarch64 (entry)] [macos-x86_64 (entry)] [macos-aarch64 (entry)])))]))

(define (path-of! name programs)
  (let ([folder (string-append (getenv "HOME") "/" name)])
    (unless (file-directory? folder) (mkdir folder))
    (for-each (lambda (program)
                (let ([link (string-append folder "/" program)])
                  (unless (file-exists? link)
                    (run! "ln" "-s" (processes:program-path program) link))))
              programs)
    folder))

(define (with-path path thunk)
  (let ([before (getenv "PATH")])
    (putenv "PATH" path)
    (let ([result (guard (c [#t (putenv "PATH" before) (raise c)]) (thunk))])
      (putenv "PATH" before)
      result)))

(define %asked '())
(define %told '())
(define %answer #t)
(define %waiting '())

(define (answer! v) (set! %answer v))

(define (take-asked!) (let ([a %asked]) (set! %asked '()) a))

(define (take-told!) (let ([t %told]) (set! %told '()) t))

(define (wait-asked n) (test-runner:wait-until (lambda () (fx>= (length %asked) n))))

(define (resume-asked! v)
  (let ([waiting %waiting])
    (set! %waiting '())
    (for-each (lambda (resume) (resume (lambda () v))) waiting)))

(define (outcome thunk)
  (guard (c [(downloads:not-fetched? c) (list (downloads:not-fetched-reason c) (condition-message c))])
    (thunk)))

(define (fetch name) (outcome (lambda () (downloads:fetch! name))))

(options:set! ask:y-or-n-reader
  (lambda (question)
    (set! %asked (append %asked (list question)))
    (case %answer
      [(wait) (suspend (lambda (resume) (set! %waiting (append %waiting (list resume)))))]
      [(quit) (raise (make-cancelled 'quit))]
      [else %answer])))

(options:set! ask:message-writer (lambda (text) (set! %told (append %told (list text)))))
