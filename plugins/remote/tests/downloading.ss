(import (tuna) (test) (test-runner) (options) (tables) (ask) (echo-area) (jobs) (files) (buffers) (document) (downloads) (remote) (remote-test) (downloads-test))

(remote-test:set-up!)
(options:unset! remote:server-program)
(remote-test:answer! (lambda () #t))
(remote-test:write-text! (string-append remote-test:box "/a.txt") "one\n")

(define told '())
(options:set! ask:message-writer (lambda (text) (set! told (cons text told)) (echo-area:message! "~a" text)))
(define (take-told!) (let ([texts (reverse told)]) (set! told '()) texts))

(define asked-to-download '())
(options:set! ask:y-or-n-reader (lambda (question) (set! asked-to-download (cons question asked-to-download)) #f))

(downloads-test:serve!)
(define released (downloads-test:fixture "tuna-remote-server"))
(downloads-test:write-file! released (remote-test:read-text remote-test:program))
(tables:set! downloads:artifacts 'remote:server
  (downloads:artifact "Tuna's remote server" "test"
    [any (downloads:file (downloads-test:address "moved" released) (downloads-test:sha256 released) (downloads-test:size released)
           "tuna-remote-server")]))

(define (fetches) (downloads-test:requests "moved" released))
(define (kept) (let ([folder (string-append remote-test:box "/.cache/tuna-remote-server")]) (if (file-exists? folder) (directory-list folder) '())))

(define (refusal thunk)
  (let ([message #f])
    (test-runner:reports-during (lambda () (set! message (guard (c [(message-condition? c) (condition-message c)]) (thunk) 'none))))
    message))

(define %uname (string-append (getenv "HOME") "/uname"))
(define (pretend-system! name machine)
  (unless (file-exists? %uname) (mkdir %uname))
  (remote-test:write-text! (string-append %uname "/uname") (format "#!/bin/sh\ncase $1 in -s) echo ~a;; -m) echo ~a;; esac\n" name machine))
  (chmod (string-append %uname "/uname") #o755)
  (remote-test:ssh-first! (string-append "PATH=" %uname ":$PATH")))

(test "a computer that is not Linux on x86-64 is told by its system's name, and nothing is downloaded or copied there"
  (for-each
    (lambda (system)
      (pretend-system! (car system) (cdr system))
      (check-equal? (format "on ssh:box: not connected: Tuna's remote server does not run on ~a ~a (M-x remote:connect tries again)" (car system) (cdr system))
        (refusal (lambda () (remote:connect "box")))))
    '(("Darwin" . "arm64") ("Linux" . "aarch64")))
  (check-equal? '(0 () ()) (list (fetches) (kept) (take-told!))))

(test "with downloads:when-missing never, nothing is downloaded and the reason is told"
  (remote-test:ssh-first! ":")
  (options:set! downloads:when-missing (downloads:missing never))
  (check-equal? "on ssh:box: not connected: Tuna's remote server is not downloaded; downloads:fetch fetches it (M-x remote:connect tries again)"
    (refusal (lambda () (remote:connect "box"))))
  (options:unset! downloads:when-missing)
  (check-equal? 0 (fetches)))

(test "the first yes downloads the released program and puts it there, asking nothing more, and the words about it go once it is there"
  (remote-test:take-asked!)
  (take-told!)
  (let ([b (files:visit (string-append "/ssh:first:" remote-test:box "/a.txt"))])
    (check-equal? "one\n" (document:text (buffers:document b))))
  (check-equal? '(1 ()) (list (length (remote-test:take-asked!)) asked-to-download))
  (check-equal? (list (downloads-test:sha256 released)) (kept))
  (check-equal? '("Downloading Tuna's remote server test…" "Downloaded Tuna's remote server test" "Putting Tuna's remote server on first")
    (take-told!))
  (check-equal? #f (equal? "Putting Tuna's remote server on first" (echo-area:current-message)))
  (check-equal? 1 (fetches)))

(test "another computer is given the one already downloaded"
  (let ([fetched (fetches)])
    (delete-file (string-append remote-test:box "/.cache/tuna-remote-server/" (downloads-test:sha256 released)))
    (files:visit (string-append "/ssh:second:" remote-test:box "/a.txt"))
    (check-equal? (list fetched (list (downloads-test:sha256 released))) (list (fetches) (kept)))))
