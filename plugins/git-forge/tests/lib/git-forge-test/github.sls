#!tuna
(plugin (git-forge-test github))
(import (git-forge) (processes) (test-runner) (options) (libcurl) (json))

(define token "test-token-4f1c9a")

(define host "github.example")

(define (%beside name) (string-append (path-parent (module-file '(git-forge-test github))) "/" name))

(define %home (string-append (getenv "HOME") "/gh"))

(define (%write! path text)
  (call-with-port (open-file-output-port path (file-options no-fail) (buffer-mode block) (native-transcoder))
    (lambda (out) (put-string out text))))

(define (%read path)
  (if (file-exists? path)
      (let ([text (call-with-input-file path get-string-all)])
        (if (eof-object? text) "" text))
      ""))

(define (install-gh!)
  "Puts a gh first on PATH that gives the token, unless signed out. As gh does, it answers for a host it holds nothing for only with a token for GitHub Enterprise; it holds github.com, the hosts of github.example and those trust! names."
  (unless (file-directory? %home) (mkdir %home))
  (%write! (string-append %home "/gh")
    (string-append "#!/bin/sh\n"
                   "echo \"$*\" >> " %home "/calls\n"
                   "[ -f " %home "/signed-out ] && { echo 'no oauth token found' >&2; exit 1; }\n"
                   "for last; do :; done\n"
                   "case $last in github.com|github.example|*.ghe.com) ;; *) grep -qxF \"$last\" " %home "/hosts 2>/dev/null"
                   " || [ -n \"$GH_ENTERPRISE_TOKEN\" ] || { echo \"no oauth token found for $last\" >&2; exit 1; } ;; esac\n"
                   "echo " token "\n"))
  (chmod (string-append %home "/gh") #o755)
  (putenv "PATH" (string-append %home ":" (getenv "PATH"))))

(define (gh-calls) (%read (string-append %home "/calls")))

(define (trust! hosts)
  "Signs the gh of install-gh! in to HOSTS as well, and to no other it had been."
  (%write! (string-append %home "/hosts") (apply string-append (map (lambda (h) (string-append h "\n")) hosts))))

(define (sign-out!) (%write! (string-append %home "/signed-out") ""))

(define (sign-in!)
  (let ([flag (string-append %home "/signed-out")])
    (when (file-exists? flag) (delete-file flag))))

(define %port #f)
(define %process #f)
(define %client (make-http-client))

(define (start!)
  (set! %process
    (processes:start "python3" (list (%beside "github.py"))
      (processes:line-receiver (lambda (line end) (unless %port (set! %port (string->number line)))))
      (lambda (status) (void))
      (processes:options [query-on-exit #f] [separate-stderr #t])))
  (test-runner:wait-until (lambda () (or %port (processes:status %process)))
    (lambda () (processes:error-output %process)))
  (options:set! git-forge:api-addresses (list (cons host (address)))))

(define (stop!) (processes:stop! %process))

(define (address) (format "http://127.0.0.1:~a/graphql" %port))

(define (%control! path body)
  (utf8->string
    (http-response-body
      (http-request %client "POST" (format "http://127.0.0.1:~a/_ctl/~a" %port path) '() (string->utf8 body)))))

(define (reset!) (%control! "reset" ""))

(define (%route! match body status headers more)
  (%control! "route"
    (json->string
      `(("match" . ,(list->vector match))
        ("status" . ,status)
        ("headers" . ,headers)
        ("body" . ,(if (string? body) body (json->string body)))
        ,@more))))

(define route!
  (case-lambda
    [(match body) (route! match body 200 '())]
    [(match body status headers) (%route! match body status headers '())]))

(define (route-once! match body)
  "Answers the next request holding MATCH with BODY, ahead of the routes there, and no later one."
  (%route! match body 200 '() '(("once" . #t))))

(define (route-slow! match body seconds)
  "Answers a request holding MATCH with BODY after SECONDS."
  (%route! match body 200 '() `(("delay" . ,seconds))))

(define (answer! match name)
  "Answers a request holding MATCH with the recorded answer NAME."
  (route! match (call-with-input-file (%beside (string-append "answers/" name ".json")) get-string-all)))

(define (requests)
  "Returns the requests made since the last reset, each an alist of its path, authorization and text."
  (vector->list (string->json (%control! "log" ""))))
