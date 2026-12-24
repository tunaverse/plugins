#!tuna
(plugin (remote-test container))
(import (options) (ask) (processes) (timers) (test-runner) (downloads) (remote) (only (host) host-user-home))

;; Another computer in a container of podman, reached as box: its user, user
;; number, shell, home folder and files are not this computer's, which the
;; pretended ones share. TUNA_REMOTE_SERVER names a program to put there in
;; place of the released one.
(define user "ada")
(define home "/srv/people/ada")

(define %containerfile
  "FROM docker.io/library/alpine:3.24
RUN apk add --no-cache openssh-server bash make procps-ng && ssh-keygen -A
RUN mkdir -p /srv/people && adduser -D -u 4321 -s /bin/bash -h /srv/people/ada ada && echo ada:unused | chpasswd
RUN printf 'export FROM_PROFILE=\"of ada\"\\necho hello from the profile\\n' > /srv/people/ada/.bash_profile
CMD [\"/usr/sbin/sshd\", \"-D\", \"-e\"]
")

(define (%file name) (string-append (getenv "HOME") "/" name))

(define (%run program arguments input)
  (let-values ([(status output errors)
                (processes:run program arguments input
                  ;; podman keeps its images in the home folder of the account.
                  (processes:options [separate-stderr #t] [environment (list (cons "HOME" (host-user-home)))]))])
    (values status (utf8->string output) (utf8->string errors))))

(define (%podman . arguments)
  (let-values ([(status output errors) (%run "podman" arguments #f)])
    (unless (eqv? status 0) (error 'remote-test (format "podman ~a: ~a" (car arguments) errors)))
    (without-newline output)))

(define (without-newline text)
  (let ([n (string-length text)]) (if (and (> n 0) (char=? #\newline (string-ref text (- n 1)))) (substring text 0 (- n 1)) text)))

(define %container #f)

(define (%program)
  (let ([own (getenv "TUNA_REMOTE_SERVER")])
    (if (and own (not (string=? own "")))
        own
        (options:with ([downloads:when-missing (downloads:missing always)]) (downloads:fetch! remote:server)))))

(define (%without-podman)
  (cond
    [(not (processes:program-path "podman")) "there is no podman to run another computer with"]
    [(guard (c [#t (condition-message c)])
       (let ([machine (%podman "info" "--format" "{{.Host.Arch}}")])
         (and (not (string=? machine "amd64")) (string-append "Tuna's remote server runs on x86-64, and podman's machine is " machine))))]
    [(guard (c [#t (condition-message c)]) (%program) #f) => (lambda (why) (string-append "there is no remote server to put there: " why))]
    [else #f]))

;; Starts the computer, or skips the test file, saying why.
(define (start!)
  (cond
    [(%without-podman) => test-runner:skip-file]
    [else
     (let ([program (%program)] [key (%file "key")] [ssh (processes:program-path "ssh")])
       (options:set! remote:server-program (cons program (let-values ([(status out errors) (%run "sha256sum" (list program) #f)]) (substring out 0 64))))
       (options:set! ask:yes-or-no-reader (lambda (question) #t))
       (options:set! ask:message-writer (lambda (text) (void)))
       (let-values ([(status out errors) (%run "podman" '("build" "-q" "-t" "localhost/tuna-remote-test" "-") %containerfile)])
         (unless (eqv? status 0) (error 'remote-test (string-append "podman build: " errors))))
       (%run "ssh-keygen" (list "-q" "-t" "ed25519" "-N" "" "-f" key) #f)
       ;; The time limit ends it when the test was ended before it could.
       (set! %container (%podman "run" "-d" "--rm" "--timeout" "300" "-p" "127.0.0.1::22" "-h" "box" "--tmpfs" "/srv/people/ada/.cache:size=24m,mode=0777" "localhost/tuna-remote-test"))
       (on-box "mkdir -p /srv/people/ada/.ssh && cat > /srv/people/ada/.ssh/authorized_keys && chown -R ada /srv/people/ada && chmod 700 /srv/people/ada/.ssh && chmod 600 /srv/people/ada/.ssh/authorized_keys"
         (call-with-input-file (string-append key ".pub") get-string-all))
       (let* ([address (%podman "port" %container "22")] [port (let loop ([i (- (string-length address) 1)]) (if (char=? #\: (string-ref address i)) (substring address (+ i 1) (string-length address)) (loop (- i 1))))]
              [bin (%file "bin")])
         (mkdir bin)
         (call-with-output-file (string-append bin "/ssh")
           (lambda (p)
             (put-string p
               (format "#!/bin/sh\nexec '~a' -F none -o HostName=127.0.0.1 -o Port=~a -o User=ada -o IdentityFile='~a' -o IdentitiesOnly=yes -o StrictHostKeyChecking=accept-new -o UserKnownHostsFile='~a' -o LogLevel=ERROR \"$@\"\n"
                 ssh port key (%file "known_hosts")))))
         (chmod (string-append bin "/ssh") #o755)
         (putenv "PATH" (string-append bin ":" (getenv "PATH")))
         (test-runner:wait-until (lambda () (let-values ([(status out errors) (processes:run (string-append bin "/ssh") '("box" "true") #f)]) (eqv? status 0))))))]))

;; The disk that Tuna keeps its program and libraries on there is small.
(define (fill-disk!) (on-box "cat /dev/zero > /srv/people/ada/.cache/filling; true"))
(define (empty-disk!) (on-box "rm /srv/people/ada/.cache/filling"))

;; What LINE, run there as root, prints.
(define on-box
  (case-lambda
    [(line) (on-box line "")]
    [(line input)
     (let-values ([(status out errors) (%run "podman" (list "exec" "-i" %container "sh" "-c" line) input)])
       (without-newline out))]))

(define (pause!) (%podman "pause" %container))
(define (unpause!) (%podman "unpause" %container))

;; Chez's own system, since nothing can wait as Tuna ends.
(define (%remove!) (when %container (system (format "HOME='~a' podman rm -f -t 0 ~a >/dev/null 2>&1" (host-user-home) %container))))

(on-exit %remove!)
