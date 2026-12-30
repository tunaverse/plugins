#!tuna
(plugin (git-forge-test repositories))
(import (git) (processes))

(define root (string-append (getenv "HOME") "/forge"))

(define (run! folder . arguments)
  (let-values ([(status out err)
                (processes:run "git" (append (list "-C" folder "-c" "init.defaultBranch=main" "-c" "user.name=Ada"
                                               "-c" "user.email=ada@example.com" "-c" "commit.gpgsign=false")
                                       arguments)
                  #f (processes:options [separate-stderr #t]))])
    (unless (eqv? status 0)
      (errorf 'git "~s failed: ~a" arguments (utf8->string err)))
    (let ([text (utf8->string out)])
      (if (and (fx> (string-length text) 0) (char=? (string-ref text (fx- (string-length text) 1)) #\newline))
          (substring text 0 (fx- (string-length text) 1))
          text))))

(define (write! folder name text)
  (call-with-port (open-file-output-port (string-append folder "/" name) (file-options no-fail) (buffer-mode block)
                    (native-transcoder))
    (lambda (out) (put-string out text))))

(define (commit! folder name text)
  "Writes TEXT to NAME in FOLDER, commits it and returns the commit."
  (write! folder name text)
  (run! folder "add" name)
  (run! folder "commit" "-q" "-m" (string-append "Change " name))
  (run! folder "rev-parse" "HEAD"))

(define (%folder! path)
  (unless (file-directory? path)
    (%folder! (path-parent path))
    (mkdir path)))

(define (bare name) (string-append root "/" name ".git"))

(define (%bare! name)
  (%folder! (path-parent (bare name)))
  (run! root "init" "-q" "--bare" (bare name))
  (run! (bare name) "config" "uploadpack.allowReachableSHA1InWant" "true"))

(define (%ssh!)
  (let ([path (string-append root "/ssh")])
    (write! root "ssh" (string-append "#!/bin/sh\nfor last; do :; done\ncd " root " && exec sh -c \"$last\"\n"))
    (chmod path #o755)
    path))

(define (address name) (string-append "git@github.example:" name ".git"))

(define (forge! name fork)
  "Makes the repository NAME and its fork FORK, each with main, and returns a folder to make their commits in."
  (%folder! root)
  (%bare! name)
  (%bare! fork)
  (let ([seed (string-append root "/seed-" (path-last fork))])
    (run! root "init" "-q" seed)
    (commit! seed "readme" "hello\n")
    (run! seed "push" "-q" (bare name) "main")
    (run! seed "push" "-q" (bare fork) "main")
    seed))

(define (clone! name folder)
  "Clones the repository NAME into FOLDER as a user of the forge would, and returns FOLDER."
  (let ([ssh (%ssh!)])
    (run! root "-c" (string-append "core.sshCommand=" ssh) "-c" "ssh.variant=simple" "clone" "-q" (address name) folder)
    (run! folder "config" "core.sshCommand" ssh)
    (run! folder "config" "ssh.variant" "simple")
    (run! folder "config" "user.name" "Ada")
    (run! folder "config" "user.email" "ada@example.com")
    (run! folder "config" "commit.gpgsign" "false")
    folder))
