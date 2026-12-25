#!tuna
(import (tuna) (test) (test-runner) (timers) (hooks) (jobs) (files) (buffers) (processes) (terminal) (terminal-test) (remote-test container))

(remote-test/container:start!)

(define on-box remote-test/container:on-box)
(define folder "/ssh:box:/srv/people/ada/src/")
(define (start command) (terminal:start command (processes:options [directory folder])))

(on-box "mkdir -p /srv/people/ada/src/lib && printf 'PS1=\"in $ \"\\necho hello from bashrc\\n' > /srv/people/ada/.bashrc && chown -R ada /srv/people/ada")

(jobs:define-disk-worker (front-of name input emit)
  (may-run-late)
  (import (processes there))
  (emit (foreground-there name)))

(test "of several jobs asked for at once, each finds the libraries it needs there, whichever comes first"
  (let ([ended '()])
    (define (note! e) (set! ended (cons (if (condition? e) (condition-message e) e) ended)))
    ;; The first brings the libraries, and is long on its way.
    (test-runner:reports-during
      (lambda ()
        (for-each (lambda (size) (jobs:start front-of folder (make-bytevector size 0) (lambda (v) (void)) note!)) '(300000 1 1))
        (processes:start "true" '() (lambda (bytes end) (void)) note! (processes:options [directory folder] [held (processes:held-mode drop)]))
        (test-runner:wait-until (lambda () (= 4 (length ended))))))
    (check-equal? '(#f #f #f 0) (list-sort (lambda (a b) (and (not a) b #t)) ended))))

(define marks '())
(hooks:add! terminal:semantic-prompt (lambda (t mark code command) (set! marks (cons (list mark code command) marks))))

(test "the account's own shell starts there, as its user, in the folder, with the user's start files, and Tuna knows its folder and its commands"
  (let ([t (start #f)])
    (terminal-test:wait-for t "in $ ")
    (terminal:send! t "echo $(id -un) $(hostname) $PWD $HOME $0 $TERM $FROM_PROFILE\r")
    (terminal-test:wait-for t "ada box /srv/people/ada/src /srv/people/ada /bin/bash xterm-256color of ada")
    (check (terminal-test:screen-has? t "hello from bashrc"))
    (terminal:send! t "cd lib; false\r")
    (test-runner:wait-until (lambda () (member '(command-end 1 #f) marks)))
    (check-equal? "/ssh:box:/srv/people/ada/src/lib" (terminal:directory t))
    (check (member '(command-start #f "cd lib; false") marks))
    (check-equal? "700 ada" (on-box "stat -c '%a %U' /tmp/tuna-4321/shell"))
    (buffers:kill! t)))

(test "a shell that goes on to another computer reports folders that are not taken"
  (let ([t (start #f)])
    (terminal-test:wait-for t "in $ ")
    (terminal:send! t "printf '\\033]7;file://elsewhere/etc\\007'; read x\r")
    (terminal-test:wait-for t "read x")
    (timers:sleep .5)
    (check-equal? "/ssh:box:/srv/people/ada/src" (terminal:directory t))
    (processes:stop! (terminal:process t))))

(test "with the computer standing still for 15 seconds the shell goes on, and what was typed then is not typed later"
  (let ([t (start #f)] [here (string-append "typed" "-late")])
    (terminal-test:wait-for t "in $ ")
    (terminal:send! t "sleep 5; echo after\r")
    (timers:sleep .5)
    (remote-test/container:pause!)
    (terminal:send! t (string-append "echo " here "\r"))
    (timers:sleep 15)
    (remote-test/container:unpause!)
    (terminal-test:wait-for t "\nafter\nin $ ")
    (timers:sleep 1)
    (check-equal? #f (terminal-test:screen-has? t here))
    (processes:stop! (terminal:process t))))

(define (plain-shell name)
  (set! marks '())
  (let ([t (start #f)])
    (terminal-test:wait-for t "$ ")
    (terminal:send! t "echo $0 in $PWD\r")
    (terminal-test:wait-for t (string-append name " in /srv/people/ada/src"))
    (check-equal? '() marks)
    (processes:stop! (terminal:process t))))

(test "a shell whose scripts cannot be written there runs plain"
  (on-box "rm -r /tmp/tuna-4321/shell; touch /tmp/tuna-4321/shell")
  (plain-shell "/bin/bash"))

(test "a shell the integration knows nothing of runs plain"
  (on-box "rm /tmp/tuna-4321/shell; sed -i 's,/bin/bash,/bin/ash,' /etc/passwd")
  (test-runner:reports-during
    (lambda ()
      (on-box "kill -9 $(pgrep -f '[t]una-remote-server')")
      ;; The first use of a server that has ended says so.
      (guard (c [#t (void)]) (files:kind folder))
      (plain-shell "/bin/ash"))))
