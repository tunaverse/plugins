#!tuna
(import (tuna) (test) (test-runner) (options) (hooks) (buffers) (commands) (processes) (terminal) (terminal-test) (terminal-test reporting))

(define now terminal-test/reporting:now)
(define nanoseconds terminal-test/reporting:nanoseconds)

(define (wait-for-command t line)
  (test-runner:wait-for-value line (lambda () (terminal:command t))))

;; The shell marks a command before it gives the job the terminal.
(define (send-to-job! t text)
  (let ([p (terminal:process t)])
    (test-runner:wait-until (lambda () (not (eqv? (processes:foreground-group p) (processes:pid p)))))
    (terminal:send! t text)))

(define (start-shell command environment)
  (options:set! terminal:shell command)
  (options:set! terminal:environment environment)
  (terminal:start #f))

(define (tells-its-commands command environment)
  (let ([t (start-shell command environment)])
    (test-runner:wait-until (lambda () (terminal:tells-commands? t)))
    (check-equal? '(#f #f) (list (terminal:command t) (terminal:command-time t)))
    (let ([before (now)] [job "sh -c 'printf \"\\033]7501;state=working\\a\\033]7501;state=done:id=a\\a\"; exec sleep 600'"])
      (terminal:send! t (string-append job "\r"))
      (terminal-test/reporting:wait-for-states t '(("a" . done) (#f . working)))
      (check-equal? job (terminal:command t))
      (let ([began (nanoseconds (terminal:command-time t))])
        (check (<= before began (now)))
        (send-to-job! t "\x1a;")
        (wait-for-command t #f)
        (check-equal? '(#f #t) (list (terminal:command-time t) (terminal:tells-commands? t)))
        (terminal-test/reporting:wait-for-states t '(("a" . done)))
        (terminal:send! t "fg\r")
        (wait-for-command t "fg")
        (check (< began (nanoseconds (terminal:command-time t))))
        (send-to-job! t "\x3;")
        (wait-for-command t #f)))
    (let ([long (string-append "true '" (make-string 100 #\é) "\n" (make-string 3000 #\é) "'; sleep 600")])
      (terminal:send! t (string-append (list->string (map (lambda (c) (if (char=? c #\newline) #\return c)) (string->list long))) "\r"))
      (test-runner:wait-until (lambda () (terminal:command t)))
      (let* ([line (terminal:command t)] [n (string-length line)])
        (check (<= 200 n (string-length long)))
        (check-equal? (substring long 0 n) line))
      (send-to-job! t "\x3;")
      (wait-for-command t #f))
    (buffers:kill! t)))

(define (shell-test shell arguments environment)
  (let ([name (string-append (fold-left (lambda (line word) (string-append line " " word)) shell arguments) " tells the line it runs and since when, through a stop with C-z and fg; a long line of two tells its start")])
    (if (processes:program-path shell)
        (test name (tells-its-commands (cons shell arguments) environment))
        (test-runner:skip-test name (string-append "no " shell " on the PATH")))))

(shell-test "zsh" '() '(("PS1" . "%% ")))
(shell-test "fish" '() '())
;; A fish older than 4 has the plugin mark its commands.
(shell-test "fish" '("--features=no-mark-prompt") '())

(test "a shell without marks says that it tells no command"
  (let ([t (start-shell '("sh") '(("PS1" . "$ ")))])
    (terminal-test:wait-for t "$ ")
    (terminal:send! t "echo o''k\r")
    (terminal-test:wait-for t "\nok")
    (check-equal? '(#f #f #f) (list (terminal:tells-commands? t) (terminal:command t) (terminal:command-time t)))
    (buffers:kill! t)))

(test "a shell that marks a command without its line has an empty line, and a time"
  (let ([t (start-shell '("sh") '(("PS1" . "$ ")))])
    (terminal-test:wait-for t "$ ")
    (terminal:send! t "printf '\\033]133;C\\a'; read x\r")
    (wait-for-command t "")
    (check (time? (terminal:command-time t)))
    (buffers:kill! t)))

(test "a program that is the terminal's own is its command from its start, as a line a shell reads as the same words, whatever marks it writes"
  (let* ([before (now)] [t (terminal-test/reporting:speaker)] [began (terminal:command-time t)])
    (check-equal? "sh -c 'stty raw -echo; printf ready; exec cat'" (terminal:command t))
    (check (<= before (nanoseconds began) (now)))
    (check-equal? #t (terminal:tells-commands? t))
    (terminal-test/reporting:say! t "\x1b;]133;C;cmdline_url=ls\a")
    (terminal-test/reporting:say! t "\x1b;]133;D;0\a\x1b;]133;A\a")
    (check-equal? "sh -c 'stty raw -echo; printf ready; exec cat'" (terminal:command t))
    (check (eq? began (terminal:command-time t)))
    (buffers:kill! t))
  (check-equal? '(#t #f)
    (map (lambda (t) (let ([shell? (terminal:shell? t)]) (buffers:kill! t) shell?))
         (list (start-shell '("cat") '()) (terminal:start '("cat")))))
  (let ([t (terminal:start '("env" "A=it's" "" "sleep" "600"))])
    (check-equal? "env 'A=it'\\''s' '' sleep 600" (terminal:command t))
    (buffers:kill! t)))

(test "a title has the time it was last set, the same title too, and none before it"
  (let ([t (terminal-test/reporting:speaker)])
    (check-equal? #f (terminal:title-time t))
    (terminal-test/reporting:say! t "\x1b;]2;building\a")
    (let ([first (terminal:title-time t)])
      (terminal-test/reporting:say! t "\x1b;]2;building\a")
      (check-equal? "building" (terminal:title t))
      (check (time<? first (terminal:title-time t))))
    (buffers:kill! t)))

(test "terminal:started runs with a terminal whose program is started, one with a new shell in its buffer too"
  (let ([started '()])
    (define (note! t) (set! started (cons (list t (and (terminal:process t) #t)) started)))
    (hooks:add! terminal:started note!)
    (options:set! terminal:shell '("true"))
    (options:set! terminal:kill-buffer-on-exit? #f)
    (let ([t (terminal:start #f)])
      (check-equal? (list (list t #t)) started)
      (terminal-test:wait-for t "[The program finished.]")
      (commands:run terminal:open)
      (check-equal? (list (list t #t) (list t #t)) started)
      (buffers:kill! t))
    (options:unset! terminal:kill-buffer-on-exit?)
    (hooks:remove! terminal:started note!)))

(terminal-test:require-integrated-bash!)

(shell-test "bash" '("--norc" "--noprofile") '(("PS1" . "$ ") ("HISTFILE" . #f)))

(define (lines-told environment lines)
  (let ([told '()])
    (define (note! t mark code command)
      (when (eq? mark 'command-start) (set! told (cons (or command "") told))))
    (hooks:add! terminal:semantic-prompt note!)
    (let ([t (start-shell '("bash" "--norc" "--noprofile") (append '(("PS1" . "$ ") ("HISTFILE" . #f)) environment))])
      (test-runner:wait-until (lambda () (terminal:tells-commands? t)))
      (for-each
        (lambda (line)
          (let ([n (length told)])
            (terminal:send! t (string-append line "\r"))
            (test-runner:wait-until (lambda () (and (< n (length told)) (not (terminal:command t)))))))
        lines)
      (buffers:kill! t))
    (hooks:remove! terminal:semantic-prompt note!)
    (reverse told)))

(test "a line bash keeps out of its history has no text, and a line run twice keeps its own, whatever HISTCONTROL says"
  (let ([lines '("true a" "true a" " true b" "true c")])
    (check-equal? lines (lines-told '(("HISTCONTROL" . #f)) lines))
    (check-equal? lines (lines-told '(("HISTCONTROL" . "ignoredups")) lines))
    (check-equal? '("true a" "true a" "" "true c") (lines-told '(("HISTCONTROL" . "ignorespace")) lines))))

(test "with ignoreboth bash hides a repeated line as it does one after a space, so both have the text of the line before"
  (check-equal? '("true a" "true a" "true a" "true c")
                (lines-told '(("HISTCONTROL" . "ignoreboth")) '("true a" "true a" " true b" "true c"))))

(test "a line that HISTIGNORE or a history turned off leaves out has no text"
  (check-equal? '("true a" "" "true c") (lines-told '(("HISTCONTROL" . #f) ("HISTIGNORE" . "true x*")) '("true a" "true x" "true c")))
  (check-equal? '("true a" "set +o history" "") (lines-told '(("HISTCONTROL" . #f)) '("true a" "set +o history" "true b"))))
