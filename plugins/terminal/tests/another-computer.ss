#!tuna
(import (tuna) (test) (test-runner) (test-user) (ask) (options) (hooks) (commands) (buffers) (document) (tables) (jobs) (files) (layout) (views) (processes) (terminal) (terminal-test) (test-remote))

(define home (getenv "HOME"))
(define folder (test-remote:there (string-append home "/")))

(define (start command) (terminal:start command (processes:options [directory folder])))

(test "a program runs in a terminal there, in its folder, under a name for the terminal that the computer knows"
  (let ([t (start '("sh" "-c" "echo \"$PWD\" > folder; echo \"$COLORTERM $TERM_PROGRAM\"; echo \"${TERM#xterm-}\"; cat"))])
    (check-equal? #f (terminal:process t))
    (terminal-test:wait-for t "truecolor tuna")
    (check-equal? home (call-with-input-file (string-append home "/folder") get-line))
    (check (or (terminal-test:screen-has? t "ghostty") (terminal-test:screen-has? t "256color")))
    (check-equal? folder (buffers:with-buffer t (files:directory)))
    (terminal:send! t "typed\r")
    (terminal-test:wait-for t "typed\ntyped")
    (buffers:kill! t)))

(test "a program that is not there says so and leaves no buffer"
  (let ([before (map buffers:name (buffers:all))])
    (test-runner:reports-during
      (lambda ()
        (start '("no-such-program"))
        (test-runner:wait-until (lambda () (equal? before (map buffers:name (buffers:all)))))))))

;; The pretended computer has this one's environment.
(define (set-there! . bindings) (for-each (lambda (binding) (putenv (car binding) (cdr binding))) bindings))

(define marks '())
(hooks:add! terminal:semantic-prompt (lambda (t mark code command) (set! marks (cons (list mark code command) marks))))
(define (marked? mark) (and (assq mark marks) #t))

(define (shell-test name file rc text)
  (let ([test-name (string-append "the account's " name " there starts with the integration: its folder, its prompts and its commands are known, and the options for shells here do not count")])
    (cond
      [(processes:program-path name)
       => (lambda (path)
            (test test-name
              (mkdir (string-append home "/" name))
              (call-with-output-file (string-append home "/" file) (lambda (p) (put-string p text)))
              (set-there! (cons "SHELL" path))
              (options:set! terminal:shell '("no-such-shell"))
              (options:set! terminal:environment '(("PS1" . "of here ")))
              (set! marks '())
              (let ([t (start #f)] [line (string-append "cd " name "; expr 40 + 2")])
                (test-runner:wait-until (lambda () (marked? 'input)) (lambda () (terminal:screen-text t)))
                (check-equal? folder (string-append (terminal:directory t) (if (string=? folder (terminal:directory t)) "" "/")))
                (terminal:send! t (string-append line "\r"))
                (test-runner:wait-until (lambda () (marked? 'command-end)))
                (check-equal? (list 'command-start #f line) (assq 'command-start marks))
                (check-equal? (string-append folder name) (terminal:directory t))
                (check-equal? (string-append folder name "/") (buffers:with-buffer t (files:directory)))
                (check (terminal-test:screen-has? t "42"))
                (check-equal? #f (terminal-test:screen-has? t "of here"))
                (buffers:kill! t))
              (options:unset! terminal:shell)
              (options:unset! terminal:environment)))]
      [else (test-runner:skip-test test-name (string-append "no " name " on the PATH"))])))

(shell-test "bash" ".bashrc" #f "PS1='there $ '\n")
(shell-test "zsh" ".zshrc" #f "PS1='there $ '\n")
(shell-test "fish" ".config-fish" #f "")

(test "a shell the integration knows nothing of runs plain"
  (set-there! '("SHELL" . "/bin/sh") '("PS1" . "plain $ "))
  (set! marks '())
  (let ([t (start #f)])
    (terminal-test:wait-for t "plain $ ")
    (terminal:send! t "cd /; pwd\r")
    (terminal-test:wait-for t "pwd\n/\n")
    (check-equal? '() marks)
    (check-equal? folder (string-append (terminal:directory t) (if (string=? folder (terminal:directory t)) "" "/")))
    (buffers:kill! t)))

(test "a folder that a shell of a further computer reports is not taken"
  (let ([t (start '("sh" "-c" "printf '\\033]7;file://elsewhere/etc\\007'; echo reported; cat"))])
    (terminal-test:wait-for t "reported")
    (check-equal? folder (buffers:with-buffer t (files:directory)))
    (buffers:kill! t)))

(test "terminal:open beside a file there opens a shell there, and returns to it and not to one here"
  (define (opened b) (terminal-test:show! b) (terminal-test:in-view (lambda () (commands:run terminal:open))) (views:buffer (layout:selected-view)))
  (call-with-output-file (string-append home "/a.txt") (lambda (p) (put-string p "a\n")))
  (let* ([here (files:visit (string-append home "/a.txt"))] [far (files:visit (string-append folder "a.txt"))]
         [shell-here (opened here)] [shell-there (opened far)])
    (check-equal? '("*terminal*" "*terminal*<2>") (map buffers:name (list shell-here shell-there)))
    (check-equal? folder (buffers:with-buffer shell-there (files:directory)))
    (check (eq? shell-here (opened here)))
    (check (eq? shell-there (opened far)))
    (test-runner:wait-until (lambda () (terminal:process shell-there)))
    (check-equal? "/test:self:/" (processes:computer (terminal:process shell-there)))))

(test "a terminal whose computer does not answer asks before it is killed, and one that runs a job asks as here"
  (let ([asked '()] [t (start '("sh" "-c" "echo ready; exec cat"))])
    (define (kill!) (test-runner:join (spawn-task (lambda (restore) (buffers:kill! t)))) (let ([questions asked]) (set! asked '()) questions))
    (options:set! ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) #f))
    (terminal-test:wait-for t "ready")
    (tables:set! jobs:computer-states "test" (lambda (name) "self waiting"))
    (check-equal? '("self does not answer; kill *sh* and what it runs? ") (kill!))
    (check (buffers:live? t))
    (tables:remove! jobs:computer-states "test")
    (check-equal? '("*sh* is running; kill it? ") (kill!))
    (options:unset! ask:y-or-n-reader)
    (kill!)
    (check-equal? #f (buffers:live? t))))

(define (lines! path n) (call-with-output-file path (lambda (p) (for-each (lambda (i) (fprintf p "line ~a\n" (+ i 1))) (iota n)))))

(test "names of files there become links once the output rests, whatever this computer has; RET opens one at its line, also one that left the screen; an address of that computer's own does not open"
  (mkdir (string-append home "/project"))
  (mkdir (string-append home "/project/src"))
  (lines! (string-append home "/project/src/a.c") 9)
  (let* ([t (terminal:start (list "sh" "-c" "echo 'src/a.c:3:2: error'; echo 'src/no.c:1: gone, ~/a.txt too'; echo /etc/hosts; echo http://localhost:3000/; exec cat")
              (processes:options [directory (string-append folder "project/")]))]
         [path (string-append folder "project/src/a.c")])
    (define (links) (map (lambda (e) (test-user:element-text e)) (test-user:elements-with (test-user:screen) "data-terminal-link")))
    (define (open-at! part)
      (terminal-test:show! t)
      (terminal-test:in-view (lambda () (terminal:open-link (terminal-test:position-of t part))))
      (let ([b (views:buffer (layout:selected-view))] [shown (map views:buffer (layout:views))])
        (map files:path (filter files:path shown))))
    (terminal-test:show! t)
    (test-runner:wait-until (lambda () (test-user:settle) (= 3 (length (links)))) links)
    (check-equal? (list "src/a.c:3:2" "/etc/hosts" "http://localhost:3000/") (links))
    (check-equal? (list path) (open-at! "src/a.c:3"))
    (let* ([b (files:visit path)] [v (car (views:showing b))])
      (check-equal? "line 3" (let ([line (document:line (buffers:document b) (views:point v))]) (format "line ~a" line))))
    (check-equal? (string-append "An address of self's own, not yet opened from here: http://localhost:3000/")
      (guard (c [#t (condition-message c)]) (open-at! "http://localhost")))
    (check-equal? "no link here" (guard (c [#t (condition-message c)]) (open-at! "src/no.c")))
    (terminal:send! t "x\r")
    (buffers:kill! t)))

(test "RET looks for a name there that has left the screen before the output rested"
  (let ([t (start (list "sh" "-c" "echo project/src/a.c:7; seq 1 200; exec cat"))])
    (terminal-test:show! t)
    (terminal-test:wait-for t "\n200\n")
    (terminal-test:in-view (lambda () (terminal:open-link (terminal-test:position-of t "project/src"))))
    (let* ([b (files:visit (string-append folder "project/src/a.c"))] [v (car (views:showing b))])
      (check-equal? 7 (document:line (buffers:document b) (views:point v))))
    (buffers:kill! t)))
