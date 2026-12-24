#!tuna
(plugin terminal-agents-test)
(import (test-runner) (ask) (options) (hooks) (buffers) (processes) (terminal) (terminal-test) (terminal-test reporting) (agents))

(define bin (terminal-test:home-file "bin"))

;; It says its first argument and runs its second, then says what each line
;; of its input says, noting the line, and ends at one such as "exit 3".
(define %script
  "#!/bin/sh
[ $# -gt 0 ] && printf '%b' \"$1\"
[ $# -gt 1 ] && eval \"$2\"
while IFS= read -r line; do
  printf '%s\\n' \"$line\" >>\"$HOME/heard\"
  case $line in
    exit*) exit ${line#exit };;
    *) printf '%b' \"$line\";;
  esac
done
")

(define (make-program! name)
  (let ([file (string-append bin "/" name)])
    (unless (file-directory? bin) (mkdir bin))
    (when (file-exists? file) (delete-file file))
    (call-with-output-file file (lambda (p) (put-string p %script)))
    (chmod file #o755)
    file))

;; As printf reads them.
(define (escaped text)
  (fold-left
    (lambda (acc c)
      (string-append acc
        (case c [(#\x1b) "\\033"] [(#\\) "\\\\"] [else (string c)])))
    "" (string->list text)))

(define (state name . pairs) (escaped (apply terminal-test/reporting:state name pairs)))

(define (say! t . texts) (terminal:send! t (string-append (apply string-append texts) "\r")))

;; A shell line that starts a program with something to say.
(define (start-line name . texts) (string-append name " '" (apply string-append texts) "'\r"))

(define (shell!) (terminal-test:shell!))

(define (told)
  (map (lambda (a) (list (agents:title a) (agents:program a) (agents:status a) (agents:description a))) (agents:all)))

(define (wait-for-told expected) (test-runner:wait-for-value expected told))

(define (briefly) (map (lambda (a) (list (agents:title a) (agents:status a))) (agents:all)))

(define (wait-for-agents expected) (test-runner:wait-for-value expected briefly))

(define (only-agent) (let ([all (agents:all)]) (and (pair? all) (null? (cdr all)) (car all))))

(define (at-prompt! t) (test-runner:wait-until (lambda () (and (terminal:tells-commands? t) (not (terminal:command t))))))

(define (running! t line) (test-runner:wait-for-value line (lambda () (terminal:command t))))

;; The shell marks a command before it gives it the terminal.
(define (job-group t)
  (let ([p (terminal:process t)])
    (test-runner:wait-until (lambda () (not (eqv? (processes:foreground-group p) (processes:pid p)))))
    (processes:foreground-group p)))

(define (kill-job! t signal)
  (processes:run "/bin/sh" (list "-c" (format "kill -s ~a -- -~a" signal (job-group t)))))

(define (stop-job! t)
  (job-group t)
  (terminal:send! t "\x1a;")
  (at-prompt! t))

(define %changes '())

(define (take-changes!) (let ([all (reverse %changes)]) (set! %changes '()) all))

(define (heard)
  (let ([file (terminal-test:home-file "heard")])
    (if (file-exists? file)
        (terminal-test:lines (call-with-input-file file (lambda (p) (let ([s (get-string-all p)]) (if (eof-object? s) "" s)))))
        '())))

(define (kill! b)
  (options:set! ask:y-or-n-reader (lambda (question) #t))
  (buffers:kill! b)
  (options:unset! ask:y-or-n-reader))

(define (start-afresh!)
  (for-each (lambda (b) (when (terminal:terminal? b) (kill! b))) (buffers:all))
  (for-each agents:mark-seen! (agents:all))
  (let ([file (terminal-test:home-file "heard")]) (when (file-exists? file) (delete-file file)))
  (take-changes!)
  (void))

(for-each make-program! '("claude" "pi" "codex" "gemini" "deploy" "wrapper"))

(putenv "PATH" (string-append bin ":" (getenv "PATH")))

(hooks:add! agents:status-changed
  (lambda (a old new) (set! %changes (cons (list (agents:title a) old new) %changes))))
