#!tuna
(plugin (terminal-test told))
(import (test) (test-runner) (options) (saved) (buffers) (processes) (terminal) (terminal-test) (terminal-test reporting))

(define %state terminal-test/reporting:state)
(define %say! terminal-test/reporting:say!)
(define %nanoseconds terminal-test/reporting:nanoseconds)

(define (%speaker name . texts)
  (let ([t (terminal-test/reporting:speaker name)])
    (unless (null? texts) (apply %say! t texts))
    t))

(define (%shell name line)
  (let ([t (terminal:start #f #f name)])
    (terminal-test:wait-for t "$ ")
    (when line
      (terminal:send! t (string-append line "\r"))
      (test-runner:wait-for-value line (lambda () (terminal:command t))))
    t))

(define (%told name)
  (let ([t (buffers:find name)])
    (list name
      (map (lambda (r) (append (terminal-test/reporting:facts r) (list (terminal:report-app t r) (%nanoseconds (terminal:report-since r)))))
           (terminal:reports t))
      (terminal:command t) (%nanoseconds (terminal:command-time t)) (terminal:tells-commands? t)
      (terminal:title t) (%nanoseconds (terminal:title-time t)))))

(define %names '("working" "blocked" "done" "error" "idle" "silent" "shell" "at prompt" "own"))

(define (%files-under folder)
  (if (file-directory? folder) (map (lambda (f) (string-append folder "/" f)) (directory-list folder)) '()))

(define (screen-file t)
  (let ([name (string-append (processes:id (terminal:process t)) ".screen")])
    (exists (lambda (folder) (find (lambda (file) (string=? (path-last file) name)) (%files-under folder)))
            (%files-under (string-append (getenv "HOME") "/.local/share/tuna/terminal")))))

;; The writer renames each file into place, so none half written is left
;; once it has none to write.
(define (wait-until-saved! t)
  (test-runner:wait-until
    (lambda ()
      (and (screen-file t)
           (not ((eval-in-module '(lambda (b) (%terminal-unsaved? (%of b))) '(terminal)) t))
           (eval-in-module '(screens:wait-for-writes 0) '(terminal))))))

;; A crash loses what saved data had not yet written.
(define (wait-for-entries! n)
  (let ([file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(terminal) '%terminals))])
    (test-runner:wait-for-value n
      (lambda () (if (file-exists? file) (length (call-with-input-file file read)) 0)))))

;; Its output stops within an escape sequence, after n bytes, until the
;; test lets it go on.
(define (%stopping-within! name before after n)
  (let ([t (terminal:start (list "sh" "-c" (format "~a; until [ -e go ]; do sleep 0.02; done; ~a; exec sleep 600" before after)) #f name)])
    (test-runner:wait-for-value n
      (lambda () ((eval-in-module '(lambda (b) (%terminal-applied (%of b))) '(terminal)) t)))))

(define (start! how)
  (%speaker "working"
    (%state "working" '(app . "agent") '(progress . "40") '(msg . "Lines \"quoted\" \\ é \x1F469;"))
    (%state "blocked" '(id . "a/b") '(kind . "permission") '(title . "child") '(msg . "May I?")))
  (%speaker "blocked" (%state "blocked" '(kind . "question") '(msg . "Which?")) "\x1b;]2;asking\a")
  (%speaker "done" (%state "done" '(app . "agent") '(msg . "All done")))
  (%speaker "error" (%state "error" '(msg . "No network")))
  (%speaker "idle" (%state "idle"))
  (%speaker "silent")
  (%shell "shell" "sleep 600")
  (%shell "at prompt" #f)
  (terminal:start '("sleep" "600") #f "own")
  (terminal:start
    (list "sh" "-c" (format "printf '~a'; until [ -e go ]; do sleep 0.02; done; printf '~a'; : >gone; exec sleep 600"
                      (terminal-test/reporting:report '(state . "working")) (terminal-test/reporting:report '(state . "done") '(msg . "x"))))
    #f "meanwhile")
  (terminal-test/reporting:wait-for-states (buffers:find "meanwhile") '((#f . working)))
  (%stopping-within! "cut in two" "printf '\\033]7501;state=wor'" "printf 'king\\a'" 16)
  (%stopping-within! "cut far in" "printf '\\033]7501;state=working\\a\\033]52;c;'; head -c 100000 /dev/zero | tr '\\0' A" "printf '\\a'" 100028)
  (call-with-output-file "told" (lambda (p) (write (map %told %names) p)))
  (when (string=? how "kill") (%leave-unsaved!)))

(define (%leave-unsaved!)
  (let ([changed (%speaker "changed" (%state "working") (%state "working" '(id . "a")))])
    (for-each (lambda (name) (wait-until-saved! (buffers:find name))) (cons* "changed" "meanwhile" "cut in two" %names))
    (options:set! terminal:save-interval 1000)
    (%say! changed (%state "blocked") (%state "clear" '(id . "a")) (%state "working" '(id . "b")))
    (%speaker "unsaved" (%state "working") "\x1b;]2;late\a" (%state "error"))
    (%shell "unsaved shell" "sleep 600"))
  (wait-for-entries! (+ (length %names) 6)))

(define (check-restored!)
  (for-each terminal-test:running (cons "meanwhile" %names))
  (for-each (lambda (told) (check-equal? told (%told (car told)))) (call-with-input-file "told" read))
  (for-each (lambda (name) (check-equal? 1 (length (filter (lambda (n) (string=? n name)) (getprop 'restart 'started '())))))
            (cons "meanwhile" %names))
  (test-runner:wait-for-value 1 (lambda () (length (getprop 'restart 'restored '()))))
  (check-equal? (length (getprop 'restart 'started '())) (car (getprop 'restart 'restored '())))
  (for-each (lambda (name) (terminal-test/reporting:wait-for-states (terminal-test:running name) '((#f . working)))) '("cut in two" "cut far in"))
  (let ([t (buffers:find "meanwhile")])
    (terminal-test/reporting:wait-for-states t '((#f . done)))
    (test-runner:wait-for-batch)
    (check (member "meanwhile" (getprop 'restart 'changed '())))
    (check (not (member "done" (getprop 'restart 'changed '()))))))
