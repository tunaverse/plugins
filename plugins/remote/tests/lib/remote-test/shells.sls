#!tuna
(plugin (remote-test shells))
(import (test-runner) (test-user) (buffers) (views) (layout) (commands) (processes) (terminal) (terminal-test) (remote-test) (remote-test typing))

(define (file name) (string-append (getenv "HOME") "/" name))

;; Dies once T, whose screen has TEXT, and its program are saved.
(define (save-and-die! t text)
  (let ([id (terminal:program-id t)])
    (remote-test:write-text! (file "shell-pid") (number->string (processes:pid (terminal:process t))))
    (remote-test:write-text! (file "shell-id") id)
    (test-runner:wait-until (lambda () (<= 2 (length (files-with id)))))
    (test-runner:wait-until (lambda () (screen-saved? text)))
    ;; Where the screens are is saved data too.
    (test-runner:wait-until (lambda () (pair? (files-with (car (directory-list (file ".local/share/tuna/terminal")))))))
    (remote-test:kill-self!)))

;; Has the account's shell there run LINE, which writes "ready".
(define (die-after! line)
  (let ([t (remote-test/typing:start #f)])
    (terminal-test:wait-for t "$ ")
    (terminal:send! t (string-append line "\r"))
    (terminal-test:wait-for t "\nready\n")
    (save-and-die! t "ready")))

;; Saved data is written by a thread, and counts once its .new file has
;; been renamed.
;; The files of saved data that hold TEXT.
(define (files-with text)
  (let-values ([(status out errors) (processes:run "grep" (list "-rlF" "--exclude=*.new" "--exclude=*.screen" text (file ".local/share/tuna/saved")))])
    (terminal-test:lines (utf8->string out))))

(define (screen-saved? text)
  (let-values ([(status out errors) (processes:run "grep" (list "-rlaF" "--include=*.screen" text (file ".local/share/tuna/terminal")))]) (eqv? status 0)))

(define (shell-pid) (call-with-input-file (file "shell-pid") read))

(define (back) (buffers:find "*terminal*"))

(define (has? text) (and (terminal-test:index-of (terminal-test:text (back)) text) #t))

(define (wait-until-has text) (test-runner:wait-until (lambda () (has? text)) (lambda () (terminal-test:text (back)))))

(define (open!)
  (terminal-test:show! (back))
  (terminal-test:in-view (lambda () (commands:run terminal:open)))
  (views:buffer (layout:selected-view)))
