#!tuna
(import (tuna) (test) (test-runner) (ask) (options) (hooks) (buffers) (processes) (terminal))

(define marks '())

(hooks:add! terminal:semantic-prompt (lambda (t mark code command) (set! marks (cons (list mark code command) marks))))

(define (commands-marked) (filter (lambda (m) (memq (car m) '(command-start command-end))) (reverse marks)))

(define (runs-integrated shell environment)
  (set! marks '())
  (options:set! terminal:shell (list shell))
  (options:set! terminal:environment environment)
  (let ([t (terminal:start #f)] [line (string-append "cd /tmp; echo " shell "-done")])
    (test-runner:wait-until (lambda () (assq 'input marks)))
    (terminal:send! t (string-append line "\r"))
    (test-runner:wait-until (lambda () (and (assq 'command-end marks) (equal? "/tmp" (terminal:directory t)))))
    (check-equal? "/tmp" (terminal:directory t))
    (check-equal? (list (list 'command-start #f line) '(command-end 0 #f)) (commands-marked))
    (buffers:kill! t)))

(define (shell-test shell environment)
  (let ([name (string-append shell " starts with the plugin's integration: it reports its folder and marks its commands")])
    (if (processes:program-path shell)
        (test name (runs-integrated shell environment))
        (test-runner:skip-test name (string-append "no " shell " on the PATH")))))

(shell-test "zsh" '(("PS1" . "%% ")))

(shell-test "fish" '())

(define (ends) (map cadr (filter (lambda (m) (eq? (car m) 'command-end)) (reverse marks))))

(define (stop-job! t)
  (let ([p (terminal:process t)])
    (test-runner:wait-until (lambda () (not (eqv? (processes:foreground-group p) (processes:pid p)))))
    (terminal:send! t "\x1a;")))

(define (interrupt! t)
  (let ([p (terminal:process t)])
    (test-runner:wait-until (lambda () (not (eqv? (processes:foreground-group p) (processes:pid p)))))
    (terminal:send! t "\x3;")))

(define (at-prompt?) (and (pair? marks) (memq (caar marks) '(prompt input)) #t))

;; All the marks of a command's end come before the next prompt's.
(define (ends-of t line act!)
  (set! marks '())
  (terminal:send! t (string-append line "\r"))
  (act!)
  (test-runner:wait-until (lambda () (and (assq 'command-end marks) (at-prompt?))))
  (ends))

(define (fish-marks-stops arguments environment)
  (set! marks '())
  (options:set! terminal:shell (cons "fish" arguments))
  (options:set! terminal:environment environment)
  (let ([t (terminal:start #f)])
    (define (last-end line act!) (car (last-pair (ends-of t line act!))))
    (test-runner:wait-until at-prompt?)
    (check-equal? 148 (last-end "sleep 600" (lambda () (stop-job! t))))
    (check-equal? '(0) (ends-of t "true" void))
    (check-equal? 148 (last-end "sleep 601" (lambda () (stop-job! t))))
    (check-equal? 148 (last-end "fg" (lambda () (stop-job! t))))
    (check (not (memv 148 (ends-of t "fg" (lambda () (interrupt! t))))))
    (check (not (memv 148 (ends-of t "fg 1" void))))
    (options:set! ask:y-or-n-reader (lambda (question) #t))
    (buffers:kill! t)
    (options:unset! ask:y-or-n-reader)))

(define (fish-test name arguments environment)
  (if (processes:program-path "fish")
      (test name (fish-marks-stops arguments environment))
      (test-runner:skip-test name "no fish on the PATH")))

(fish-test "fish marks a job that C-z stops with 148, after a mark of its own, and nothing else so" '() '())
;; An older fish has the plugin mark its commands, and jobs says its states
;; in the user's language.
(fish-test "so it does where the plugin marks its commands and the messages are translated"
  '("--features=no-mark-prompt") '(("LANG" . "de_DE.UTF-8") ("LANGUAGE" . "de")))
