#!tuna
(import (tuna) (test) (test-runner) (timers) (processes) (processes-test holding) (processes-test fake-holder))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (terminal))

;; The shell that waits for the Tuna says how it ended: dash "Killed",
;; macOS's sh "Killed: 9" with the command.
(define (said-killed? errors)
  (let ([n (string-length errors)])
    (let loop ([i 0])
      (and (<= (+ i 6) n) (or (string=? "Killed" (substring errors i (+ i 6))) (loop (+ i 1)))))))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (made-home name configuration)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home configuration)
    home))

(test "a terminal outlasts a restart with its program, and only each screen is kept, in a file only the user can read"
  (let ([home (made-home "restarted" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (passes "restart/second.ss" home)
    (let* ([root (string-append home "/.local/share/tuna/terminal")] [folders (directory-list root)])
      (check-equal? 1 (length folders))
      (let* ([folder (string-append root "/" (car folders))] [files (directory-list folder)])
        (check-equal? 2 (length files))
        (check-equal? '(#o600 #o600)
                      (map (lambda (file) (fxlogand #o777 (get-mode (string-append folder "/" file)))) files))))))

(test "a shell's terminal outlasts a SIGKILL of Tuna, as an uninterrupted run would show it"
  (let ([home (made-home "killed" "restart/killed-init.ss")])
    (let-values ([(status errors) (test-runner:run-file "restart/killed-first.ss" home)])
      (check-equal? 137 status)
      (check (said-killed? errors)))
    (passes "restart/killed-second.ss" home)))

(test "a shell whose holder is gone comes back as its screen and a new shell"
  (let ([home (made-home "fallback" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (let* ([programs (map (lambda (file) (call-with-input-file (string-append home "/" file) read)) '("shell-pid" "sleep-pid"))]
           [holders (map processes-test/holding:parent programs)])
      (for-each (lambda (holder) (processes-test/holding:kill! holder 9)) holders)
      (check (processes-test/holding:ended-within? (append programs holders) 3)))
    (passes "restart/fallback.ss" home)))

;; Tuna also says at its start that nobody took the program back, when it
;; runs for long enough.
(define (run-older home)
  (let-values ([(status errors) (test-runner:run-file "restart/older.ss" home)])
    (check-equal? 0 status)
    (check (member errors '("" "! (start) processes: held programs that no plugin took back are kept: fake-holder (of another Tuna version); processes:stop-unclaimed ends them\n")))))

(test "a shell whose holder is an older Tuna's is shown as it was, with what ends it, at each start, and no second shell starts beside it"
  (let ([home (made-home "older" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (let* ([shell (call-with-input-file (string-append home "/shell-pid") read)]
           [path (processes-test/holding:socket-of (call-with-input-file (string-append home "/shell-id") read))])
      (processes-test/holding:kill! (processes-test/holding:parent shell) 9)
      (check (processes-test/holding:ended-within? (list shell) 3))
      (when (file-exists? path) (delete-file path))
      (let ([fake (processes-test/fake-holder:start path '(terminal))])
        (for-each (lambda (i) (run-older home)) '(1 2))
        (check-equal? #f (processes-test/fake-holder:stopped? fake))))))

(test "a shell whose holder does not answer is kept, and comes back with the next Tuna that it answers"
  (let ([home (made-home "unanswered" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (let ([holder (processes-test/holding:parent (call-with-input-file (string-append home "/shell-pid") read))])
      (processes-test/holding:stop-until-continued! holder)
      (passes "restart/unanswered.ss" home)
      (processes-test/holding:continue! holder))
    (passes "restart/second.ss" home)))

(define (run program . arguments)
  (let-values ([(status out err) (processes:run program arguments)])
    (check-equal? 0 status)))

(define (notes home)
  (let ([file (string-append home "/service-notes")])
    (if (file-exists? file)
        (call-with-input-file file (lambda (p) (let loop ([acc '()]) (let ([x (read p)]) (if (eof-object? x) (reverse acc) (loop (cons x acc)))))))
        '())))

;; A user unit is systemd's, which only Linux has.
(define systemd-test "a shell outlives a systemctl restart of the user unit Tuna runs in")

(if (processes:program-path "systemd-run")
    (test systemd-test
      (let* ([home (made-home "service" "restart/init.ss")]
             [unit (format "tuna-test-restart-~a" ((foreign-procedure "getpid" () int)))]
             [tuna (car (command-line))])
        (apply run "systemd-run" "--user" "--quiet" "--collect" (string-append "--unit=" unit) "-p" "MemoryMax=4G"
          (string-append "--working-directory=" home)
          (append
            (map (lambda (setting) (string-append "--setenv=" setting))
                 (append
                   (list (string-append "HOME=" home) (string-append "TMPDIR=" home "/tmp") "GIT_CONFIG_NOSYSTEM=1"
                         (string-append "XDG_CONFIG_HOME=" home "/.config") (string-append "XDG_DATA_HOME=" home "/.local/share")
                         (string-append "XDG_CACHE_HOME=" home "/.cache") (string-append "XDG_STATE_HOME=" home "/.local/state"))
                   (map (lambda (entry) (format "~a=~a" (car entry) (cdr entry)))
                        (filter (lambda (entry) (and (cdr entry) (member (car entry) '("TUNA_STORE" "TUNA_COMPILED" "TUNA_TESTS"))))
                                (test-runner:home-environment home)))))
            (list tuna (string-append "--test-file=" (test-runner:plugins-folder) "/terminal/tests/restart/service.ss"))))
        (test-runner:wait-until (lambda () (= 1 (length (notes home)))) (lambda () (notes home)))
        (run "systemctl" "--user" "restart" unit)
        (test-runner:wait-until (lambda () (= 2 (length (notes home)))) (lambda () (notes home)))
        (run "systemctl" "--user" "stop" unit)
        (let ([started (notes home)])
          (check-equal? 'started (car (car started)))
          (check-equal? (list 'reattached (cadr (car started))) (cadr started)))))
    (test-runner:skip-test systemd-test "no systemd-run to start a user unit with"))

(test "a terminal replays from the oldest output its holder kept when the screen saved is older"
  (let ([home (made-home "gap" "restart/gap-init.ss")])
    (let-values ([(status errors) (test-runner:run-file "restart/gap-first.ss" home)])
      (check-equal? 137 status)
      (check (said-killed? errors)))
    (passes "restart/gap-second.ss" home)))

(test "a terminal's screen is saved while it changes, not only at exit"
  (passes "restart/saving.ss" (string-append (getenv "HOME") "/saving")))

(test "input to a restored terminal before its program is reattached is refused, and the terminal kept"
  (let ([home (made-home "attaching" "restart/attaching-init.ss")])
    (passes "restart/attaching-first.ss" home)
    (passes "restart/attaching.ss" home)))

(test "a restored terminal killed before its program is reattached ends the program"
  (let ([home (made-home "attaching-killed" "restart/attaching-init.ss")])
    (passes "restart/attaching-first.ss" home)
    (passes "restart/attaching-killed.ss" home)))

(test "after a restart terminal:open finds the shells in their order of use"
  (let ([home (made-home "open" "restart/init.ss")])
    (passes "restart/open-first.ss" home)
    (passes "restart/open-second.ss" home)))

(define (killed file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 137 status)
    (check (said-killed? errors))))

(define (let-program-go-on! home)
  (call-with-output-file (string-append home "/go") (lambda (p) (put-string p "")))
  (test-runner:wait-until (lambda () (file-exists? (string-append home "/gone")))))

(test "what each terminal's program told outlasts a restart, and what it tells meanwhile comes on top"
  (let ([home (made-home "told" "restart/reports-init.ss")])
    (passes "restart/reports-exit.ss" home)
    (let-program-go-on! home)
    (passes "restart/reports-after-exit.ss" home)))

(test "what each terminal's program told outlasts a SIGKILL of Tuna"
  (let ([home (made-home "told-killed" "restart/reports-init.ss")])
    (killed "restart/reports-kill.ss" home)
    (let-program-go-on! home)
    (passes "restart/reports-after-kill.ss" home)))

(define (files-under folder)
  (map (lambda (name) (string-append folder "/" name)) (directory-list folder)))

;; screen-only.screen was written, for a program that wrote as many bytes,
;; by the version of this plugin that saved an offset and a screen only.
(test "a terminal whose file holds only its screen, as an earlier version wrote it, comes back with its program"
  (let ([home (made-home "screen-only" "restart/screen-only-init.ss")])
    (passes "restart/screen-only-first.ss" home)
    (let ([files (apply append (map files-under (files-under (string-append home "/.local/share/tuna/terminal"))))])
      (check-equal? 2 (length files))
      (for-each (lambda (file) (run "cp" (string-append (test-runner:plugins-folder) "/terminal/tests/restart/screen-only.screen") file)) files))
    (passes "restart/screen-only-second.ss" home)))

(test "reports are dropped where output was lost"
  (let ([home (made-home "lost" "restart/lost-init.ss")])
    (killed "restart/lost-first.ss" home)
    (passes "restart/lost-second.ss" home)))

(test "a terminal whose entry a crash lost comes back by what its holder says of its program"
  (let ([home (made-home "unlisted" "restart/killed-init.ss")])
    (killed "restart/unlisted-first.ss" home)
    (passes "restart/unlisted-second.ss" home)))
