#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (commands) (buffers) (timers) (processes)
        (processes-test holding) (processes-test held) (processes-test fake-holder) (only (plugins files) runtime-folder string-prefix?))

(define asked '())

(options:set! ask:message-writer (lambda (text) (void)))
(options:set! ask:choice-reader
  (lambda (question choices) (set! asked (cons (cons question (map car choices)) asked)) (cdr (car (reverse choices)))))

(test "past processes:log-size with no Tuna attached, wait mode waits and loses nothing, drop mode loses the oldest and never waits"
  (let ([home (string-append (getenv "HOME") "/flooded")])
    (test-runner:make-home! home "held/flood-init.ss")
    (processes-test/held:passes "held/flood.ss" home)
    (processes-test/held:passes "held/flooded.ss" home)))

(test "a held program's output past 16 MiB reaches Tuna in pieces, so a log-size above 8 MiB loses nothing"
  (let ([home (string-append (getenv "HOME") "/big")])
    (test-runner:make-home! home "held/big-init.ss")
    (processes-test/held:passes "held/big.ss" home)
    (timers:sleep 3)
    (processes-test/held:passes "held/bigged.ss" home)))

(test "a program no loaded plugin started, and a holder of another version, keep running and are reported at the next start; stop-unclaimed ends them"
  (test-runner:make-home! (getenv "HOME") "held/report-init.ss")
  (processes-test/held:passes "held/unclaimed.ss" (getenv "HOME"))
  (let* ([kept (processes-test/holding:kept (processes-test/held:in-home (getenv "HOME") "unclaimed-program"))]
         [socket (processes-test/holding:socket-of (car kept))]
         [pids (list (cadr kept) (processes-test/holding:parent (cadr kept)))]
         [fake (processes-test/fake-holder:start (string-append (path-parent socket) "/0123456789abcdef"))])
    (let-values ([(status errors) (test-runner:run-file "held/reporting.ss" (getenv "HOME"))])
      (check-equal? 0 status)
      (check (processes-test/holding:contains? errors "held programs that no plugin took back are kept: "))
      (check (processes-test/holding:contains? errors "sleep 600"))
      (check (processes-test/holding:contains? errors "fake-holder (of another Tuna version)"))
      (check (processes-test/holding:contains? errors "; processes:stop-unclaimed ends them")))
    (commands:run processes:stop-unclaimed)
    (check (processes-test/holding:ended-within? pids 3))
    (test-runner:wait-until (lambda () (processes-test/fake-holder:stopped? fake)))))

(test "stop-held asks once, naming the held programs, then ends all that are chosen, attached or not"
  (processes-test/held:passes "held/starting.ss" (getenv "HOME"))
  (let* ([started (processes-test/holding:kept (processes-test/held:in-home (getenv "HOME") "started-program"))]
         [p (processes-test/holding:start (processes-test/holding:make-recorder) '("sleep" "601") 'wait)])
    (test-runner:wait-until (lambda () (processes:pid p)))
    (let ([pids (list (processes:pid p) (processes-test/holding:parent (processes:pid p)) (cadr started) (caddr started))])
      (set! asked '())
      (commands:run processes:stop-held)
      (check-equal? 1 (length asked))
      (check-equal? '("End: " "sleep 601, of this Tuna" "all 2") (list (caar asked) (cadar asked) (cadddr (car asked))))
      (check (processes-test/holding:contains? (caddar asked) (string-append "sleep 600, in " (getenv "HOME"))))
      (check (processes-test/holding:ended-within? pids 3)))))

(test "the holders of a data folder that is deleted end within 10 s"
  (let ([home (processes-test/held:new-home "deleted")])
    (processes-test/held:passes "held/deleted.ss" home)
    (let ([pids (processes-test/holding:kept (processes-test/held:in-home home "deleted-program"))])
      (check (for-all processes-test/holding:running? pids))
      (processes-test/holding:remove-tree! (string-append home "/.local/share/tuna"))
      (check (processes-test/holding:ended-within? pids 12)))))

(test "a program stopped while it writes without end ends, in both modes"
  (for-each
    (lambda (mode)
      (let* ([ended #f] [count 0]
             [p (processes:start "yes" '() (lambda (bytes end) (set! count end)) (lambda (status) (set! ended status)) (processes:options [held mode]))])
        (test-runner:wait-until (lambda () (> count 3000000)))
        (processes:stop! p)
        (test-runner:wait-until (lambda () ended))
        (check-equal? #f (and (memq p (processes:all)) #t))))
    (list (processes:held-mode wait) (processes:held-mode drop))))
