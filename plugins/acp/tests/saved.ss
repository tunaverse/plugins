#!tuna
(import (tuna) (test) (test-runner) (acp client) (acp-test) (acp-test fake))

(acp-test:use-fake!)

(define home (getenv "HOME"))

(define (touch-stamp seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~4,'0d~2,'0d~2,'0d~2,'0d~2,'0d.~2,'0d" (date-year d) (date-month d) (date-day d) (date-hour d)
      (date-minute d) (date-second d))))

(define (aged! id seconds-ago)
  (system (format "touch -t ~a ~a/sessions/~a.meta" (touch-stamp (- (time-second (current-time)) seconds-ago))
            (acp-test/fake:folder) id)))

(define (closed! when)
  (let ([s (acp-test:started home)])
    (acp/client:close! s)
    (aged! (acp/client:session-id s) when)
    (acp/client:session-id s)))

(define (loaded-options s)
  (let ([load (find (lambda (m) (equal? (cdr (assoc "method" m)) "session/load"))
                    (filter (lambda (m) (assoc "method" m)) (acp-test/fake:received (acp-test:agent-pid s))))])
    (let ([options (assoc "configOptions" (cdr (assoc "params" load)))])
      (and options (cdr options)))))

(test "acp/client:saved-sessions lists the folder's sessions newest first, whatever order the agent gives"
  (let* ([middle (closed! (* 3 60 60))] [oldest (closed! (* 2 24 60 60))] [newest (closed! 60)])
    (check-equal? (list newest middle oldest) (map acp/client:saved-session-id (acp/client:saved-sessions 'fake home)))))

(test "a session loaded again after it closed is loaded with the configuration options set in it"
  (let ([s (acp-test:started home)])
    (acp/client:set-config-option! s (acp/client:session-model s) "haiku")
    (acp/client:close! s)
    (let ([again (acp/client:start 'fake home (acp/client:session-id s))])
      (acp-test:idle again)
      (check-equal? '#((("configId" . "model") ("value" . "haiku"))) (loaded-options again))
      (check-equal? "haiku" (acp/client:config-option-value (acp/client:session-model again)))
      (acp/client:close! again))))

(define (mode s) (acp/client:mode-id (acp/client:session-mode s)))

(define (choose-mode! s id)
  (acp/client:set-mode! s (find (lambda (m) (equal? id (acp/client:mode-id m))) (acp/client:session-modes s))))

(define (loaded-again s)
  (acp/client:close! s)
  (let ([again (acp/client:start 'fake home (acp/client:session-id s))])
    (acp-test:idle again)
    again))

(test "a mode chosen in a session is there when it is loaded again, and takes the place of the one chosen before"
  (let ([s (acp-test:started home)])
    (choose-mode! s "auto")
    (let ([again (loaded-again s)])
      (check-equal? "auto" (mode again))
      (choose-mode! again "default")
      (let ([again (loaded-again again)])
        (check-equal? "default" (mode again))
        (check-equal? '#((("configId" . "mode") ("value" . "default"))) (loaded-options again))
        (acp/client:close! again)))))

(test "so does one kept as a configuration option before"
  (let ([s (acp-test:started home)])
    (acp/client:set-config-option! s (find acp/client:config-option-of-modes? (acp/client:session-config-options s)) "auto")
    (choose-mode! s "plan")
    (let ([again (loaded-again s)])
      (check-equal? "plan" (mode again))
      (acp/client:close! again))))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "the options set in a closed session outlive a restart"
  (let ([restarted (string-append home "/restarted")])
    (passes "saved/first.ss" restarted)
    (passes "saved/second.ss" restarted)))
