(import (tuna) (hooks) (test-pi))
(define (on-session? f session) (member session (test-pi:arguments f)))
;; What each Pi went on to do while no Tuna ran.
(hooks:add! test-pi:fake-started
  (lambda (f)
    (cond
      [(not (file-exists? (string-append (getenv "HOME") "/restarted"))) (void)]
      [(on-session? f "working") (test-pi:set-state! f '(("isStreaming" . #t)))]
      [(or (on-session? f "meanwhile") (on-session? f "ended"))
       (test-pi:append-entry! f
         (map (lambda (field) (if (equal? (car field) "timestamp") '("timestamp" . "2099-01-01T00:00:00.000Z") field))
              (test-pi:entry "a9" #f (test-pi:assistant-message "stop" (test-pi:text-block "Done while away")))))])))
(import (agents))
(hooks:add! agents:status-changed
  (lambda (a old new) (putprop 'pi-chat-test 'told (cons (list (cadr (cadr (agents:id a))) old new) (getprop 'pi-chat-test 'told '())))))
(import (pi-chat))
