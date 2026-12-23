#!tuna
(import (commands) (hooks) (options) (keys) (ask) (plugins))

(options:define-option confirm-exit? #f boolean?
  "When true, ending:exit-tuna and ending:restart-tuna ask \"Really exit Tuna?\" before they end Tuna, unless an entry of ending:questions has asked.")

(hooks:define-hook questions
  "Called with the verb, exit or restart, before ending:exit-tuna or ending:restart-tuna ends Tuna, each entry after the answer to the one before; an entry returns #f, or a question the command asks with ask:yes-or-no?, and a no keeps Tuna running.")

(define %main-thread (get-thread-id))

(define (%may-end? who verb)
  (unless (fx= (get-thread-id) %main-thread)
    (assertion-violation who "not on the main thread"))
  (let loop ([entries (hooks:entries questions)] [asked? #f])
    (if (null? entries)
        (or asked? (not (confirm-exit?)) (ask:y-or-n? (format "Really ~a Tuna? " verb)))
        (let ([question ((car entries) verb)])
          (cond
            [(not question) (loop (cdr entries) asked?)]
            [(ask:yes-or-no? question) (loop (cdr entries) #t)]
            [else #f])))))

;; On iOS an app that ends itself looks to its user like a crash, and
;; none can start itself again.
(define (%app-only-closes?) (eq? plugins:system 'ios))

(commands:define-command (exit-tuna)
  "Exits Tuna, after asking each question of ending:questions, or \"Really exit Tuna?\" when none was asked and ending:confirm-exit? is true; on iOS, says how to close the app."
  (cond
    [(%app-only-closes?) (ask:message "To end Tuna, close the app: swipe it away in the app switcher")]
    [(%may-end? 'ending:exit-tuna 'exit) (exit)]))

(commands:define-command (restart-tuna)
  "Ends Tuna and starts it again with the same arguments, after asking as ending:exit-tuna does, with restart for exit; on iOS, says how to do so."
  (cond
    [(%app-only-closes?) (ask:message "To restart Tuna, close the app, swiping it away in the app switcher, and open it again")]
    [(%may-end? 'ending:restart-tuna 'restart) (restart)]))

(keys:bind! keys:global "C-x C-c" exit-tuna)
