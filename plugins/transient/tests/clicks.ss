#!tuna
(import (tuna) (test) (test-runner) (test-user) (commands) (hooks) (keys) (views) (layout) (buffers) (transient) (transient-test) (timers) (show-paren))

(define ran '())

(commands:define-command (note) "Notes the view it runs in." (set! ran (cons (views:current) ran)))

(commands:define-command (note-late) "Notes the view it runs in once the menu's popup is gone."
  (test-runner:wait-until (lambda () (not (transient-test:popup-view))))
  (timers:sleep 0)
  (set! ran (cons (views:current) ran)))

(define ended '())

(hooks:add! commands:after-command (lambda (command) (when (eq? command note-late) (set! ended (cons (views:current) ended)))))

(transient:define-menu m "A menu.")
(transient:add! m "Actions" (transient:command "a" "Note" note) (transient:command "l" "Note late" note-late))

(commands:define-command (show-m) "Shows m." (transient:show! m))

(keys:bind! keys:global "C-c t" show-m)

(test-user:show! "|one\ntwo\n")

(define user (layout:selected-view))

(test "a click on an entry runs it in the view the menu was shown from, also once the popup clicked is gone, and reports nothing"
  (test-user:press! "C-c t")
  (transient-test:click-entry! "a")
  (check-equal? '(#t #f) (list (eq? user (car ran)) (transient-test:menu)))
  (check-equal? '()
    (test-runner:reports-during
      (lambda ()
        (test-user:press! "C-c t")
        (transient-test:click-entry! "l")
        (test-runner:wait-until (lambda () (pair? ended))))))
  (check-equal? '(#t #t (#f)) (list (= 2 (length ran)) (eq? user (car ran)) ended)))
