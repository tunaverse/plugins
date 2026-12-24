#!tuna
(import (tuna) (test) (test-user) (test-runner) (agents) (agents looking) (buffers) (views) (layout) (layout-split) (editing)
        (commands) (ui) (agents-test))

(define pushed 0)

(commands:define-command (push) "Counts pushes." (set! pushed (+ pushed 1)))

(ui:define-button button push)

(define watched (buffers:make "watched" (buffers:text '() "agent\n" (button '() "Push") "\n")))

(define notes (buffers:make "notes" "notes"))

(define left (layout:selected-view))

(views:set-buffer! left watched)

(define right (layout-split:split-view! left (layout-split:direction row)))

(define (status) (agents:status (agents-test:agent "a")))

(define (works!) (agents-test:tell! "a" (agents-test:working "A" [buffer watched])))

(define (finishes!) (agents-test:tell! "a" (agents-test:idle "A" [buffer watched] [turn (agents-test:finished)])))

(define (watch-from! view)
  (layout:select! view)
  (test-user:settle)
  (works!)
  (finishes!)
  (check-equal? 'finished (status)))

(define (line-of text)
  (find (lambda (l) (string=? (test-user:element-text l) text)) (test-user:elements (test-user:screen) "line")))

(views:set-buffer! right notes)
(test-user:settle)

(test "an agent watched until it finished is not marked when its window is left by a click elsewhere, by a key or by C-x o"
  (watch-from! left)
  (test-user:click-element! (line-of "notes"))
  (check-equal? '(#t idle) (list (eq? right (layout:selected-view)) (status)))
  (watch-from! left)
  (test-user:press! "C-f")
  (check-equal? 'idle (status))
  (watch-from! left)
  (test-user:press! "C-x o")
  (check-equal? '(#t idle) (list (eq? right (layout:selected-view)) (status))))

(test "one that finished in a window beside the selected one is marked until a key or a click in its window"
  (watch-from! right)
  (test-user:press! "C-f")
  (check-equal? 'finished (status))
  (test-user:press! "C-x o")
  (check-equal? 'finished (status))
  (test-user:press! "C-f")
  (check-equal? 'idle (status))
  (watch-from! right)
  (test-user:click-element! (line-of "agent"))
  (check-equal? '(#t idle) (list (eq? left (layout:selected-view)) (status))))

(test "so does a click on a button in its window, which selects nothing"
  (watch-from! right)
  (test-user:click-element! (car (test-user:elements (test-user:screen) "ui-button")))
  (check-equal? '(1 #t idle) (list pushed (eq? right (layout:selected-view)) (status))))

(test "nobody who runs no command looks: an end stays marked in the selected window until one runs"
  (watch-from! left)
  (test-user:settle)
  (check-equal? 'finished (status)))

(test "with two pages open there is one truth: a key on either counts"
  (let ([other (test-user:open-client)])
    (watch-from! left)
    (test-user:press! other "C-f")
    (check-equal? 'idle (status))))

(test "looking at a question leaves it waiting, and next goes to those not looked at first"
  (let ([asks (lambda (key b)
                (agents-test:tell! key (agents-test:idle key [buffer b] [questions (list (agents:question 1 "May I?"))])))])
    (agents-test:forget-all!)
    (layout:select! left)
    (asks "a" watched)
    (asks "b" #f)
    (test-user:press! "C-f")
    (check-equal? 'waiting (status))
    (layout:select! right)
    (test-user:press! "C-x a")
    (check-equal? '((open "b")) (agents-test:take-done!))
    (test-user:press! "C-x a")
    (check-equal? '((open "a")) (agents-test:take-done!))))
