#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (tables) (keys) (commands) (buffers) (views) (layout) (ask) (minibuffer)
        (completion) (completion-list) (buffer-picker) (actions) (actions-test acting))

(completion:define-category lamp-category "Lamps, whose commands act on the one in hand.")

(tables:define-table lamp-action-keymap "The actions on lamps.")

(define done '())

(define (note! what) (set! done (cons what done)))

(define (take-done!) (let ([all (reverse done)]) (set! done '()) all))

(define (lamp) (or (actions:acted-on lamp-category) 'none))

(commands:define-command (light [l (lamp)])
  "Lights L."
  (note! (list 'light l)))

(commands:define-command (break [l (lamp)])
  "Breaks L, after asking."
  (note! (list 'asking l (actions:acted-on lamp-category)))
  (when (ask:y-or-n? "Break it? ")
    (note! (list 'broke l (actions:acted-on lamp-category)))))

(commands:define-command (rename-lamp [(l name) (let ([l (lamp)]) (values l (ask:line "Name: " "old")))])
  "Names L."
  (note! (list 'rename l name)))

(commands:define-command (other [l (lamp)])
  "Says what else is acted on."
  (note! (list 'other l (actions:acted-on completion:buffer-category))))

(tables:set! completion:action-keymaps lamp-category (list lamp-action-keymap))
(tables:set! actions:target-finding-categories lamp-category #t)
(keys:bind! lamp-action-keymap "l" light)
(keys:bind! lamp-action-keymap "b" break)
(keys:bind! lamp-action-keymap "r" rename-lamp)
(keys:bind! lamp-action-keymap "o" other)

(define (lamps)
  (list (completion:source (candidates (vector '("hall lamp" . hall) '("desk lamp" . desk))) (in-order) (category lamp-category))))

(define (reading) (actions-test/acting:start! (lambda () (completion:read "Lamp: " (lamps)))))

(define row (buffers:make "rows" "a row\n"))

(define (row-target view)
  (and (eq? (views:buffer view) row) (completion:make-target lamp-category 'row "a row" 0 5)))

(define (act-in-read! key)
  (let ([r (reading)])
    (actions-test/acting:settled)
    (test-user:press! "C-n C-.")
    (check-equal? '() (actions-test/acting:press! key))
    r))

(define (at-row!)
  (actions-test/acting:show! row)
  (hooks:add! completion:target-finders row-target))

(test "in a category whose commands find the target, an action gets the candidate's value, and its own question waits for the user"
  (act-in-read! "l")
  (check-equal? '((light desk)) (take-done!))
  (act-in-read! "b")
  (check-equal? '((asking desk desk)) (take-done!))
  (check (actions-test/acting:prompt))
  (check-equal? #f (actions:acted-on lamp-category))
  (test-user:press! "y")
  (check-equal? '((broke desk desk)) (take-done!))
  (act-in-read! "r")
  (check (actions-test/acting:prompt))
  (test-user:press! "RET")
  (check-equal? '((rename desk "old")) (take-done!)))

(test "so does an action on a row at point"
  (at-row!)
  (test-user:press! "C-. b")
  (check-equal? '((asking row row)) (take-done!))
  (check (actions-test/acting:prompt))
  (test-user:press! "y")
  (check-equal? '((broke row row)) (take-done!)))

(test "a command that no action runs has none, nor has one after an action that was quit or that raised"
  (commands:run light)
  (test-user:press! "C-. b")
  (check-equal? '() (actions-test/acting:quit-read! "C-g"))
  (commands:run light)
  (check-equal? '((light none) (asking row row) (light none)) (take-done!)))

(test "each action has its own target while another waits, and only its category's"
  (at-row!)
  (test-user:press! "C-. b")
  (act-in-read! "o")
  (check-equal? '((asking row row) (other desk #f)) (take-done!))
  (test-user:press! "y")
  (check-equal? '((broke row row)) (take-done!)))

(test "actions:acted-on takes a category"
  (check-equal? "not a category"
    (guard (c [(assertion-violation? c) (condition-message c)]) (actions:acted-on "lamp"))))
