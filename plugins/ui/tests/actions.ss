#!tuna
(import (tuna) (test) (test-runner) (test-user) (haml) (commands) (keys) (layout) (tables) (views) (buffers) (document) (ui) (ui-test) (ui-test forest)
        (ui-test staging))

(define action ui-test/staging:action)
(define ran ui-test/staging:ran)

(define b (ui-test/forest:show! (ui-test/staging:tree "*staging*" "a" "b" "c" "d")))

(define v (layout:selected-view))

(define (title key name) (test-user:element-attribute (action v key name) "title"))

(define click!
  (case-lambda
    [(key name) (click! key name "<mouse-1>")]
    [(key name mouse-key) (test-user:click-element! (action v key name) mouse-key)]))

(define (mark! . keys) (for-each (lambda (key) (ui:set-tree-mark! b key #\*)) keys))

(test "an action is a button a screen reader names by its title, out of the tab order, whose clicks run its command and whose press and drag do nothing"
  (check-equal? '("button" "-1" "Stage" "+")
                (append (map (lambda (name) (test-user:element-attribute (action v "a" "Stage") name)) '("type" "tabindex" "aria-label"))
                        (list (test-user:element-text (action v "a" "Stage")))))
  (check-equal? (append (map (lambda (key) (cons key ui-test/staging:stage)) '("<mouse-1>" "<double-mouse-1>" "<triple-mouse-1>"))
                        (map (lambda (key) (cons key keys:ignore))
                             '("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" "<drag-mouse-1>")))
                (keys:bindings ui-test/staging:stage-action-keys))
  (check-equal? (list #t #f "Stage" ui-test/staging:stage)
                (list (ui:action? ui-test/staging:stage-action) (ui:action? 'stage) (ui:action-title ui-test/staging:stage-action)
                      (ui:action-command ui-test/staging:stage-action))))

(test "a title names the key its command has in the view, the shortest, follows a rebinding, and names none for a command with a mouse key alone"
  (check-equal? "Stage" (title "a" "Stage"))
  (keys:bind! ui-test/staging:keymap "<mouse-3>" ui-test/staging:stage)
  (check-equal? "Stage" (title "a" "Stage"))
  (keys:bind! ui-test/staging:keymap "C-c C-s" ui-test/staging:stage)
  (check-equal? "Stage  C-c C-s" (title "a" "Stage"))
  (keys:bind! ui-test/staging:keymap "s" ui-test/staging:stage)
  (check-equal? '("Stage  s" "Stage  s" "Discard") (list (title "a" "Stage") (title "d" "Stage") (title "a" "Discard")))
  (keys:bind! ui-test/staging:keymap "s" keys:undefined)
  (check-equal? "Stage  C-c C-s" (title "a" "Stage"))
  (keys:unbind! ui-test/staging:keymap "s")
  (keys:unbind! ui-test/staging:keymap "<mouse-3>"))

(test "a title names a key of the keymap of the row at point"
  (tables:define-table row-keymap)
  (keys:unbind! ui-test/staging:keymap "C-c C-s")
  (keys:bind! row-keymap "R" ui-test/staging:stage)
  (let ([tree (ui:make-tree "*row keymaps*"
                (lambda (row) (if row '() (list (ui:tree-leaf "bound" "bound" row-keymap) (ui:tree-leaf "bare" "bare" #f))))
                (lambda (row view text open?) (list text (ui:draw-actions view (list ui-test/staging:stage-action)))))])
    (ui-test/forest:show! tree)
    (ui-test/forest:go! "bound")
    (check-equal? "Stage  R" (title "bound" "Stage"))
    (ui-test/forest:go! "bare")
    (check-equal? "Stage" (title "bound" "Stage"))
    (ui-test/forest:show! b)))

(tables:define-table menu-keys)

(test "a title follows a key bound in a prefix keymap"
  (tables:define-table prefix)
  (keys:bind! ui-test/staging:keymap "x" prefix)
  (check-equal? "Stage" (title "a" "Stage"))
  (keys:bind! prefix "y" ui-test/staging:stage)
  (check-equal? "Stage  x y" (title "a" "Stage"))
  (keys:unbind! ui-test/staging:keymap "x"))

(test "a title is of the view's own keys, whatever view is selected and whatever menu or prompt is open"
  (keys:bind! ui-test/staging:keymap "s" ui-test/staging:stage)
  (let ([temporary (keys:push-keymap! (test-user:client) menu-keys (lambda (found command) #t) void)])
    (keys:bind! menu-keys "s" ui-test/staging:discard)
    (check-equal? '("Stage  s" "Discard") (list (title "a" "Stage") (title "a" "Discard")))
    (temporary)))

(test "a click on an action runs it on its row, wherever point is, and moves nothing and marks no region"
  (ui-test/forest:go! "a")
  (click! "c" "Stage")
  (check-equal? '(((stage "c")) "a" #f) (list (ran) (ui-test/forest:at) (views:mark v))))

(test "a click on an action of a marked row runs it on every marked row, and on that of another row on that row alone; a prefix argument counts no rows"
  (mark! "a" "d")
  (click! "d" "Discard")
  (click! "b" "Discard")
  (test-user:press! "C-u 3")
  (click! "b" "Stage")
  (check-equal? '((discard "a" "d") (discard "b") (stage "b")) (ran))
  (check-equal? '("a" "d") (map ui:tree-row-key (ui:tree-marked-rows b #\*))))

(test "by key the marked rows are acted on, then the row at point"
  (test-user:press! "s")
  (ui:tree-unmark-all b)
  (test-user:press! "s")
  (check-equal? '((stage "a" "d") (stage "a")) (ran)))

(test "the second click of a double click runs the action again, and selects no word"
  (click! "b" "Stage" "<double-mouse-1>")
  (check-equal? '(((stage "b")) ()) (list (ran) (views:region-bounds v))))

(test "a click elsewhere on a row leaves the rows an operation acts on as they were"
  (mark! "a")
  (check-equal? '("a")
    (let ([rows #f])
      (commands:define-command (note-rows) "Notes." (set! rows (map ui:tree-row-key (ui:tree-operation-rows v))))
      (keys:bind! ui:tree-row-keys "<mouse-2>" note-rows)
      (test-user:click-element! (car (test-user:elements (cadr (ui-test:elements v "ui-tree-row")) "ui-tree-label")) "<mouse-2>")
      (keys:unbind! ui:tree-row-keys "<mouse-2>")
      rows))
  (ui:tree-unmark-all b))

(define (raises who message thunk) (check-raises (ui-test:raised? who message) (thunk)))

(test "ui:draw-actions marks a button as its third argument says, and checks its arguments"
  (check-equal? "<span class=\"ui-actions\"><button class=\"ui-action\" type=\"button\" tabindex=\"-1\" aria-label=\"Stage\" title=\"Stage  s\" data-tuna-at=\"mark-Stage\">+</button></span>"
                (html->string (ui:draw-actions v (list ui-test/staging:stage-action) (lambda (a) (string-append "mark-" (ui:action-title a))))))
  (raises 'ui:draw-actions "not a view" (lambda () (ui:draw-actions b '())))
  (raises 'ui:draw-actions "not a list of actions" (lambda () (ui:draw-actions v (list 'stage))))
  (raises 'ui:draw-actions "not a procedure or #f" (lambda () (ui:draw-actions v '() "k1"))))

(test "ui:define-action refuses a title that is no string, and a form without an icon"
  (define (message module) (guard (c [(message-condition? c) (condition-message c)]) (load-module! module)))
  (check-equal? '("a title that is not a string" "a title, an icon and a command clause are required")
                (map message '((ui-test action-title-symbol) (ui-test action-no-icon)))))

(test "ui:draw-field puts a view's drawing in a field, a placeholder over it when given, and what stands below it"
  (define (draw placeholder below) (html->string (ui:draw-field (haml (:i "text")) placeholder below)))
  (check-equal? "<div class=\"ui-field-area\"><div class=\"ui-field\"><i>text</i></div></div>" (draw #f '()))
  (check-equal? "<div class=\"ui-field-area\"><div class=\"ui-field\"><i>text</i><span class=\"ui-field-placeholder\">Message</span></div><p>Note</p></div>"
                (draw "Message" (list (haml (:p "Note")))))
  (raises 'ui:draw-field "not HTML" (lambda () (ui:draw-field "text" #f '())))
  (raises 'ui:draw-field "not a string or #f" (lambda () (ui:draw-field '() 'message '())))
  (raises 'ui:draw-field "not a list of HTML" (lambda () (ui:draw-field '() #f "Note"))))
