#!tuna
(import (tuna) (test) (test-runner) (test-user) (web) (layout) (layout-split) (layout-float) (minibuffer) (views) (buffers) (files) (keys) (commands)
        (ask) (ui) (options) (tables) (native) (title-bar) (projects-test trees))

(define laptop (test-user:client))

(define phone (test-user:open-client))

(define (in-app! client system buttons)
  (web:post-report! client
    (list (cons "type" "native")
          (cons "message" (list (cons "type" "app") (cons "system" system) (cons "abilities" '#())
                                (cons "buttons" (if buttons (map cons '("left" "right" "height") buttons) 'null))))))
  (test-user:settle))

(define (rows client)
  (test-user:settle)
  (test-user:elements (test-user:screen client) "title-bar"))

(define (texts group)
  (map test-user:element-text
       (test-user:elements (car (test-user:elements (car (rows laptop)) (string-append "title-bar-" group))) "title-bar-segment")))

(define (page-classes client)
  (test-user:settle)
  (map (lambda (e) (test-user:element-attribute e "class"))
       (filter (lambda (e) (and (pair? e) (symbol? (car e)) (not (eq? (car e) '\x40;))))
               (cddr (car (test-user:elements (test-user:screen client) "layout-page"))))))

(define (home path) (string-append (getenv "HOME") "/" path))

(define (write-file! path)
  (call-with-output-file path (lambda (p) (put-string p "text\n"))))

(for-each (lambda (folder) (mkdir (home folder))) '("tuna-app" "tuna-app/.git" "plain"))
(write-file! (home "tuna-app/notes.org"))
(write-file! (home "plain/list.txt"))

(define notes (files:visit (home "tuna-app/notes.org")))

(define plain (files:visit (home "plain/list.txt")))

(layout:switch-to-buffer notes)

(define user-view (layout:selected-view))

(test "a page in a browser, and one whose app has no buttons over it, have no row"
  (in-app! phone "macos" #f)
  (check-equal? '("layout-page-screen" "echo-area") (page-classes laptop))
  (check-equal? '("layout-page-screen" "echo-area") (page-classes phone)))

(test "a page with the buttons over it has a row above its screen with their room, which follows them as they change, and another page has none"
  (in-app! laptop "macos" '(78 0 32))
  (check-equal? '("title-bar" "layout-page-screen" "echo-area") (page-classes laptop))
  (check-equal? '("layout-page-screen" "echo-area") (page-classes phone))
  (check-equal? "--title-bar-left: 78px; --title-bar-right: 0px; --title-bar-height: 32px"
    (test-user:element-attribute (car (rows laptop)) "style"))
  (in-app! laptop "macos" '(52 0 21.3))
  (check-equal? "--title-bar-left: 52px; --title-bar-right: 0px; --title-bar-height: 21.3px"
    (test-user:element-attribute (car (rows laptop)) "style")))

(test "it shows the project and the buffer's name, and in no project the name alone"
  (test-runner:wait-for-value '("tuna-app" "notes.org") (lambda () (texts "center")))
  (layout:switch-to-buffer plain)
  (projects-test/trees:wait-for-finding)
  (check-equal? '("" "list.txt") (texts "center"))
  (layout:switch-to-buffer notes))

(commands:define-command (ask-line [line (ask:line "Line: ")]) "Asks for a line." line)

(keys:bind! keys:global "C-c a" ask-line)

(test "it speaks for the view last used in the user's windows, while a view at a side, a prompt or a popup is selected"
  (let ([side ((layout-split:display-at-side 'left 0 '(columns 20)) (buffers:make "side" "side\n"))])
    (layout:select! side)
    (check (eq? side (layout:selected-view)))
    (check-equal? '("tuna-app" "notes.org") (texts "center"))
    (layout:select! user-view)
    (layout:delete-part! (layout:view-node side)))
  (test-user:press! "C-c a")
  (check (not (eq? user-view (layout:selected-view))))
  (check-equal? '("tuna-app" "notes.org") (texts "center"))
  (test-user:press! "C-g")
  (let ([popup (layout-float:show-at! user-view 1 (buffers:make "popup" "popup\n") '(columns 10) '(lines 2))])
    (check-equal? '("tuna-app" "notes.org") (texts "center"))
    (layout-float:close! popup))
  (layout-split:split-view! user-view (layout-split:direction row))
  (let ([other (car (remq user-view (filter (lambda (v) (eq? notes (views:buffer v))) (layout:views))))])
    (layout:select! other)
    (layout:switch-to-buffer plain)
    (check-equal? '("" "list.txt") (texts "center"))
    (layout:delete-part! (layout:view-node other)))
  (layout:select! user-view)
  (check-equal? '("tuna-app" "notes.org") (texts "center")))

(define failing? #t)

(ui:define-segment first-placed (show (lambda (view) "first")))
(ui:define-segment second-placed (show (lambda (view) "second")))
(ui:define-segment earlier (show (lambda (view) "earlier")))
(ui:define-segment flaky (show (lambda (view) (if failing? (error 'flaky "it broke") "fine"))))

(test "segments stand in their group by number, equal numbers in the order first placed"
  (tables:set! title-bar:segments first-placed (title-bar:left 20))
  (tables:set! title-bar:segments second-placed (title-bar:left 20))
  (tables:set! title-bar:segments earlier (title-bar:left 1.5))
  (check-equal? '("earlier" "first" "second") (texts "left"))
  (tables:set! title-bar:segments second-placed (title-bar:right 0))
  (tables:set! title-bar:segments earlier (title-bar:center 30))
  (check-equal? '(("first") ("tuna-app" "notes.org" "earlier") ("second")) (map texts '("left" "center" "right")))
  (for-each (lambda (segment) (tables:remove! title-bar:segments segment)) (list first-placed second-placed earlier)))

(test "a segment that raises is reported once and shows nothing until it shows again, and what is no place is reported"
  (tables:set! title-bar:segments flaky (title-bar:right 10))
  (tables:set! title-bar:segments earlier 5)
  (check-equal? '("not a place" "it broke")
    (map condition-message (test-runner:reports-during (lambda () (test-user:settle) (test-user:settle)))))
  (check-equal? '("") (texts "right"))
  (set! failing? #f)
  (check-equal? '("fine") (texts "right"))
  (for-each (lambda (segment) (tables:remove! title-bar:segments segment)) (list flaky earlier)))

(test "a place takes a real number"
  (for-each
    (lambda (who place) (check-raises (test-runner:raised-with who "not a real number") (place "1")))
    '(title-bar:left title-bar:center title-bar:right) (list title-bar:left title-bar:center title-bar:right)))

(test "a procedure in title-bar:show? decides for each client, with no room left where there are no buttons, and #f takes the row from any"
  (options:set! title-bar:show? (lambda (client) (not (eq? 'ios (native:system client)))))
  (in-app! phone "ios" #f)
  (let ([browser (test-user:open-client)])
    (check-equal? '(1 0 1) (map (lambda (client) (length (rows client))) (list laptop phone browser)))
    (check-equal? #f (test-user:element-attribute (car (rows browser)) "style"))
    (web:close-client! browser))
  (options:set! title-bar:show? (lambda (client) #f))
  (check-equal? '() (rows laptop))
  (options:unset! title-bar:show?))

(test "a client for which title-bar:show? raises is reported once and has the row where auto shows it"
  (options:set! title-bar:show? (lambda (client) (if (eq? client laptop) (error 'show "no answer") #t)))
  (check-equal? '("no answer")
    (map condition-message (test-runner:reports-during (lambda () (test-user:settle) (test-user:settle)))))
  (check-equal? '(1 1) (map (lambda (client) (length (rows client))) (list laptop phone)))
  (options:unset! title-bar:show?))

(define clicked #f)

(commands:define-command (note-click [event (keys:command-event)])
  "Notes the view a click on a segment is of."
  (set! clicked (layout:part-view (views:posn-node (keys:event-end event)))))

(tables:define-table press-keys "Clicks on the pressable segment.")

(keys:bind! press-keys "<mouse-1>" note-click)

(ui:define-segment pressable (show (lambda (view) "press")) (keymap press-keys))

(define (press!)
  (let* ([row (car (rows laptop))]
         [marks (map (lambda (e) (test-user:element-attribute e "data-tuna-at"))
                     (list (car (test-user:elements-with row "type")) (car (test-user:elements row "title-bar-left")) row))])
    (for-each
      (lambda (action)
        (web:post-input! laptop
          (list (cons "type" "pointer") (cons "action" action) (cons "button" 1) (cons "clicks" 1) (cons "mods" '#())
                (cons "at" (list->vector marks)) (cons "in" '#(0.5 0.5)))))
      '("down" "up"))
    (test-user:settle)))

(test "a click on a segment runs its command on the view the row speaks for, whichever is selected"
  (tables:set! title-bar:segments pressable (title-bar:left 10))
  (let ([side ((layout-split:display-at-side 'left 0 '(columns 20)) (buffers:find "side"))])
    (layout:select! side)
    (press!)
    (check (eq? user-view clicked))
    (check (eq? side (layout:selected-view))))
  (tables:remove! title-bar:segments pressable))
