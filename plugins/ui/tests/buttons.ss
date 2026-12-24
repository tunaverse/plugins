#!tuna
(import (tuna) (test) (haml) (test-user) (web) (layout) (views) (buffers) (document) (keys) (commands) (editing) (tables) (ui) (ui-test))

(define view ui-test:view)

(define pushed '())

(commands:define-command (note [button (ui:pushed-button)])
  "Notes the button pushed."
  (set! pushed (cons (document:node-attribute button 'n) pushed)))

(ui:define-button go note)
(ui:define-link more note)
(buffers:define-kind em (inline))

(define (button-elements v)
  (map (lambda (e) (cons* (car e) (car (ui-test:classes e))
                          (append (map (lambda (name) (test-user:element-attribute e name)) '("type" "role" "href" "tabindex" "aria-disabled"))
                                  (list (test-user:element-text e)))))
       (append (ui-test:elements v "ui-button") (ui-test:elements v "ui-link"))))

(tables:define-table marked-keys)

(define b (buffers:make "*buttons*" (buffers:text '() "Run " (go '((n . 1)) "Go") " or " (more '((n . 2)) "more") "\n")))

(test "a button kind binds a click, the middle button and RET to its command, and a press or a drag to keys:ignore"
  (check-equal? (list (cons "<mouse-1>" note) (cons "<mouse-2>" note) (cons "RET" note) (cons "<down-mouse-1>" keys:ignore)
                      (cons "<drag-mouse-1>" keys:ignore) (cons "<drag-mouse-2>" keys:ignore))
    (keys:bindings go-keys)))

(test "a button draws as button.ui-button of type button, out of the tab order, and a link as a.ui-link of role link with no href"
  (ui-test:show! b)
  (check-equal? '((button "ui-button" "button" #f #f "-1" #f "Go") (a "ui-link" #f "link" #f #f #f "more")) (button-elements (view))))

(test "a link's title attribute is its tooltip; a link with none, or with a title that is no string, has none"
  (check-equal? '("Goes to more" #f #f)
    (map (lambda (e) (test-user:element-attribute e "title"))
         (ui-test:elements
           (views:make (buffers:make "*titles*" (buffers:text '() (more '((title . "Goes to more")) "a") (more '() "b") (more '((title . 5)) "c") "\n")))
           "ui-link"))))

(test "a link's tooltip leaves out the characters that would show its letters in another order"
  (check-equal? '("https://a.example/gpj.exe")
    (map (lambda (e) (test-user:element-attribute e "title"))
         (ui-test:elements
           (views:make (buffers:make "*turned*" (buffers:text '() (more '((title . "https://a.example/\x202e;gpj\x202d;.exe")) "a") "\n")))
           "ui-link"))))

(test "a click on a button or link runs its command and leaves point and the selected view"
  (views:set-point! (view) 3)
  (ui-test:click-at! (view) 7)
  (ui-test:click-token! (view) 13)
  (check-equal? '((2 1) 3) (list pushed (views:point (view)))))

(test "a click runs the command for the view clicked, which stays unselected"
  (let ([other (views:make b)] [selected (view)])
    (ui-test:click-at! other 15)
    (check-equal? '(2 2 1) pushed)
    (check (eq? selected (view)))))

(test "the middle button pushes a button, and a middle drag off one pushes nothing"
  (ui-test:click-at! (view) 7 "<mouse-2>")
  (ui-test:drawn (view))
  (test-user:press-button! (view) 7 "<down-mouse-2>")
  (test-user:move-pointer! 2)
  (test-user:release-button! 2)
  (check-equal? '(1 2 2 1) pushed))

(test "RET with point in a button pushes it; outside every button the command's parameter raises"
  (views:set-point! (view) 7)
  (test-user:press! "RET")
  (check-equal? '(1 1 2 2 1) pushed)
  (views:set-point! (view) 2)
  (check-raises (ui-test:raised? 'ui:pushed-button "no button is at the click or at point")
    (views:with-view (view) (ui:pushed-button))))

(test "the node a click names is the button's even when its label holds other nodes"
  (buffers:replace! b 1 1 (go '((n . 3)) (em '() "Bold")))
  (ui-test:click-at! (view) 4)
  (check-equal? 3 (car pushed)))


(define d (buffers:make "*disabled*" (buffers:text '() "Off " (go '((n . 4) (disabled . #t)) "Go") " " (more '((n . 5) (disabled . yes)) "more") "\n")))

(test "a button or link whose disabled attribute is not #f draws aria-disabled and is inert, and a click or RET on it runs nothing"
  (ui-test:show! d)
  (check-equal? '((button "ui-button" "button" #f #f "-1" "true" "Go") (a "ui-link" #f "link" #f #f "true" "more")) (button-elements (view)))
  (let ([before pushed] [other (views:make d)])
    (views:set-point! (view) 2)
    (ui-test:click-at! (view) 7)
    (ui-test:click-token! (view) 10)
    (ui-test:click-at! other 12)
    (ui-test:click-at! (view) 7 "<mouse-2>")
    (check-equal? (list #t 2) (list (eq? pushed before) (views:point (view))))
    (views:set-point! (view) 7)
    (test-user:press! "RET")
    (views:set-point! (view) 12)
    (test-user:press! "RET")
    (check-equal? (list #t keys:ignore) (list (eq? pushed before) (views:with-view (view) (keys:lookup (test-user:client) "RET"))))))

(test "ui:disabled-keys binds the keys a button kind binds to keys:ignore"
  (check-equal? '(("<mouse-1>" . keys:ignore) ("<mouse-2>" . keys:ignore) ("RET" . keys:ignore) ("<down-mouse-1>" . keys:ignore)
                  ("<drag-mouse-1>" . keys:ignore) ("<drag-mouse-2>" . keys:ignore))
    (map (lambda (b) (cons (car b) (commands:command-name (cdr b)))) (keys:bindings ui:disabled-keys))))

(test "the layout's part mode reads keys in its own view, so RET there still leaves it on a disabled button"
  (let ([before pushed])
    (views:set-point! (view) 7)
    (test-user:press! "C-x w w")
    (check (layout:part-mode?))
    (test-user:press! "RET")
    (check-equal? (list #f #t) (list (layout:part-mode?) (eq? pushed before)))))

(test "without the attribute, the same button pushes again"
  (buffers:splice! d 5 9 (document:from-datum (go '((n . 4)) "Go")))
  (views:set-point! (view) 7)
  (test-user:press! "RET")
  (check-equal? 4 (car pushed)))

(test "the forms and helpers check what they are given"
  (check-equal? "expected (ui:define-button id command)"
    (guard (c [(syntax-violation? c) (condition-message c)]) (load-module! '(ui-test button-number))))
  (check-raises (ui-test:raised? 'ui:define-link "not a command") (load-module! '(ui-test link-number)))
  (check-raises (ui-test:raised? 'ui:label "not a string") (ui:label 'x))
  (check-raises (ui-test:raised? 'ui:label "not a string") (ui:label "x" 'y))
  (check-raises (ui-test:raised? 'ui:row "not HTML") (ui:row "x"))
  (check-raises (ui-test:raised? 'ui:marked-button "not a keymap") (ui:marked-button 'keys "Run"))
  (check-raises (ui-test:raised? 'ui:marked-button "not a string") (ui:marked-button marked-keys 'run))
  (check-raises (ui-test:raised? 'ui:marked-button "not a string or #f") (ui:marked-button marked-keys "Run" 1))
  (check-raises (ui-test:raised? 'ui:button-row "not HTML") (ui:button-row "x"))
  (check-raises (ui-test:raised? 'ui:button-row "not a column") (ui:button-row -1 (ui:label "idle"))))

(test "a button row given a column first carries it as its indent, and one given none or 0 carries no style"
  (let ([style (lambda (row)
                 (let ([c (test-user:client)])
                   (web:send-screen! c row "ui")
                   (test-user:element-attribute (car (test-user:elements (test-user:screen c) "ui-button-row")) "style")))])
    (check-equal? '("--ui-button-row-indent:4" #f #f)
      (list (style (ui:button-row 4 (ui:label "idle"))) (style (ui:button-row 0 (ui:label "idle"))) (style (ui:button-row (ui:label "idle")))))))

(test "a marked button is a button.ui-button of type button, out of the tab order, marked with its keymap and part; a button row is a div.ui-button-row of its items, with a separator hidden from assistive technology between each two"
  (let* ([c (test-user:client)]
         [sxml (begin (web:send-screen! c (ui:button-row (ui:marked-button marked-keys "Run" "3-0") (ui:marked-button marked-keys "Stop")
                                                         (ui:label "idle"))
                                        "ui")
                      (test-user:screen c))]
         [row (car (test-user:elements sxml "ui-button-row"))])
    (check-equal? (list (list '("ui-button") "button" "-1" (views:keymap-mark marked-keys "3-0") "Run")
                        (list '("ui-button") "button" "-1" (views:keymap-mark marked-keys) "Stop"))
      (map (lambda (e) (list (ui-test:classes e) (test-user:element-attribute e "type") (test-user:element-attribute e "tabindex")
                             (test-user:element-attribute e "data-tuna-at") (test-user:element-text e)))
           (test-user:elements row "ui-button")))
    (check-equal? '("idle") (map test-user:element-text (test-user:elements row "ui-label")))
    (check-equal? '(("|" "true") ("|" "true"))
      (map (lambda (e) (list (test-user:element-text e) (test-user:element-attribute e "aria-hidden")))
           (test-user:elements row "ui-button-row-separator")))))

(test "labels and rows are HTML: a span.ui-label with the class given, and a div.ui-row of items"
  (let* ([c (test-user:client)]
         [sxml (begin (web:send-screen! c (ui:row (ui:label "Name") (ui:label "notes.org" "file")) "ui") (test-user:screen c))]
         [row (car (test-user:elements sxml "ui-row"))])
    (check-equal? '((("ui-label") "Name") (("ui-label" "file") "notes.org"))
      (map (lambda (e) (list (ui-test:classes e) (test-user:element-text e))) (test-user:elements row "ui-label")))))

(test "a button whose text an edit removed between its press and its release runs nothing and says the click is stale"
  (let ([e (buffers:make "*edited*" (buffers:text '() "Run " (go '((n . 6)) "Go") "\n"))] [before pushed])
    (ui-test:show! e)
    (ui-test:drawn (view))
    (test-user:press-button! (view) 5)
    (buffers:replace! e 1 (- (document:length (buffers:document e)) 1) "Gone\n")
    (check-equal? '("Stale click: what was clicked is gone") (ui-test:report-messages (lambda () (test-user:release-button! 5))))
    (check-equal? before pushed)))

(test "ui:key draws a key by its name: with the name keyboards print, a label, a title; a modifier can be held, a single key repeats"
  (define (drawn . arguments) (let ([e (cadr (html->sxml (apply ui:key arguments)))])
    (cons (test-user:element-text e)
          (map (lambda (name) (test-user:element-attribute e name)) '("data-key" "aria-label" "aria-pressed" "data-key-repeats")))))
  (check-equal? '("ctrl" "C-" #f "false" #f) (drawn "C-"))
  (check-equal? '("←" "<left>" #f #f "") (drawn "<left>"))
  (check-equal? '("C-g" "C-g" #f #f "") (drawn "C-g"))
  (check-equal? '("save" "C-x C-s" "Save the file" #f #f) (drawn "C-x C-s" "save" "Save the file"))
  (check-raises (ui-test:raised? 'keys:sequence-keys "not a valid key sequence") (ui:key "C-xx"))
  (check-raises (ui-test:raised? 'ui:key "not a string or HTML") (ui:key "ESC" 'esc))
  (check-raises (ui-test:raised? 'ui:key "not a string or #f") (ui:key "ESC" "esc" 1)))
