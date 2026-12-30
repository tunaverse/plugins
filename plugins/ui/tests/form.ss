#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (ui) (ui form) (minibuffer) (buffers) (document) (views) (layout) (commands) (keys) (modes) (hooks) (tables))

(tables:define-table keymap)
(hooks:define-hook mode-hook "Called in the form when its mode is set.")
(modes:define-major-mode mode (parent ui/form:mode) (lighter "Pet") (keymap keymap) (hook mode-hook))

(define saved #f)

(define (here) (ui/form:in (layout:selected-view)))
(define (value name) (ui/form:value (here) name))

(commands:define-command (save) "Keeps the name." (let ([form (ui/form:in (views:current))]) (ui/form:check! form) (set! saved (ui/form:value form 'name))))
(keys:bind! keymap "C-c C-c" save)
(commands:define-command (kill) "Kills the buffer." (buffers:kill! (views:buffer (views:current))))
(keys:bind! keymap "C-c k" kill)

(define (rows form)
  (ui/form:offer! form 'tag (string-append "for " (ui/form:value form 'name)))
  (append
    (list (ui/form:title "Pet")
          (apply ui/form:row "Name" (ui/form:text 'name "10rem" "Rex")
            (cond
              [(not (ui/form:given form 'name)) (list (ui/form:missing 'name "Name it"))]
              [(string=? "bad" (ui/form:given form 'name)) (list (ui/form:mistake 'name "Not that"))]
              [else '()]))
          (ui/form:row "Kind" (ui/form:one-of 'kind '((dog . "Dog") (cat . "Cat")))))
    (if (eq? 'dog (ui/form:value form 'kind)) (list (ui/form:row "Walks" (ui/form:number 'walks "4rem") (ui/form:text 'where "8rem" #f "in"))) '())
    (list (ui/form:row "Days" (ui/form:several-of 'days '((1 . "Mon") (2 . "Tue") (3 . "Wed"))))
          (ui/form:row "Notes" (ui/form:lines 'notes "Anything"))
          (ui/form:row "Tag" (ui/form:text 'tag "10rem" #f))
          (ui/form:row "" (ui/form:button save "Save" "C-c C-c" #t) (ui/form:button ui/form:cancel "Cancel" "C-c C-k")))))

;; By a command, as whatever shows a form does.
(commands:define-command (show) "Shows the form."
  (ui/form:show! (ui/form:make "*pet*" mode '((name . "") (kind . dog) (walks . "2") (days 2)) rows))
  (ui/form:go-to! (here) 'name))

(define (open!)
  (for-each ui/form:close! (filter values (map ui/form:of-buffer (buffers:all))))
  (layout:reset-layout)
  (set! saved #f)
  (commands:run show)
  (test-user:settle))

(define (elements class) (test-user:settle) (test-user:elements (test-user:screen) class))
(define (texts class) (map test-user:element-text (elements class)))
(define (chosen) (map test-user:element-text (filter (lambda (e) (equal? "true" (test-user:element-attribute e "aria-pressed"))) (elements "ui-form-choice"))))
(define (choice label) (find (lambda (e) (equal? label (test-user:element-text e))) (elements "ui-form-choice")))
(define (refused thunk) (length (eval-test/caught-reports:during thunk)))
(define (place) (ui/form:place (here)))

(test "TAB and RET go through fields, choices and buttons and round, and S-TAB back"
  (open!)
  (check-equal? '(kind walks where days notes tag)
    (let loop ([keys '("TAB" "RET" "TAB" "TAB" "TAB" "TAB")] [places '()])
      (if (null? keys) (reverse places) (begin (test-user:press! (car keys)) (loop (cdr keys) (cons (place) places))))))
  (test-user:press! "TAB TAB TAB")
  (check-equal? 'name (place))
  (test-user:press! "S-TAB S-TAB S-TAB")
  (check-equal? 'tag (place)))

(test "keys choose, and a row that goes and comes back holds what was typed"
  (open!)
  (test-user:press! "TAB TAB")
  (test-user:type! "7")
  (test-user:press! "TAB")
  (test-user:type! "the park")
  (check-equal? '("7" "the park") (list (value 'walks) (value 'where)))
  (test-user:press! "S-TAB S-TAB SPC")
  (check-equal? '(cat ("Name" "Kind" "Days" "Notes" "Tag" "")) (list (value 'kind) (texts "ui-form-label")))
  (test-user:press! "<left>")
  (check-equal? '(dog "7" "the park") (map value '(kind walks where)))
  (check-equal? '("Dog" "Tue") (chosen))
  (test-user:press! "TAB TAB TAB SPC <left> SPC")
  (check-equal? '(1 2 3) (value 'days))
  (test-user:press! "<right> <right> SPC")
  (check-equal? '(1 3) (value 'days)))

(test "clicks choose, and press the buttons"
  (open!)
  (test-user:click-element! (choice "Cat"))
  (test-user:click-element! (choice "Mon"))
  (check-equal? '("Cat" "Mon" "Tue") (chosen))
  (check-equal? 'days (place))
  (test-user:click-element! (choice "Tue"))
  (check-equal? '("Cat" "Mon") (chosen))
  (check-equal? 1 (refused (lambda () (test-user:click-element! (car (elements "ui-form-main"))))))
  (check-equal? '(name #f) (list (place) saved))
  (test-user:type! "Rex")
  (test-user:click-element! (car (elements "ui-form-main")))
  (check-equal? "Rex" saved))

(test "a line's end is let into a field of one line and taken out, and starts a line in one of several"
  (open!)
  (test-user:type! "Rex")
  (test-user:press! "TAB TAB TAB TAB TAB")
  (test-user:type! "one")
  (test-user:press! "RET")
  (test-user:type! "two")
  (check-equal? "one\ntwo" (value 'notes))
  ;; Up from the first line goes to its start before it leaves the field.
  (test-user:press! "<up> <up> <up>")
  (check-equal? 'days (place))
  (test-user:press! "TAB <down>")
  (check-equal? 'tag (place)))

(test "what is missing is said once it is asked for, and a mistake once point has left its field"
  (open!)
  (check-equal? '() (texts "ui-form-note"))
  (check-equal? 1 (refused (lambda () (test-user:press! "C-c C-c"))))
  (check-equal? '(("MistakeName it") name) (list (texts "ui-form-note") (place)))
  (open!)
  (test-user:type! "bad")
  (check-equal? '(() ("Not that")) (list (texts "ui-form-note") (texts "ui-form-aside")))
  (test-user:press! "TAB")
  (check-equal? '(("MistakeNot that") ()) (list (texts "ui-form-note") (texts "ui-form-aside")))
  (check-equal? 1 (refused (lambda () (test-user:press! "C-c C-c"))))
  (check-equal? '(name #f) (list (place) saved)))

(test "an offer follows what it is made of until the user writes over it, and changes nothing by itself"
  (open!)
  (check-equal? #f (ui/form:changed? (here)))
  (test-user:type! "Rex")
  (check-equal? '("for Rex" #t) (list (value 'tag) (ui/form:changed? (here))))
  (test-user:press! "S-TAB S-TAB S-TAB")
  (test-user:type! "mine")
  (test-user:press! "TAB TAB TAB")
  (test-user:type! "!")
  (check-equal? '("Rex!" "mine") (list (value 'name) (value 'tag))))

(test "an offer cleared by the user leaves the field to what is typed"
  (open!)
  (test-user:type! "Rex")
  (test-user:press! "S-TAB S-TAB S-TAB DEL")
  (check-equal? "" (value 'tag))
  (test-user:type! "Zed")
  (check-equal? "Zed" (value 'tag)))

(test "a form with something filled in asks before its buffer is killed"
  (open!)
  (test-user:type! "Rex")
  (test-user:press! "C-c k")
  (test-user:type! "n")
  (test-user:settle)
  (check-equal? "Rex" (value 'name))
  (test-user:press! "C-c k")
  (test-user:type! "y")
  (test-user:settle)
  (check-equal? #f (here)))

(test "leaving asks first where something would be lost, and goes back to the buffer before"
  (open!)
  (test-user:press! "C-g")
  (check-equal? #f (here))
  (open!)
  (test-user:type! "Rex")
  (test-user:press! "C-g")
  (test-user:type! "n")
  (test-user:settle)
  (check-equal? "Rex" (value 'name))
  (test-user:press! "C-g")
  (test-user:type! "y")
  (test-user:settle)
  (check-equal? #f (here)))

(test "ui:showcase leads to a form with every kind of field"
  (layout:reset-layout)
  (views:with-view (layout:selected-view) (commands:run ui:showcase))
  (let* ([view (layout:selected-view)] [doc (buffers:document (views:buffer view))]
         [button (let loop ([p (- (document:length doc) 1)])
                   (let ([t (document:token doc p)]) (if (and (document:node? t) (document:node-attribute t 'page #f)) t (loop (- p 1)))))])
    (views:set-point! view (+ (document:node-start button) 1))
    (test-user:settle)
    (test-user:press! "RET")
    (check-equal? '("A form") (texts "ui-form-title"))))
