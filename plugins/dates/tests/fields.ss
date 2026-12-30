#!tuna
(import (tuna) (test) (test-runner) (test-user) (dates) (dates words) (ui form) (completion) (completion-popup) (commands) (buffers) (views) (layout) (modes) (keys) (hooks) (tables)
        (only (datetime) make-plain-date plain-date->iso8601))

(tables:define-table keymap)
(hooks:define-hook mode-hook "Called in the form when its mode is set.")
(modes:define-major-mode mode (parent ui/form:mode) (lighter "Meeting") (keymap keymap) (hook mode-hook))

(define (here) (ui/form:in (layout:selected-view)))

(define (rows form)
  (list (ui/form:row "On" (dates:date-field 'on) (dates:time-field 'at 24 "at"))
        (ui/form:row "Place" (ui/form:text 'place "10rem" #f))))

;; By a command, as whatever shows a form does.
(commands:define-command (show) "Shows the form."
  (ui/form:show! (ui/form:make "*meeting*" mode (list (cons 'on (dates/words:write-date (make-plain-date 2027 1 28))) '(at . "9:00") '(place . "")) rows))
  (ui/form:go-to! (here) 'on))

(commands:define-command (check) "Checks the form." (ui/form:check! (ui/form:in (views:current))))
(commands:define-command (go name) "Goes to the field NAME, as a click does." (ui/form:go-to! (ui/form:in (views:current)) name))
(define (go! name) (views:with-view (layout:selected-view) (commands:run go name)) (test-user:settle))

;; By a key, which opens the list.
(define (enter-time!) (go! 'place) (test-user:press! "S-TAB") (check-equal? #t (listing?)))

(define (open!)
  (for-each ui/form:close! (filter values (map ui/form:of-buffer (buffers:all))))
  (layout:reset-layout)
  (commands:run show)
  (test-user:settle))

(define (elements class) (test-user:settle) (test-user:elements (test-user:screen) class))
(define (month) (map test-user:element-text (elements "dates-month-title")))
(define (date) (let ([d (dates:date-in (here) 'on)]) (and d (plain-date->iso8601 d))))
(define (at) (ui/form:value (here) 'at))
(define (listing?) (views:with-view (layout:selected-view) (and (completion:current-session) #t)))
(define (labelled class label) (find (lambda (e) (equal? label (test-user:element-attribute e "aria-label"))) (elements class)))

(test "the arrows go by day and week through the month under the date, and typing replaces it"
  (open!)
  (check-equal? '("January 2027") (month))
  (test-user:press! "<right> <down>")
  (check-equal? '("2027-02-05" ("February 2027")) (list (date) (month)))
  (test-user:press! "<next>")
  (check-equal? "2027-03-05" (date))
  (test-user:type! "2027-04-09")
  (check-equal? '("2027-04-09" ("April 2027")) (list (date) (month)))
  (test-user:press! "TAB")
  (check-equal? '("Fri 9 Apr 2027" ()) (list (ui/form:value (here) 'on) (month))))

(test "a click turns the month and leaves the date, and one on a day takes it and goes on"
  (open!)
  (test-user:click-element! (labelled "dates-arrow" "Next month"))
  (check-equal? '("2027-01-28" ("February 2027")) (list (date) (month)))
  (test-user:click-element! (labelled "dates-day" "Wednesday 10 February 2027"))
  (check-equal? '("2027-02-10" at) (list (date) (ui/form:place (here)))))

(test "the times open with the field, and what is typed is read; a row is taken once moved to"
  (open!)
  (test-user:press! "TAB")
  (check-equal? #t (listing?))
  (test-user:type! "3p")
  (test-user:press! "TAB")
  (check-equal? '("15:00" place #f) (list (at) (ui/form:place (here)) (listing?)))
  (for-each
    (lambda (leave!)
      (enter-time!)
      (test-user:type! "3p")
      (leave!)
      (test-user:settle)
      (check-equal? "15:00" (at))
      (enter-time!)
      (leave!)
      (test-user:settle)
      (check-equal? "15:00" (at)))
    (list (lambda () (test-user:press! "S-TAB")) (lambda () (go! 'place)) (lambda () (views:with-view (layout:selected-view) (commands:run check)))))
  (enter-time!)
  (test-user:press! "<down> TAB")
  (check-equal? "15:30" (at))
  (enter-time!)
  (test-user:type! "15:00")
  (test-user:press! "<down> RET")
  (check-equal? '("15:30" place) (list (at) (ui/form:place (here)))))

(test "C-g closes the month or the list, and the field stays as it was"
  (open!)
  (test-user:press! "C-g")
  (check-equal? '(() "2027-01-28") (list (month) (date)))
  (test-user:press! "TAB C-g")
  (check-equal? '(#f "9:00" at) (list (listing?) (at) (ui/form:place (here)))))

(test "what is no date or time stays as it was typed"
  (open!)
  (test-user:type! "someday")
  (test-user:press! "TAB")
  (test-user:type! "soon")
  (test-user:press! "TAB")
  (check-equal? '("someday" "soon") (list (ui/form:value (here) 'on) (at))))
