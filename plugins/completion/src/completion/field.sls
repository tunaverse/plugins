#!tuna
(plugin (completion field))
(import (completion) (ui) (ui form) (editing) (buffers) (views) (commands) (keys) (web) (hooks) (options) (tables))

(tables:define-table keymap "Keys in a field of a form that offers a list.")

(buffers:define-kind %input (inline) (isolating) (consent ui/form:one-line?) (keymap keymap) (draw ui/form:draw-input))

;; Maps each type made here to its procedure of sources.
(define %sources (make-weak-eq-hashtable))

;; An entry of completion:find-region, which completion asks again after
;; each command while the list is open.
(define (%region)
  (let* ([view (views:current)] [form (ui/form:in view)] [type (and form (ui/form:type-at form view))] [sources (and type (eq-hashtable-ref %sources type #f))])
    (and sources
         (let-values ([(start end) (ui/form:text-range form (ui/form:field-at form view))])
           (completion:region start end (sources form))))))

(define (%listing?) (and (completion:current-session) #t))

(define (%open!)
  (when (web:current-client)
    (options:with ([completion:point-preselect 'first]) (completion:start-at-point 0))))

(define (%entered form name)
  (hooks:add-local! completion:find-region %region)
  (unless (%listing?) (%open!)))

;; A click takes a row and closes the list, as RET does, and both go on.
(define (%typed form name command)
  (cond
    [(eq? command ui:choose-row) (commands:run ui/form:next-field)]
    [(not (%listing?)) (%open!)]))

(define (%close form name)
  (let ([s (completion:current-session)]) (and s (begin (completion:end! s) #t))))

;; The row selected before the user moves may name another thing than what
;; the field holds, such as a folder like one that is gone.
(define (%leaving form name)
  (let ([s (completion:current-session)])
    (if (and s (completion:moved? s)) (completion:exit) (%close form name))))

(define (type sources selects? settled)
  "Returns a type of field for ui/form:field that offers a list as completion in code does, open while point is in the field. RET and a click take a row, and so does a key that leaves the field where the user has moved to one; any other text stays as typed. SOURCES is a procedure that takes the form and returns completion sources. SELECTS? is whether entering the field selects its text, so that typing replaces it. SETTLED takes the form and the field's name once point is out of it, and returns the text it is to hold or #f; or it is #f."
  (let ([t (ui/form:field-type %input selects? %entered %typed %leaving settled #f %close)])
    (eq-hashtable-set! %sources t sources)
    t))

(commands:define-command (accept)
  "Takes what the list has selected and goes to the next field."
  (completion:exit)
  (commands:run ui/form:next-field))

(commands:define-command (open)
  "Opens the list of the field, or goes to the next field where it has nothing to offer."
  (if (%listing?) (commands:run ui/form:next-field) (%open!)))

(keys:remap! keymap editing:next-line open)
(keys:remap! keymap completion:exit accept)
(keys:remap! keymap completion:complete ui/form:next-field)
(for-each (lambda (command) (tables:set! commands:command-modes command (list ui/form:mode))) (list accept open))
