#!tuna
(plugin dates)
(import (dates words) (dates month) (ui form) (completion) (completion field) (buffers) (views) (layout) (editing) (commands) (keys) (tables)
        (only (datetime) current-instant instant->zoned-date-time local-time-zone zoned-date-time->plain-date zoned-date-time-hour
              zoned-date-time-minute plain-date-add iso8601->plain-date span))

(define (%now) (instant->zoned-date-time (current-instant) (local-time-zone)))

(define (today) "Returns today as a plain date, in the computer's time zone." (zoned-date-time->plain-date (%now)))

;;; A date in a form

(tables:define-table date-keymap "Keys in a field for a date.")
(tables:define-table month-keymap "Clicks on the month under a date.")

(buffers:define-kind %date-input (inline) (isolating) (consent ui/form:one-line?) (keymap date-keymap) (draw ui/form:draw-input))

;; Maps a form to what the month under its date shows: a pair of the
;; field's name and a day of the month turned to, #f for that of the date
;; typed, or closed.
(define %months (make-ephemeron-eq-hashtable))
(define (%turned form name) (let ([m (eq-hashtable-ref %months form #f)]) (and m (eq? name (car m)) (cdr m))))
(define (%turn! form name to) (eq-hashtable-set! %months form (cons name to)))

(define (date-in form name)
  "Returns the plain date typed in the field NAME of FORM, a date-field, or #f."
  (let ([text (ui/form:given form name)]) (and text (dates/words:read-date text (today)))))

(define (%settled-date form name)
  (let ([date (date-in form name)]) (and date (dates/words:write-date date))))

(define (%draw-month form name)
  (let ([turned (%turned form name)] [date (date-in form name)])
    (if (eq? turned 'closed)
        '()
        (dates/month:draw (or turned date (today)) date (today) 1 month-keymap "previous" "today" "next"))))

(define %date-type
  (ui/form:field-type %date-input #t
    (lambda (form name) (%turn! form name #f))
    (lambda (form name command) (%turn! form name #f))
    #f
    %settled-date
    %draw-month
    (lambda (form name) (and (not (eq? 'closed (%turned form name))) (begin (%turn! form name 'closed) #t)))))

(define (date-field name . before)
  "Describes a field for a date in a row of a ui/form, with a month under it to pick from while point is in it; date-in reads it, and dates/words:write-date gives the text to fill it with. BEFORE is a word before it, where a row has several fields."
  (ui/form:field %date-type name "10.5rem" "fri, 12 jan or +3" (and (pair? before) (car before))))

(define (%date-here who)
  (let* ([view (views:current)] [form (ui/form:in view)])
    (unless (and form (eq? %date-type (ui/form:type-at form view))) (error who "Not in a date"))
    (values form (ui/form:field-at form view))))

(define (%take! form name date)
  (ui/form:set-text! form name (dates/words:write-date date))
  (%turn! form name #f))

(define (%move! who distance)
  (let-values ([(form name) (%date-here who)])
    (let ([date (date-in form name)]) (%take! form name (if date (plain-date-add date distance) (today))))))

;; In a date being typed, a letter is what these keys move by, as in any
;; text.
(define (%move-day! who n command)
  (let-values ([(form name) (%date-here who)])
    (if (equal? (%settled-date form name) (ui/form:given form name)) (%move! who (span [days n])) (commands:run command))))

(commands:define-command (next-day) "Goes to the day after the field's date, or a letter on in one being typed." (%move-day! 'dates:next-day 1 editing:forward-char))
(commands:define-command (previous-day) "Goes to the day before the field's date, or a letter back in one being typed." (%move-day! 'dates:previous-day -1 editing:backward-char))
(commands:define-command (next-week) "Goes a week on from the field's date." (%move! 'dates:next-week (span [weeks 1])))
(commands:define-command (previous-week) "Goes a week back from the field's date." (%move! 'dates:previous-week (span [weeks -1])))
(commands:define-command (next-month) "Goes a month on from the field's date." (%move! 'dates:next-month (span [months 1])))
(commands:define-command (previous-month) "Goes a month back from the field's date." (%move! 'dates:previous-month (span [months -1])))
(commands:define-command (this-day) "Puts today in the field."
  (let-values ([(form name) (%date-here 'dates:this-day)]) (%take! form name (today))))

(commands:define-command (choose-day [event (keys:command-event)])
  "Puts the day clicked in the field and goes to the next, or turns the month."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [part (views:posn-part posn)])
    (layout:select! view)
    (views:with-view view
      (let-values ([(form name) (%date-here 'dates:choose-day)])
        (cond
          [(string=? part "today") (commands:run this-day)]
          [(member part '("previous" "next"))
           ;; The date stays: one may turn several months to look for a day.
           (let ([turned (%turned form name)])
             (%turn! form name (plain-date-add (or turned (date-in form name) (today)) (if (string=? part "next") (span [months 1]) (span [months -1])))))]
          [else (%take! form name (iso8601->plain-date part)) (commands:run ui/form:next-field)])))))

;;; A time in a form

(completion:define-category time-category "Times of day, valued by their minutes from the start of the day.")

(define (%next-half-hour) (let ([now (%now)]) (mod (* 30 (+ 1 (div (+ (* 60 (zoned-date-time-hour now)) (zoned-date-time-minute now)) 30))) 1440)))

(define (minute-in form name clock)
  "Returns the time typed in the field NAME of FORM, a time-field, by a CLOCK of 12 or 24 hours, in minutes from the start of the day, or #f."
  (let ([text (ui/form:given form name)]) (and text (dates/words:read-time text clock))))

(define (%time-type clock)
  (completion/field:type
    (lambda (form)
      (list
        (completion:source
          (candidates (lambda (text)
                        (list->vector (map (lambda (t) (cons (dates/words:write-time t clock) t)) (dates/words:times text clock (%next-half-hour))))))
          (category time-category)
          (in-order)
          (own-matching))))
    #t
    (lambda (form name) (let ([t (minute-in form name clock)]) (and t (dates/words:write-time t clock))))))

(define %time-types (list (cons 12 (%time-type 12)) (cons 24 (%time-type 24))))

(define (time-field name clock . before)
  "Describes a field for a time of day in a row of a ui/form, by a CLOCK of 12 or 24 hours, with a list of times to pick from; minute-in reads it, and dates/words:write-time gives the text to fill it with. BEFORE is a word before it, where a row has several fields."
  (unless (memv clock '(12 24)) (assertion-violation 'dates:time-field "not a clock of 12 or 24 hours" clock))
  (ui/form:field (cdr (assv clock %time-types)) name "6rem" (dates/words:write-time 540 clock) (and (pair? before) (car before))))

(for-each (lambda (remap) (keys:remap! date-keymap (car remap) (cdr remap)))
  (list (cons editing:forward-char next-day) (cons editing:backward-char previous-day) (cons editing:next-line next-week) (cons editing:previous-line previous-week)
        (cons views:scroll-up next-month) (cons views:scroll-down previous-month)))
(for-each (lambda (key) (keys:bind! month-keymap key choose-day)) '("<mouse-1>" "<double-mouse-1>"))
(for-each (lambda (key) (keys:bind! month-keymap key keys:ignore))
  '("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" "<drag-mouse-1>"))
(for-each (lambda (command) (tables:set! commands:command-modes command (list ui/form:mode)))
  (list next-day previous-day next-week previous-week next-month previous-month this-day))
(tables:set! commands:command-modes choose-day '())
