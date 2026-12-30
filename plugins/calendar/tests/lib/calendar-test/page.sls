#!tuna
(plugin (calendar-test page))
(import (test-user) (test-runner) (calendar-test events) (calendar screen) (buffers) (document) (views) (layout)
        (only (datetime) current-instant instant->zoned-date-time local-time-zone instant-add span zoned-date-time->plain-date
              plain-date->iso8601 plain-date-add make-plain-date))

(define (wait-until thunk)
  "Waits until THUNK, run once Tuna has settled, is true."
  (test-runner:wait-until (lambda () (test-user:settle) (thunk))))

(define (press! keys) (test-user:press! keys))

(define (type! text) (test-user:type! text))

(define (open!)
  "Runs M-x calendar."
  (press! "M-x")
  (type! "calendar:calendar")
  (press! "RET")
  (wait-until (lambda () (and (calendar/screen:buffer) (equal? "*calendar*" (buffers:name (views:buffer (layout:selected-view))))))))

(define (jump! text)
  "Types TEXT at the j prompt."
  (press! "j")
  (type! text)
  (press! "RET"))

(define (elements class) (test-user:elements (test-user:screen) class))

(define (texts class) (map test-user:element-text (elements class)))

(define (attribute element name) (test-user:element-attribute element name))

(define (element-titled class title)
  "Returns the drawn element of CLASS whose title is TITLE, or #f."
  (find (lambda (e) (equal? title (attribute e "title"))) (elements class)))

(define (events)
  "Returns the titles of the events drawn in the hours, in order."
  (map (lambda (e) (attribute e "title")) (elements "calendar-event")))

(define (title)
  "Returns the title of the calendar's bar."
  (let ([spans (elements "calendar-long")])
    (if (null? spans) "" (test-user:element-text (car spans)))))

(define (%node)
  (let* ([v (layout:selected-view)] [b (views:buffer v)] [token (document:token (buffers:document b) (views:point v))])
    (and (document:node? token) token)))

(define (at-point name)
  "Returns the attribute NAME of the node point is on in the selected view, or #f."
  (let ([node (%node)]) (and node (document:node-attribute node name #f))))

(define (on) (at-point 'name))

(define (said)
  "Returns the message in the echo area."
  (let ([shown (texts "echo-area-message")])
    (if (null? shown) "" (car shown))))

(define (line)
  "Returns what the line floating over the grid says, or \"\"."
  (let ([shown (texts "calendar-notice-said")])
    (if (null? shown) "" (car shown))))

(define (button label)
  "Returns the button of LABEL drawn on the screen."
  (find (lambda (e) (or (equal? label (attribute e "aria-label")) (equal? label (test-user:element-text e))))
    (elements "ui-button")))

(define (click! element)
  "Clicks ELEMENT where the pointer would land: on what lies over a box of the grid, else on ELEMENT."
  (let ([grips (test-user:elements element "calendar-grip")])
    (test-user:click-element! (if (null? grips) element (car grips)))))

(define (now) (instant->zoned-date-time (current-instant) (local-time-zone)))

(define (today) (zoned-date-time->plain-date (now)))

(define (minutes-from-now minutes)
  (instant->zoned-date-time (instant-add (current-instant) (span [minutes minutes])) (local-time-zone)))

(define (days date n) (plain-date-add date (span [days n])))

(define (iso date) (plain-date->iso8601 date))
