#!tuna
(plugin (database look))
(import (ui) (files) (icons) (views) (layout) (keys) (commands) (header-line) (web) (haml) (hooks) (tables) (timers) (document)
        (database shown) (database driver) (database session) (database definitions) (database connections))

(define %self (current-owner))

;;; Buttons, each of which runs a command in the view it stands in or over

(tables:define-table press-keymap "Clicks on a button of a database's buffer, which runs its command.")

(define (clicked-view posn)
  (let ([view (views:posn-view posn)])
    (if (and view (eq? layout:buffer (views:buffer view))) (layout:part-view (views:posn-node posn)) view)))

;; A popup over a view has no place in the layout, and takes no selection.
(define (turn-to! posn)
  (let* ([view (clicked-view posn)] [node (layout:view-node view)])
    (when (and node (not (layout:locked? node))) (layout:select! view))
    (when (and (eq? view (views:posn-view posn)) (views:posn-point posn))
      (views:set-point! view (views:posn-point posn)))
    view))

(commands:define-command (press [event (keys:command-event)])
  "Runs the command of the button clicked, in the button's view."
  (let* ([posn (keys:event-start event)] [command (commands:command-named (string->symbol (views:posn-part posn)))])
    (views:with-view (turn-to! posn) (commands:run command))))

(define (ignore-presses! keymap)
  (for-each (lambda (key) (keys:bind! keymap key keys:ignore)) '("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" "<drag-mouse-1>")))

(define (press-mark command) (views:keymap-mark press-keymap (symbol->string (commands:command-name command))))

(define button
  (case-lambda
    [(command label key title) (button command label key title #f)]
    [(command label key title class)
     (haml (:button.ui-button ([class class] [type "button"] [tabindex "-1"] [data-tuna-at (press-mark command)] [title title])
             label (when key (:kbd.database-key key))))]))

(define (icon-button command icon title key)
  (haml (:button.ui-action ([type "button"] [tabindex "-1"] [aria-label title] [title (if key (string-append title "  " key) title)]
                            [data-tuna-at (press-mark command)])
          (icons:icon icon title))))

(define (text-button command content title)
  (haml (:button.database-count ([type "button"] [tabindex "-1"] [title title] [data-tuna-at (press-mark command)]) content)))

(define word
  (case-lambda
    [(text) (word text #f)]
    [(text class) (haml (:span.database-word ([class class]) text))]))

;;; A connection

(define (environment-name d) (let ([e (database/definitions:environment d)]) (and e (symbol->string e))))

(define (host-text d)
  (if (eq? 'sqlite (database/definitions:kind d))
      (files:abbreviated-path (path-parent (database/definitions:setting d "path")))
      (database/definitions:server-text d)))

(define (writes-on? d name)
  (and d (eq? 'production (database/definitions:environment d))
       (exists (lambda (c) (and (string=? name (database/connections:name c)) (not (database/connections:read-only? c)))) (database/connections:all))))

;; A mark of colour, a word and, on production, a lock: never colour
;; alone. name is the connection's where the mark is to say whether it may
;; write, else #f.
(define (environment-tag d name)
  (let ([environment (environment-name d)] [live? (eq? 'production (database/definitions:environment d))] [writes? (and name (writes-on? d name))])
    (if (not environment)
        '()
        (haml (:span.database-environment ([data-environment environment] [data-writes (and writes? "on")] [title (cond [writes? "Statements and changes may write to it"] [live? "Opened read-only"] [else "Environment"])])
                (when live? (if writes? (icons:icon 'unlock "unlocked") (icons:icon 'lock "locked")))
                environment (when (and live? name) (if writes? ", writes on" ", read-only")))))))

(define (connection-mark command d name)
  (haml (:span.database-connection
          (:button ([type "button"] [tabindex "-1"] [title (string-append (host-text d) ". Connection menu  @")] [data-tuna-at (press-mark command)]) name)
          (environment-tag d name))))

;;; Lines over a view

(define bar-line 0)
(define strip-line 1/4)
(define terms-line 1/2)
(define notices-line 5/8)
(define head-line 3/4)

;; name is the connection's, or #f where the bar is about none.
(define (bar d name . contents)
  (haml (:span.database-bar ([data-environment (and d (environment-name d))] [data-writes (and name (writes-on? d name) "on")]) contents)))

(define (title text) (haml (:span.database-title ([title text]) text)))
(define (about . contents) (haml (:span.database-about (:span contents))))
(define (bar-end . contents) (haml (:span.database-end contents)))
(define (actions . contents) (haml (:span.ui-actions contents)))

(define strip
  (case-lambda
    [(first state . rest) (haml (:span.database-strip ([data-state (and state (symbol->string state))]) (:b first) rest))]))

(define (notice first state . rest)
  (haml (:div.database-notice ([data-state (and state (symbol->string state))]) (:p first) rest)))

(define (paragraph . contents) (haml (:p contents)))
(define (buttons . contents) (haml (:div.database-buttons contents)))

;;; Time

(define (clock-text t)
  (let ([d (time-utc->date t)]) (format "~2,'0d:~2,'0d" (date-hour d) (date-minute d))))

(define (seconds-since t)
  (let ([d (time-difference (current-time 'time-utc) t)]) (+ (time-second d) (/ (time-nanosecond d) 1e9))))

(define (milliseconds-text seconds)
  (cond [(< seconds 1) (format "~a ms" (exact (round (* 1000 seconds))))] [(< seconds 60) (format "~,1f s" (inexact seconds))]
        [else (format "~a min ~a s" (exact (floor (/ seconds 60))) (exact (floor (- seconds (* 60 (floor (/ seconds 60)))))))]))

(define (clock-seconds t)
  (let ([d (time-utc->date t)]) (format "~2,'0d:~2,'0d:~2,'0d" (date-hour d) (date-minute d) (date-second d))))

;; A wait shows once it is long enough to be read, and its seconds are
;; counted while it lasts: each firing ends a batch, which draws.
(define %patience 0.4)

(define (waiting-long? since) (>= (seconds-since since) %patience))

(define %waits '())
(define %ticker #f)

(define (tick-while! waiting?)
  (set! %waits (cons waiting? %waits))
  (unless %ticker
    (set! %ticker (call-as-owner %self (lambda () (timers:run-after %patience %tick! 1))))))

(define (%tick!)
  (set! %waits (filter (lambda (waiting?) (waiting?)) %waits))
  (when (null? %waits)
    (timers:cancel! %ticker)
    (set! %ticker #f)))

;;; Failures

(define (failure-text x) (if (failure? x) (failure-message x) (condition-text x)))

(define (failure-lines x)
  (if (failure? x)
      (filter values
        (list (failure-detail x) (and (failure-hint x) (string-append "Hint: " (failure-hint x)))
              (and (failure-code x) (string? (failure-code x)) (string-append "SQLSTATE " (failure-code x)))))
      '()))

(define (lost-session c)
  (find (lambda (s) (eq? 'lost (database/session:state s))) (list (database/connections:rows c) (database/connections:lookups c))))

(keys:bind! press-keymap "<mouse-1>" press)
(keys:bind! press-keymap "<double-mouse-1>" press)
(ignore-presses! press-keymap)
(tables:set! web:stylesheets 'database "database.css")
