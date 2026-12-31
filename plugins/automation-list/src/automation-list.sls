#!tuna
(plugin automation-list)
(import (automations) (automations runs) (automations times) (automations prompt) (automation-list form) (ask)
        (ui) (header-line) (icons) (faces) (layout) (layout-tabs) (options) (buffers) (views) (modes) (commands) (keys) (hooks) (tables) (web) (haml)
        (only (datetime) make-instant instant->zoned-date-time zoned-date-time->plain-date zoned-date-time-hour
          zoned-date-time-minute local-time-zone plain-date-add plain-date=? plain-date-weekday plain-date-month
          plain-date-day span))

(define %self (current-owner))

(tables:define-table keymap "Keys in the list of automations.")

(hooks:define-hook mode-hook "Called in the list of automations as its mode is set.")

(modes:define-major-mode mode
  (parent ui:tree-mode)
  (lighter "Automations")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(define %tree #f)

(define %stale? #t)

;; The day the rows were made: what they call today changes with it.
(define %day #f)

(define (%date seconds)
  (zoned-date-time->plain-date (instant->zoned-date-time (make-instant seconds 0) (local-time-zone))))

(define (%today) (%date (time-second (current-time))))

(define (%clock zoned)
  (format "~d:~2,'0d" (zoned-date-time-hour zoned) (zoned-date-time-minute zoned)))

(define (%shown-time seconds)
  (let* ([zoned (instant->zoned-date-time (make-instant seconds 0) (local-time-zone))]
         [date (zoned-date-time->plain-date zoned)]
         [today (%today)]
         [days-from-today? (lambda (n) (plain-date=? date (plain-date-add today (span [days n]))))])
    (cond
      [(days-from-today? 0) (%clock zoned)]
      [(days-from-today? 1) (string-append "tomorrow " (%clock zoned))]
      [(days-from-today? -1) (string-append "yesterday " (%clock zoned))]
      [(exists days-from-today? '(2 3 4 5 6))
       (string-append (vector-ref '#("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun") (- (plain-date-weekday date) 1)) " " (%clock zoned))]
      [else
       (format "~a ~a ~a"
         (vector-ref '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec") (- (plain-date-month date) 1))
         (plain-date-day date) (%clock zoned))])))

;;; Rows

(define (%status-face status)
  (case status
    [(failed interrupted) (symbol->string faces:error)]
    [(needs-you) (symbol->string faces:warning)]
    [else #f]))

(define (%status-text status)
  (if (eq? status 'needs-you) "needs you" (symbol->string status)))

(define (%last-text run)
  (if run
      (format "~a ~a" (%status-text (automations/runs:run-status run))
        (%shown-time (or (automations/runs:run-ended run) (automations/runs:run-started run))))
      "never run"))

(define (%next-text a)
  (cond
    [(automations:automation-paused? a) "paused"]
    [(automations:automation-next a) => (lambda (next) (string-append "next " (%shown-time next)))]
    [else "done"]))

(define (%when-text a)
  (if (memq (car (automations/times:parse (automations:automation-when a))) '(days every)) (automations:automation-when a) "once"))

(define (%loaded? a) (and (tables:ref automations:actions (car (automations:automation-action a)) #f) #t))

(define (%draw-automation a)
  (let ([run (automations/runs:last-of (automations:automation-id a))])
    (haml
      (:div.automation-list-row
        (:span.automation-list-name (automations:automation-name a))
        (:span.automation-list-when (%when-text a))
        (:span.automation-list-next (%next-text a))
        (:span.automation-list-last ([data-face (and run (%status-face (automations/runs:run-status run)))]) (%last-text run))
        (:span.automation-list-mark ([data-face (symbol->string faces:warning)])
          (if (%loaded? a) (or (automations:action-mark a) "") (automations:describe-action a)))))))

(define (%draw-run run)
  (haml
    (:div.automation-list-run
      (:span.automation-list-started (%shown-time (automations/runs:run-started run)))
      (:span.automation-list-status ([data-face (%status-face (automations/runs:run-status run))])
        (%status-text (automations/runs:run-status run)))
      (:span.automation-list-detail (or (automations/runs:run-detail run) "")))))

;; The tree's text is a line the browser's view scrolls by: drawn in some
;; rows only, it leaves the whole view hidden, so no row draws it.
(define (%draw-row row view text open?)
  (let ([value (ui:tree-row-value row)])
    (list
      (cond
        [(and (fixnum? value) (automations:find-automation value)) => %draw-automation]
        [(automations/runs:run? value) (%draw-run value)]
        [else (haml (:div.automation-list-note value))]))))

(define (%note key text) (ui:tree-leaf key text #f text))

(define (%as-row a)
  (let* ([id (automations:automation-id a)] [runs (automations/runs:of id)])
    (ui:tree-branch (list 'automation id) (automations:automation-name a) #f id
      (cons* (%note (list 'action id) (automations:describe-action a))
        (if (null? runs)
            (list (%note (list 'no-runs id) "Not run yet"))
            (map (lambda (run)
                   (ui:tree-leaf (list 'run (automations/runs:run-id run)) (%status-text (automations/runs:run-status run)) #f run))
              runs))))))

(define (%rows)
  (let ([all (automations:all)])
    (if (null? all)
        (list (%note '(empty) "No automations. a adds one."))
        (map %as-row all))))

(define (%show-rows!)
  (set! %stale? #f)
  (set! %day (%today))
  (ui:set-tree-rows! %tree #f (%rows)))

;; The tree is given its rows, and asks for the top ones only when another
;; plugin refreshes it.
(define (%given-rows row) (if row '() (%rows)))

(define (%buffer)
  (unless (and %tree (buffers:live? %tree))
    (call-as-owner %self
      (lambda ()
        ;; Only an automation's row is revealed, and it has none above.
        (set! %tree (ui:make-tree " *Automations*" %given-rows %draw-row (lambda (key) #f)))
        (modes:set-major-mode mode %tree)
        (buffers:with-buffer %tree
          (options:set-local! layout:view-title "Automations" layout-tabs:icon 'watch)))))
  (%show-rows!)
  %tree)

(define (%go-to-saved! id)
  (let ([view (layout:selected-view)])
    (when (and %tree (eq? %tree (views:buffer view)))
      (%show-rows!)
      (ui:reveal-tree-row! view (list 'automation id)))))

(define (%note-change) (set! %stale? #t))

(define (%keep-up!)
  (when (and %tree (buffers:live? %tree) (pair? (views:showing %tree))
             (or %stale? (not (plain-date=? %day (%today)))))
    (%show-rows!)))

(define (%end-batch ended)
  (guard (c [(cancelled? c) (raise c)] [(not (warning-only? c)) (report c)])
    (call-as-owner %self %keep-up!))
  (ended))

;;; What the commands act on

(define (%row-here who)
  (let ([view (views:current)])
    (or (and view (eq? (views:buffer view) %tree) (ui:tree-row-at view))
        (error who "No automation at point"))))

(define (%automation-of row)
  (and row
       (let ([key (ui:tree-row-key row)] [value (ui:tree-row-value row)])
         (automations:find-automation
           (cond
             [(fixnum? value) value]
             [(automations/runs:run? value) (automations/runs:run-automation value)]
             [(memq (car key) '(action no-runs)) (cadr key)]
             [else #f])))))

(define (%automation-here who) (or (%automation-of (%row-here who)) (error who "No automation at point")))

;;; Commands

(commands:define-command (automations)
  "Shows the automations and selects the list."
  (layout:select! (layout:display-buffer (%buffer))))

(commands:define-command (add)
  "Shows the form of a new automation."
  (automation-list/form:show! #f))

(commands:define-command (edit)
  "Shows the form of the automation at point, to change it."
  (automation-list/form:show! (automations:automation-id (%automation-here 'automation-list:edit))))

(commands:define-command (toggle-pause)
  "Pauses the automation at point, or lets it run again."
  (let* ([a (%automation-here 'automation-list:toggle-pause)] [id (automations:automation-id a)])
    (if (automations:automation-paused? a)
        (automations:resume! id)
        (automations:pause! id))))

(commands:define-command (run-now)
  "Runs the automation at point at once, leaving its next time as it is."
  (automations:run-now! (automations:automation-id (%automation-here 'automation-list:run-now))))

(commands:define-command (delete)
  "Deletes the automation at point and the records of its runs; its chats stay."
  (let ([a (%automation-here 'automation-list:delete)])
    (when (ask:y-or-n? (format "Delete ~a and its runs? " (automations:automation-name a)))
      (automations:remove! (automations:automation-id a)))))

(define (%going? run) (and (memq (automations/runs:run-status run) '(running needs-you)) #t))

;; The run that Stop ends: that at point, or the last that goes of the
;; automation there.
(define (%run-to-stop row)
  (let ([value (and row (ui:tree-row-value row))])
    (cond
      [(automations/runs:run? value) (let ([run (automations/runs:run-of (automations/runs:run-id value))]) (and run (%going? run) run))]
      [(%automation-of row) => (lambda (a) (find %going? (automations/runs:of (automations:automation-id a))))]
      [else #f])))

(commands:define-command (stop)
  "Stops the run at point, or the last run that goes of the automation at point."
  (let ([run (%run-to-stop (%row-here 'automation-list:stop))])
    (unless run
      (error 'automation-list:stop "It does not run"))
    (automations:stop-run! (automations/runs:run-id run))))

(define (%run-to-open row)
  (let ([value (and row (ui:tree-row-value row))])
    (cond
      [(automations/runs:run? value) value]
      [(%automation-of row) => (lambda (a) (automations/runs:last-of (automations:automation-id a)))]
      [else #f])))

(commands:define-command (open-chat)
  "Shows the chat of the run at point, or of the last run of the automation at point."
  (let ([run (%run-to-open (%row-here 'automation-list:open-chat))])
    (unless run
      (error 'automation-list:open-chat "It has not run yet"))
    (unless (automations/prompt:show-chat! (automations/runs:run-data run))
      (error 'automation-list:open-chat "This run made no chat"))))

;;; Buttons

(tables:define-table button-keymap "Clicks on the buttons above the list.")

(define (%button command icon label key can?)
  (haml (:button.ui-button.automation-list-button ([type "button"] [tabindex "-1"] [aria-disabled (and (not can?) "true")]
                                                  [data-tuna-at (and can? (views:keymap-mark button-keymap (symbol->string (commands:command-name command))))])
          (icons:icon icon "") label (:kbd.automation-list-key key))))

(ui:define-segment buttons
  (show (lambda (view)
          (and (eq? (views:buffer view) %tree)
               (let* ([row (ui:tree-row-at view)] [a (%automation-of row)] [here? (and a #t)] [last (%run-to-open row)])
                 (haml (:span.automation-list-buttons
                         (%button add 'add "New" "a" #t)
                         (when (pair? (automations:all))
                           (list
                             (%button edit 'edit "Edit" "e" here?)
                             (%button run-now 'play "Run now" "r" here?)
                             (if (and a (automations:automation-paused? a)) (%button toggle-pause 'debug-continue "Resume" "P" #t) (%button toggle-pause 'debug-pause "Pause" "P" here?))
                             (%button stop 'debug-stop "Stop" "k" (and (%run-to-stop row) #t))
                             (%button open-chat 'comment "Open chat" "RET" (and last (automations/runs:run-data last) #t))
                             (%button delete 'trash "Delete" "d" here?))))))))))

(commands:define-command (press [event (keys:command-event)])
  "Runs the command of the button clicked, in the list it is above."
  ;; What is above a view is drawn in the layout's.
  (let* ([posn (keys:event-start event)] [view (layout:part-view (views:posn-node posn))])
    (layout:select! view)
    (views:with-view view (commands:run (commands:command-named (string->symbol (views:posn-part posn)))))))

(for-each (lambda (key) (keys:bind! button-keymap key press)) '("<mouse-1>" "<double-mouse-1>"))
(for-each (lambda (key) (keys:bind! button-keymap key keys:ignore)) '("<down-mouse-1>" "<double-down-mouse-1>" "<triple-down-mouse-1>" "<drag-mouse-1>"))

(tables:set! header-line:segments buttons (header-line:staying 10 0))

(for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
  (list (cons "a" add) (cons "e" edit) (cons "P" toggle-pause) (cons "r" run-now) (cons "k" stop) (cons "d" delete) (cons "RET" open-chat)))

(tables:set! commands:command-modes automations #t)
(tables:set! commands:command-modes press '())

(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list add edit toggle-pause run-now stop delete open-chat))

(tables:set! web:stylesheets 'automation-list "automation-list/automation-list.css")

(hooks:add! automations:changed %note-change)
(hooks:add! automation-list/form:saved %go-to-saved!)
(advice-add! batch-ended %end-batch)

;; A view that showed the list as Tuna stopped waits for its buffer, and
;; stays empty until it is made.
(%buffer)
