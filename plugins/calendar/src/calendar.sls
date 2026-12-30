#!tuna
(plugin calendar)
(import (calendar screen) (calendar store) (calendar grid) (calendar page) (calendar form) (calendar moving) (calendar words)
        (calendar event) (calendar text) (calendar confirm) (calendar setup) (calendar panel) (calendar sync) (browse-url) (plugins)
        (commands) (completion) (editing) (keys) (buffers) (views) (document) (layout) (ui) (status-line) (minibuffer) (ask) (isearch) (search) (web) (haml)
        (hooks) (tables))

(define %self (current-owner))

(define (%view)
  (let ([v (views:command-view 'calendar)])
    (unless (eq? (views:buffer v) (calendar/screen:buffer)) (errorf 'calendar "Not a calendar"))
    v))

(define (%page? v) (eq? (views:buffer v) (calendar/page:buffer)))

(define (%nothing-yet?)
  (and (null? (calendar/store:synced-accounts))
       (let ([counts (calendar/store:resource-counts)])
         (not (exists (lambda (c) (> (hashtable-ref counts (calendar/store:calendar-id c) 0) 0)) (calendar/store:calendars))))))

(commands:define-command (calendar)
  "Shows the calendar, at today, in the view last used; with no account and no event, the accounts."
  (calendar/store:open!)
  (if (%nothing-yet?)
      (calendar/setup:show!)
      (calendar/screen:show!)))

(commands:define-command (accounts)
  "Shows the accounts the calendars come from."
  (calendar/setup:show!))

(commands:define-command (show-calendars)
  "Shows the panel of calendars and the small month."
  (calendar/panel:show!))

(commands:define-command (sync)
  "Syncs every account with its server."
  (calendar/store:open!)
  (if (null? (calendar/store:synced-accounts))
      (ask:message "No account to sync with yet")
      (calendar/sync:run-now!)))

(commands:define-command (add-account)
  "Adds an account, asking which kind."
  (calendar/setup:add!))

(commands:define-command (add-icloud)
  "Adds an iCloud account."
  (calendar/setup:add-icloud!))

(commands:define-command (add-caldav)
  "Adds an account on any CalDAV server."
  (calendar/setup:add-caldav!))

(define (%accounts-view)
  (let ([v (views:command-view 'calendar:remove-account)])
    (unless (eq? (views:buffer v) (calendar/setup:buffer)) (errorf 'calendar "Not the accounts"))
    v))

(define (%account-here)
  (or (calendar/setup:account-here (%accounts-view)) (errorf 'calendar "No account here")))

(commands:define-command (remove-account)
  "Removes the account at point, its events and password, from this computer."
  (calendar/setup:remove! (%account-here)))

(commands:define-command (toggle-two-way)
  "Turns the account at point two-way, so that changes made here are sent to its server, or back to read-only."
  (calendar/setup:toggle-two-way! (%account-here)))

(commands:define-command (password)
  "Tries the account being added again, or asks the password of the one at point."
  (cond
    [(calendar/setup:busy?) (calendar/setup:try-again!)]
    [else (calendar/setup:sign-in! (%account-here))]))

(commands:define-command (%cancel-account)
  "Throws away the account being added."
  (if (calendar/setup:busy?)
      (calendar/setup:cancel!)
      (commands:run keys:keyboard-quit)))

(commands:define-command (%account-enter)
  "Adds the chosen calendars, or asks a refused password again."
  (let ([v (%accounts-view)])
    (cond
      [(calendar/setup:choosing?) (calendar/setup:finish!)]
      [(calendar/setup:account-here v)
       => (lambda (account)
            (let ([id (calendar/store:account-id account)])
              (if (or (eq? 'sign-in (calendar/sync:state id)) (calendar/sync:wanted-host id))
                  (calendar/setup:sign-in! account)
                  (calendar/screen:show!))))])))

(commands:define-command (%account-toggle)
  "Shows or hides the calendar at point of the account being added."
  (let ([url (calendar/setup:url-at (%accounts-view))])
    (if url
        (calendar/setup:toggle! url)
        (commands:run views:scroll-up))))

(commands:define-command (%apple-page [client (web:current-client)])
  "Opens Apple's page for app passwords."
  (commands:run browse-url:open (calendar/setup:apple-page) client))

(commands:define-command (change-server)
  "Asks another address for the server of the account that could not be added."
  (calendar/setup:change-server!))

(define (%account-part part)
  (case (string->symbol part)
    [(close) (commands:run layout:quit-view)]
    [(icloud) (commands:run add-icloud)]
    [(caldav) (commands:run add-caldav)]
    [(sync) (commands:run sync)]
    [(password) (commands:run password)]
    [(remove) (commands:run remove-account)]
    [(two-way) (commands:run toggle-two-way)]
    [(done) (calendar/setup:finish!)]
    [(toggle) (commands:run %account-toggle)]
    [(cancel) (calendar/setup:cancel!)]
    [(again) (calendar/setup:try-again!)]
    [(url) (commands:run change-server)]
    [(apple) (commands:run %apple-page)]
    [(local) (commands:run move-local-events)]))

(commands:define-command (move-local-events)
  "Asks where the events of the calendar on this computer go, or whether to delete them."
  (calendar/store:open!)
  (calendar/confirm:local-events!)
  (calendar/setup:refresh!)
  (calendar/panel:refresh!))

(commands:define-command (%account-button [event (keys:command-event)])
  "Does what a button of the accounts says."
  (let* ([clicked? (keys:event? event)]
         [v (if clicked? (views:posn-view (keys:event-start event)) (views:command-view 'calendar:%account-button))]
         [node (if clicked?
                   (views:posn-node (keys:event-start event))
                   (document:token (buffers:document (views:buffer v)) (views:point v)))]
         [part (and (document:node? node) (document:node-attribute node 'part #f))])
    (when part
      (layout:select! v)
      ;; Toggle acts on the calendar point is on, which a move to the button would lose.
      (when (and clicked? (not (equal? part "toggle"))) (views:set-point! v (document:node-start node)))
      (views:with-view v (%account-part part)))))

(commands:define-command (%account-pick [event (keys:command-event)])
  "Shows or hides the calendar clicked."
  (let ([node (and (keys:event? event) (views:posn-node (keys:event-start event)))])
    (when (document:node? node)
      (calendar/setup:toggle! (document:node-attribute node 'url "")))))

(define (%panel-view)
  (let ([v (views:command-view 'calendar:%panel)])
    (unless (eq? (views:buffer v) (calendar/panel:buffer)) (errorf 'calendar "Not the panel of calendars"))
    v))

;; The panel stands in a sidebar or beside the calendar, so a day's jump goes
;; to a view of the calendar, or takes this one.
(define (%jump! date)
  (let* ([b (calendar/screen:buffer)]
         [shown (and b (layout:reuse-view b))])
    (if shown
        (layout:select! shown)
        (calendar/screen:show!))
    (calendar/screen:go! (layout:selected-view) date)))

(commands:define-command (%next-row [n (commands:prefix-number)])
  "Moves to the next calendar or button."
  (let ([v (views:command-view 'calendar:%next-row)])
    (if (eq? (views:buffer v) (calendar/setup:buffer)) (calendar/setup:step! v n) (calendar/panel:step! v n))))

(commands:define-command (%previous-row [n (commands:prefix-number)])
  "Moves to the calendar or button before."
  (let ([v (views:command-view 'calendar:%previous-row)])
    (if (eq? (views:buffer v) (calendar/setup:buffer)) (calendar/setup:step! v (- n)) (calendar/panel:step! v (- n)))))

(define (%panel-act! what value color)
  (case what
    [(day) (%jump! value)]
    [(calendar) (calendar/panel:toggle! value)]
    [(color) (calendar/panel:color! value color)]
    [(button)
     (case value
       [(mini-previous) (calendar/panel:step-month! -1)]
       [(mini-next) (calendar/panel:step-month! 1)]
       [(sync) (commands:run sync)]
       [(add) (commands:run accounts) (commands:run add-account)]
       [(local) (commands:run move-local-events)])]
    [else (void)]))

(commands:define-command (%panel-enter)
  "Does what point is on in the panel of calendars."
  (call-with-values (lambda () (calendar/panel:part-at (%panel-view))) %panel-act!))

(commands:define-command (%panel-toggle)
  "Hides the calendar at point, or shows it."
  (let-values ([(what id color) (calendar/panel:part-at (%panel-view))])
    (if (eq? what 'calendar)
        (calendar/panel:toggle! id)
        (commands:run views:scroll-up))))

(commands:define-command (%panel-click [event (keys:command-event)])
  "Does what was clicked in the panel of calendars."
  (let ([v (and (keys:event? event) (views:posn-view (keys:event-start event)))]
        [node (and (keys:event? event) (views:posn-node (keys:event-start event)))])
    (when (and v (document:node? node))
      (layout:select! v)
      (views:set-point! v (document:node-start node))
      ;; Point set before an arrow that follows text settles in the text, so
      ;; point does not say what was clicked.
      (views:with-view v (call-with-values (lambda () (calendar/panel:part-of node)) %panel-act!)))))

(define (%calendar-at-point)
  (let-values ([(what id color) (calendar/panel:part-at (%panel-view))])
    (unless (memq what '(calendar color)) (errorf 'calendar "No calendar here"))
    id))

(commands:define-command (only-this-calendar)
  "Shows the calendar at point alone, or all of them again."
  (calendar/panel:only! (%calendar-at-point)))

(commands:define-command (color-calendar)
  "Offers colours for the calendar at point."
  (calendar/panel:pick! (%calendar-at-point)))

(commands:define-command (%quit-panel)
  "Puts away the colours offered, or else quits."
  (if (calendar/panel:picking?)
      (calendar/panel:pick! #f)
      (commands:run keys:keyboard-quit)))

(commands:define-command (day)
  "Shows one day, the date at point."
  (calendar/screen:set-view! (%view) 'day))

(commands:define-command (week)
  "Shows the week of the date at point."
  (calendar/screen:set-view! (%view) 'week))

(define (%step! n)
  (let ([v (%view)])
    (calendar/screen:dismiss-news!)
    (calendar/screen:step-period! v n (calendar/screen:narrow? v (web:current-client)))))

(commands:define-command (next-period [n (commands:prefix-number)])
  "Turns forward a day or a week, three days in a narrow week."
  (%step! n))

(commands:define-command (previous-period [n (commands:prefix-number)])
  "Turns back a day or a week, three days in a narrow week."
  (%step! (- n)))

(commands:define-command (today)
  "Shows today."
  (calendar/screen:dismiss-news!)
  (calendar/screen:go! (%view) (calendar/screen:today)))

(define (%date-read text)
  (let ([date (calendar/words:read-date text (calendar/screen:today))])
    (if date (values #t date) (values #f (string-append "Not a date: " text)))))

(commands:define-command (go-to-date [date (minibuffer:read-parsed "Go to date: " %date-read)])
  "Shows the date typed, such as 12 jan, fri, next month or +3w."
  (calendar/screen:dismiss-news!)
  (calendar/screen:go! (%view) date))

(commands:define-command (next-day [n (commands:prefix-number)])
  "Moves to the same time on the next day."
  (calendar/screen:step-day! (%view) n))

(commands:define-command (previous-day [n (commands:prefix-number)])
  "Moves to the same time on the day before."
  (calendar/screen:step-day! (%view) (- n)))

(define (%step-events! n message-text)
  (let ([v (%view)])
    (let loop ([left (abs n)])
      (when (> left 0)
        (if (calendar/screen:step-event! v (if (< n 0) -1 1))
            (loop (- left 1))
            (ask:message message-text))))))

(commands:define-command (next-event [n (commands:prefix-number)])
  "Moves to the next event in time."
  (%step-events! n "No later event"))

(commands:define-command (previous-event [n (commands:prefix-number)])
  "Moves to the event before."
  (%step-events! (- n) "No earlier event"))

(commands:define-command (next-in-day [n (commands:prefix-number)])
  "Moves to the next event of the day."
  (calendar/screen:step-in-day! (%view) n))

(commands:define-command (previous-in-day [n (commands:prefix-number)])
  "Moves to the event before in the day."
  (calendar/screen:step-in-day! (%view) (- n)))

;; A page stands beside the calendar, and in a narrow view in its place.
(define (%show-page! v ref date select?)
  (let ([b (calendar/page:show! ref date)])
    (cond
      [(not b) (ask:message "This event is no longer here")]
      [else
       (let* ([narrow? (calendar/screen:narrow? v (web:current-client))]
              [page (layout:display-buffer b (if narrow? layout:display-in-selected-view layout:display-in-other-view))])
         (calendar/page:place-point! page)
         (when (or select? narrow?) (layout:select! page)))])))

(define (%open! select?)
  (let ([v (%view)])
    (let-values ([(ref date) (calendar/screen:event-at v)])
      (if ref
          (%show-page! v ref date select?)
          (ask:message "No event here")))))

(commands:define-command (open)
  "Shows the event at point on its page, in the other view."
  (%open! #f))

(commands:define-command (open-other)
  "Shows the event at point on its page, and selects it."
  (%open! #t))

;; The bar is drawn beside the view, so a click on it arrives in the layout's
;; own buffer.
(define (%clicked-view event)
  (let* ([posn (keys:event-start event)] [node (views:posn-node posn)] [v (views:posn-view posn)])
    (if (and node v (eq? (views:buffer v) layout:buffer)) (layout:part-view node) v)))

(commands:define-command (new [prefix (commands:prefix-argument)])
  "Makes an event on the date at point from one typed line, or with a prefix argument in the form."
  (let* ([v (%view)] [date (calendar/screen:date v)])
    (if prefix
        (calendar/form:new! date date #f #f)
        (calendar/moving:make! v date date #f #f))))

(define (%ref-here)
  "Returns the ref of the event the page shows, or point is on in the calendar, or #f."
  (let ([v (views:command-view 'calendar:%ref-here)])
    (if (%page? v)
        (let-values ([(ref date) (calendar/page:shown)]) ref)
        (let-values ([(ref date) (calendar/screen:event-at (%view))]) ref))))

(define (%on-event proc)
  (let ([ref (%ref-here)])
    (if ref
        (proc ref)
        (ask:message "No event here"))))

(commands:define-command (edit)
  "Opens the form of the event at point, or the one the page shows."
  (%on-event calendar/form:edit!))

(commands:define-command (duplicate)
  "Opens the form of a copy of the event at point, or the one the page shows."
  (%on-event calendar/form:duplicate!))

(commands:define-command (move-to)
  "Asks a date, a time or both, and moves the event at point, or the one the page shows, there."
  (%on-event calendar/form:move-to!))

(commands:define-command (save)
  "Saves the form of an event."
  (calendar/form:save!))

(commands:define-command (discard)
  "Throws away the form of an event."
  (calendar/form:discard!))

(commands:define-command (%line-as-form)
  "Opens the form with what the line of a new event says."
  (calendar/form:as-form!))

(commands:define-command (%form-button [event (keys:command-event)])
  "Does what a button of the form says."
  (let* ([posn (keys:event-start event)] [v (views:posn-view posn)] [part (views:posn-part posn)])
    (when (and v part)
      (layout:select! v)
      (views:with-view v
        (case (string->symbol part)
          [(save) (commands:run save)]
          [(discard) (commands:run discard)])))))

(commands:define-command (%form-kill-line)
  "Kills the rest of the line, which at a field's end would take the next field's name."
  (unless (calendar/form:field-end?)
    (commands:run editing:kill-line)))

(commands:define-command (%form-return)
  "Goes to the next field's line, and in the notes starts a line."
  (calendar/form:return!))

(commands:define-command (%form-q)
  "Types q where the form takes text; elsewhere leaves the form, which is kept until saved or thrown away."
  (guard (c [(buffers:refused? c) (commands:run layout:quit-view)])
    (commands:run editing:self-insert)))

(commands:define-command (%press [event (keys:command-event)])
  "Takes hold of the event or the empty time under the pointer."
  (calendar/moving:press! (keys:event-start event)))

(commands:define-command (%drag [event (keys:command-event)])
  "Draws where what is held would go."
  (calendar/moving:motion! (keys:event-start event)))

(commands:define-command (%release [event (keys:command-event)])
  "Keeps what was dragged where it was let go."
  (calendar/moving:release! (keys:event-end event)))

(commands:define-command (%click)
  "Shows the clicked event on its page, or moves point to the clicked time."
  (let-values ([(what ref date minute v) (calendar/moving:click!)])
    (when what
      (views:with-view v
        (case what
          [(open)
           (calendar/screen:point-on! v ref date)
           (%open! #f)]
          [(hidden) (calendar/screen:point-on! v ref date)]
          [(day) (calendar/screen:go-to! v date (or minute 0))])))))

(commands:define-command (%new-at [event (keys:command-event)])
  "Makes an event at the clicked time from one typed line."
  (calendar/moving:make-at! (keys:event-start event)))

(commands:define-command (%cancel-move)
  "Puts back what is being dragged or moved."
  (calendar/moving:cancel!))

(commands:define-command (%finish-move)
  "Saves where the event being moved by key stands."
  (calendar/moving:finish!))

(define (%nudge! kind n) (calendar/moving:nudge! (%view) kind n))

(commands:define-command (move-earlier [n (commands:prefix-number)])
  "Moves the event at point a quarter hour earlier."
  (%nudge! 'minutes (- n)))

(commands:define-command (move-later [n (commands:prefix-number)])
  "Moves the event at point a quarter hour later."
  (%nudge! 'minutes n))

(commands:define-command (move-back [n (commands:prefix-number)])
  "Moves the event at point to the day before."
  (%nudge! 'days (- n)))

(commands:define-command (move-on [n (commands:prefix-number)])
  "Moves the event at point to the next day."
  (%nudge! 'days n))

(commands:define-command (end-earlier [n (commands:prefix-number)])
  "Ends the event at point a quarter hour earlier."
  (%nudge! 'end (- n)))

(commands:define-command (end-later [n (commands:prefix-number)])
  "Ends the event at point a quarter hour later."
  (%nudge! 'end n))

(define (%delete! ref)
  "Deletes the event of REF and returns what was done, or says why not and returns #f."
  (let* ([id (car ref)] [data (calendar/store:data id)])
    (unless data (errorf 'calendar "This event is no longer here"))
    (let ([calendar (calendar/store:calendar-of id)])
      (cond
        [(not (calendar/store:calendar-writable? calendar))
         (ask:message (calendar/store:read-only-text calendar))
         #f]
        [else
         (let ([title (calendar/event:summary (calendar/event:parse data))])
           (and (calendar/confirm:delete! ref data) (string-append "Deleted " title ".")))]))))

(commands:define-command (delete)
  "Deletes the event at point, or the one the page shows."
  (let ([v (views:command-view 'calendar:delete)])
    (cond
      [(%page? v)
       (let-values ([(ref date) (calendar/page:shown)])
         (let ([said (%delete! ref)])
           (when said
             (layout:quit-view)
             (calendar/screen:tell! said))))]
      [else
       (let-values ([(ref date) (calendar/screen:event-at (%view))])
         (if ref
             (let ([said (%delete! ref)]) (when said (calendar/screen:tell! said)))
             (ask:message "No event here")))])))

(define (%undo!)
  "Takes back the last change, asking first what its guests or a change since call for, and returns what calendar/store:undo! does, or three #f when it was not done."
  (let-values ([(kind calendar data) (calendar/store:undo-next)])
    (if (and kind (not (calendar/confirm:guests? "Undo?" data calendar)))
        (values #f #f #f)
        (guard (c [(calendar/store:changed-since? c)
                   (if (calendar/confirm:changed-since? (calendar/store:changed-title c))
                       (calendar/store:undo-anyway!)
                       (values #f #f #f))])
          (calendar/store:undo!)))))

(commands:define-command (undo)
  "Takes back the last change to the calendar, and goes to it."
  ;; From an event's page, a calendar beside it shows where the change was.
  (let ([v (if (%page? (views:command-view 'calendar:undo))
               (let ([b (calendar/screen:buffer)]) (and b (layout:reuse-view b)))
               (%view))])
    (let-values ([(next calendar data) (calendar/store:undo-next)])
      (if (not next)
          (ask:message "Nothing to undo")
          (let-values ([(kind id data) (%undo!)])
            (when kind
              (let* ([calendars (calendar/event:parse data)]
                     [date (calendar/event:first-date calendars (calendar/store:shown-zone))]
                     [title (calendar/event:summary calendars)])
                (calendar/screen:say! #f)
                (when (and v date) (calendar/screen:point-on! v (cons id "") date))
                (ask:message (case kind
                               [(add) (string-append "Removed " title)]
                               [(delete) (string-append "Brought back " title)]
                               [else (string-append "Changed " title " back")])))))))))

(define (%page-event)
  "Returns the number and title of the event of the page the command is in, and what each side has of it."
  (let ([v (views:command-view 'calendar:%page-event)])
    (unless (%page? v) (errorf 'calendar "Not the page of an event"))
    (let-values ([(ref date) (calendar/page:shown)])
      (let ([versions (calendar/store:versions (car ref))])
        (unless versions (errorf 'calendar "This event is no longer here"))
        (values (car ref)
          (calendar/event:summary (calendar/event:parse (or (calendar/store:versions-data versions)
                                                            (calendar/store:versions-server versions)
                                                            (calendar/store:versions-base versions))))
          versions)))))

(define (%answer-only problem)
  (let-values ([(id title versions) (%page-event)])
    (unless (eq? problem (calendar/store:versions-problem versions)) (errorf 'calendar "Nothing to answer here"))
    (values id title versions)))

;; Keeping what is here makes the server act on it again, which guests learn
;; of.
(define (%guests-agree? question versions)
  (let ([data (or (calendar/store:versions-data versions) (calendar/store:versions-server versions)
                  (calendar/store:versions-base versions))])
    (calendar/confirm:guests? question data (calendar/store:versions-calendar versions))))

;; The line offers Undo only where undo would take this answer back, and not
;; some change before it.
(define (%tell-answer! undoable? text)
  (if undoable? (calendar/screen:tell! text) (calendar/screen:tell-final! text)))

(commands:define-command (put-back)
  "Puts the refused change of the page back as the server has it."
  (let-values ([(id title versions) (%answer-only 'refused)])
    (%tell-answer! (calendar/store:put-back! id) (string-append "Put " title " back."))))

(commands:define-command (try-sending-again)
  "Sends the refused change of the page again."
  (let-values ([(id title versions) (%answer-only 'refused)])
    (calendar/store:send-again! id)
    (calendar/screen:tell-final! (string-append "Sending " title " again."))))

(commands:define-command (keep-mine)
  "Keeps what is here for the fields both changed."
  (let-values ([(id title versions) (%answer-only 'conflict)])
    (when (%guests-agree? "Change?" versions)
      (%tell-answer! (calendar/store:keep-mine! id) (string-append "Kept yours of " title ".")))))

;; A series split here and not yet sent is made whole by taking the server's,
;; which the question of the two sides does not say.
(define (%later-half-agreed? id)
  (let ([data (calendar/store:later-half id)])
    (or (not data)
        (let ([later (calendar/event:parse data)])
          (ask:y-or-n?
            (format "Taking the server's deletes the series ~a from ~a, changed here. Take it? "
              (calendar/event:summary later)
              (calendar/text:day (calendar/event:first-date later (calendar/store:shown-zone)))))))))

(commands:define-command (take-servers)
  "Takes the server's for the fields both changed."
  (let-values ([(id title versions) (%answer-only 'conflict)])
    (when (%later-half-agreed? id)
      (%tell-answer! (calendar/store:keep-theirs! id) (string-append "Took the server's " title ".")))))

(define (%others versions)
  (let ([data (or (calendar/store:versions-data versions) (calendar/store:versions-server versions))]
        [account (calendar/store:account (calendar/store:calendar-account (calendar/store:versions-calendar versions)))])
    (if (and data account)
        (calendar/event:guests (calendar/event:parse data) (calendar/store:account-addresses account))
        '())))

(define (%left-out guests)
  (if (null? guests)
      ""
      (fold-left (lambda (text guest) (string-append text ", " guest)) (string-append " Left out of the copy: " (car guests))
        (cdr guests))))

(commands:define-command (keep-both)
  "Keeps both changes as two events, the second with nobody invited."
  (let-values ([(id title versions) (%answer-only 'conflict)])
    (let ([guests (%others versions)])
      (calendar/store:keep-both! id)
      (calendar/screen:tell-final! (string-append "Kept both of " title "." (%left-out guests))))))

(commands:define-command (copy-to-calendar)
  "Keeps the change of the page as an event of another calendar, with nobody invited."
  (let-values ([(id title versions) (%page-event)])
    (let-values ([(ref date) (calendar/page:shown)])
      (let ([targets (calendar/page:copy-targets ref)])
        (unless (memq (calendar/store:versions-problem versions) '(refused gone-there))
          (errorf 'calendar "Nothing to answer here"))
        (when (null? targets) (errorf 'calendar "There is no other calendar to copy it to"))
        (let ([target (if (null? (cdr targets))
                          (car targets)
                          (ask:multiple-choice "Copy to: "
                            (append (map (lambda (c i)
                                           (ask:option (string (integer->char (+ 49 i))) (calendar/store:calendar-name c) c))
                                      (list-head targets (min 9 (length targets))) (iota (min 9 (length targets))))
                              (list (ask:option "q" "quit" #f)))))]
              [guests (%others versions)])
          (when target
            (calendar/store:copy-to! id (calendar/store:calendar-id target))
            (calendar/screen:tell-final!
              (string-append "Copied " title " to " (calendar/store:calendar-name target) "." (%left-out guests)))))))))

(commands:define-command (keep-my-version)
  "Keeps the event deleted on the server, to be sent as a new one."
  (let-values ([(id title versions) (%answer-only 'gone-there)])
    (cond
      [(calendar/store:calendar-gone? (calendar/store:versions-calendar versions)) (commands:run copy-to-calendar)]
      [(%guests-agree? "Keep it?" versions)
       (calendar/store:keep-version! id)
       (calendar/screen:tell-final! (string-append "Keeping " title "."))])))

(commands:define-command (let-it-go)
  "Lets the event deleted on the server go, what was changed in it too."
  (let-values ([(id title versions) (%answer-only 'gone-there)])
    (%tell-answer! (calendar/store:let-go! id) (string-append "Let " title " go."))))

(commands:define-command (delete-all-the-same)
  "Deletes the event that was changed on the server."
  (let-values ([(id title versions) (%answer-only 'changed-there)])
    (when (%guests-agree? "Delete?" versions)
      (calendar/store:delete-anyway! id)
      (calendar/screen:tell-final! (string-append "Deleting " title ".")))))

(commands:define-command (keep-servers-version)
  "Brings the deleted event back as the server has it."
  (let-values ([(id title versions) (%answer-only 'changed-there)])
    (calendar/store:keep-servers! id)
    (calendar/screen:tell-final! (string-append "Brought back " title "."))))

(define (%page-problem)
  (and (%page? (views:command-view 'calendar:%page-key)) (calendar/page:problem)))

(commands:define-command (%page-m)
  "Keeps mine of a conflict, or copies what was refused to another calendar."
  (case (%page-problem)
    [(conflict) (commands:run keep-mine)]
    [(refused gone-there) (commands:run copy-to-calendar)]
    [else (errorf 'calendar "Nothing to answer here")]))

(commands:define-command (%page-y)
  "Says yes to the question of the page."
  (case (%page-problem)
    [(gone-there) (commands:run keep-my-version)]
    [(changed-there) (commands:run delete-all-the-same)]
    [else (errorf 'calendar "Nothing to answer here")]))

(commands:define-command (%page-n)
  "Says no to the question of the page."
  (case (%page-problem)
    [(gone-there) (commands:run let-it-go)]
    [(changed-there) (commands:run keep-servers-version)]
    [else (errorf 'calendar "Nothing to answer here")]))

(commands:define-command (redraw)
  "Reads what another Tuna changed, and draws the calendar, its panel and its accounts again."
  (calendar/screen:dismiss-news!)
  (calendar/store:refresh!)
  (calendar/screen:redraw!)
  (calendar/panel:refresh!)
  (calendar/setup:refresh!))

(commands:define-command (%bar-clicked [event (keys:command-event)])
  "Does what a button of the calendar's bar says."
  (let ([v (%clicked-view event)] [part (views:posn-part (keys:event-start event))])
    (when (and v part)
      (layout:select! v)
      (views:with-view v
        (case (string->symbol part)
          [(previous) (commands:run previous-period 1)]
          [(next) (commands:run next-period 1)]
          [(today) (commands:run today)]
          [(day) (commands:run day)]
          [(week) (commands:run week)]
          [(new) (commands:run new)]
          [(undo) (commands:run undo)]
          [(accounts) (commands:run accounts)])))))

;; A click arrives before point moves to the button.
(commands:define-command (%page-button [event (keys:command-event)])
  "Does what a button of an event's page says."
  (let* ([clicked? (keys:event? event)]
         [v (if clicked? (views:posn-view (keys:event-start event)) (views:command-view 'calendar:%page-button))]
         [node (if clicked?
                   (views:posn-node (keys:event-start event))
                   (document:token (buffers:document (views:buffer v)) (views:point v)))]
         [part (and (document:node? node) (document:node-attribute node 'part #f))])
    (when part
      (layout:select! v)
      (views:with-view v
        (case (string->symbol part)
          [(delete) (commands:run delete)]
          [(edit) (commands:run edit)]
          [(move) (commands:run move-to)]
          [(duplicate) (commands:run duplicate)]
          [(put-back) (commands:run put-back)]
          [(copy) (commands:run copy-to-calendar)]
          [(try) (commands:run try-sending-again)]
          [(keep-mine) (commands:run keep-mine)]
          [(take-servers) (commands:run take-servers)]
          [(keep-both) (commands:run keep-both)]
          [(keep-version) (commands:run keep-my-version)]
          [(let-go) (commands:run let-it-go)]
          [(delete-anyway) (commands:run delete-all-the-same)]
          [(keep-servers) (commands:run keep-servers-version)]
          [(close) (commands:run layout:quit-view)])))))

(commands:define-command (%follow-link [event (keys:command-event)] [client (web:current-client)])
  "Opens the address clicked, or at point."
  (let* ([clicked? (keys:event? event)]
         [url (if clicked?
                  (let ([node (views:posn-node (keys:event-start event))])
                    (and (document:node? node) (document:node-attribute node 'url #f)))
                  (calendar/page:url-at (views:command-view 'calendar:%follow-link)))])
    (when url (commands:run browse-url:open url client))))

(define (%search-ended search cancelled?)
  (unless cancelled?
    (let ([v (isearch:search-view search)] [match (isearch:search-match search)])
      (when (and match (eq? (views:buffer v) (calendar/screen:buffer)))
        (views:set-point! v (search:match-start match))))))

(define (%calendar-view? v)
  (and (memv (views:buffer v) (list (calendar/screen:buffer) (calendar/page:buffer) (calendar/setup:buffer))) #t))

(define (%draw-zone-news v)
  (and (eq? (views:buffer v) (calendar/screen:buffer)) (calendar/screen:zone-news)))

(define (%signed-out)
  (find (lambda (a) (eq? 'sign-in (calendar/sync:state (calendar/store:account-id a)))) (calendar/store:synced-accounts)))

(define (%changes n) (format "~a change~a" n (if (= n 1) "" "s")))

(define (%offline)
  (and (exists (lambda (a) (eq? 'offline (calendar/sync:state (calendar/store:account-id a)))) (calendar/store:synced-accounts))
       (let ([waiting (calendar/store:waiting)])
         (if (= waiting 0) "Offline" (format "Offline · ~a waiting" (%changes waiting))))))

;; Silent when all is well.
(define (%draw-sync-state v)
  (and (%calendar-view? v) (calendar/store:ready?)
       (let* ([signed-out (%signed-out)]
              [first (if signed-out
                         (string-append (calendar/store:account-name signed-out) ": sign in again")
                         (%offline))]
              [held (length (calendar/store:not-sent))]
              [second (and (> held 0) (format "~a not sent" (%changes held)))])
         (cond
           [(and first second) (string-append first " · " second)]
           [else (or first second)]))))

(define (%show-not-sent!)
  (let* ([id (car (calendar/store:not-sent))]
         [data (calendar/store:data id)]
         [date (and data (calendar/event:first-date (calendar/event:parse data) (calendar/store:shown-zone)))])
    (when date
      (calendar/screen:show!)
      (calendar/screen:point-on! (layout:selected-view) (cons id "") date)
      (%show-page! (layout:selected-view) (cons id "") date #t))))

(commands:define-command (%sync-state-pressed)
  "Asks a refused password again, opens the first change not sent, or syncs."
  (let ([account (%signed-out)])
    (cond
      [account (calendar/setup:show!) (calendar/setup:sign-in! account)]
      [(pair? (calendar/store:not-sent)) (%show-not-sent!)]
      [else (commands:run sync)])))

(tables:define-table sync-state-keymap "Clicks on what the status line says of syncing.")

(ui:define-segment zone-news (show %draw-zone-news))
(ui:define-segment sync-state (show %draw-sync-state) (keymap sync-state-keymap))

(tables:set! status-line:segments zone-news (status-line:left 90))
(tables:set! status-line:segments sync-state (status-line:left 91))
(hooks:add! isearch:ended %search-ended)

(for-each (lambda (binding) (keys:bind! calendar/screen:keymap (car binding) (cdr binding)))
  (list (cons "d" day) (cons "w" week)
        (cons "f" next-period) (cons "b" previous-period) (cons "." today) (cons "j" go-to-date)
        (cons "C-f" next-day) (cons "<right>" next-day) (cons "C-b" previous-day) (cons "<left>" previous-day)
        (cons "n" next-event) (cons "p" previous-event)
        (cons "C-n" next-in-day) (cons "<down>" next-in-day) (cons "C-p" previous-in-day) (cons "<up>" previous-in-day)
        (cons "RET" open) (cons "o" open-other) (cons "c" new) (cons "+" new)
        (cons "D" delete) (cons "<delete>" delete) (cons "C-k" delete)
        (cons "e" edit) (cons "C" duplicate) (cons "t" move-to)
        (cons "C-/" undo) (cons "C-_" undo) (cons "C-x u" undo)
        (cons "g" redraw) (cons "G" sync) (cons "h" show-calendars)))

(for-each (lambda (key) (keys:bind! calendar/page:keymap key delete)) '("D" "<delete>" "C-k"))
(for-each (lambda (binding) (keys:bind! calendar/page:keymap (car binding) (cdr binding)))
  (list (cons "e" edit) (cons "C" duplicate) (cons "t" move-to)))

(for-each (lambda (binding) (keys:bind! calendar/form:keymap (car binding) (cdr binding)))
  (list (cons "C-c C-c" save) (cons "C-c C-k" discard) (cons "TAB" completion:complete-at-point) (cons "RET" %form-return)
    (cons "q" %form-q)))
(keys:remap! calendar/form:keymap editing:kill-line %form-kill-line)
(keys:bind! calendar/form:button-keymap "<mouse-1>" %form-button)
(keys:bind! calendar/form:button-keymap "<down-mouse-1>" keys:ignore)
(keys:bind! calendar/form:button-keymap "<drag-mouse-1>" keys:ignore)
(keys:bind! calendar/form:prompt-keymap "C-o" %line-as-form)
(for-each (lambda (key) (keys:bind! calendar/page:keymap key undo)) '("C-/" "C-_" "C-x u"))
(for-each (lambda (binding) (keys:bind! calendar/page:keymap (car binding) (cdr binding)))
  (list (cons "m" %page-m) (cons "y" %page-y) (cons "n" %page-n) (cons "s" take-servers) (cons "b" keep-both)
        (cons "k" put-back) (cons "R" try-sending-again)))

(keys:bind! calendar/page:link-keymap "RET" %follow-link)
(keys:bind! calendar/page:link-keymap "<mouse-1>" %follow-link)
(keys:bind! calendar/page:link-keymap "<down-mouse-1>" keys:ignore)

(for-each (lambda (keymap command)
            (keys:bind! keymap "<mouse-1>" command)
            (keys:bind! keymap "<down-mouse-1>" keys:ignore)
            (keys:bind! keymap "<drag-mouse-1>" keys:ignore))
  (list calendar/screen:bar-keymap calendar/page:button-keymap calendar/setup:button-keymap calendar/setup:pick-keymap
        calendar/panel:part-keymap sync-state-keymap)
  (list %bar-clicked %page-button %account-button %account-pick %panel-click %sync-state-pressed))

(keys:bind! calendar/setup:button-keymap "RET" %account-button)
(for-each (lambda (binding) (keys:bind! calendar/setup:keymap (car binding) (cdr binding)))
  (list (cons "i" add-icloud) (cons "c" add-caldav) (cons "A" add-account) (cons "D" remove-account) (cons "R" password) (cons "t" toggle-two-way)
        (cons "RET" %account-enter) (cons "SPC" %account-toggle) (cons "o" %apple-page) (cons "u" change-server) (cons "G" sync)
        (cons "g" redraw)))
(keys:remap! calendar/setup:keymap keys:keyboard-quit %cancel-account)
(keys:remap! calendar/panel:keymap keys:keyboard-quit %quit-panel)
(for-each (lambda (keymap)
            (for-each (lambda (key) (keys:bind! keymap key %next-row)) '("n" "C-n" "<down>"))
            (for-each (lambda (key) (keys:bind! keymap key %previous-row)) '("p" "C-p" "<up>")))
  (list calendar/setup:keymap calendar/panel:keymap))

(for-each (lambda (binding) (keys:bind! calendar/panel:keymap (car binding) (cdr binding)))
  (list (cons "RET" %panel-enter) (cons "SPC" %panel-toggle) (cons "=" only-this-calendar) (cons "#" color-calendar)
        (cons "A" add-account) (cons "G" sync) (cons "g" redraw)))

;; The press's temporary keymap answers the motion and the release before
;; these, which then keep the other keymaps from them.
(for-each (lambda (keymap)
            (keys:bind! keymap "<down-mouse-1>" %press)
            (keys:bind! keymap "<mouse-1>" keys:ignore)
            (keys:bind! keymap "<drag-mouse-1>" keys:ignore))
  (list calendar/grid:event-keymap calendar/grid:cell-keymap))
(keys:bind! calendar/grid:cell-keymap "<double-mouse-1>" %new-at)

(keys:bind! calendar/moving:drag-keymap "<mouse-movement>" %drag)
(keys:bind! calendar/moving:drag-keymap "<drag-mouse-1>" %release)
(keys:bind! calendar/moving:drag-keymap "<mouse-1>" %click)
(keys:remap! calendar/moving:drag-keymap keys:keyboard-quit %cancel-move)

(for-each (lambda (keymap)
            (for-each (lambda (binding) (keys:bind! keymap (car binding) (cdr binding)))
              (list (cons "M-<up>" move-earlier) (cons "M-<down>" move-later)
                    (cons "M-<left>" move-back) (cons "M-<right>" move-on)
                    (cons "S-<up>" end-earlier) (cons "S-<down>" end-later))))
  (list calendar/screen:keymap calendar/moving:nudge-keymap))
(keys:bind! calendar/moving:nudge-keymap "RET" %finish-move)
(keys:remap! calendar/moving:nudge-keymap keys:keyboard-quit %cancel-move)
(keys:bind! calendar/page:button-keymap "RET" %page-button)

;; Only where a calendar was kept, so that a Tuna that never shows one opens
;; no database.
(advice-add! plugins:configuration-loaded
  (lambda (next)
    (next)
    (when (file-exists? (calendar/store:database-path))
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (calendar/sync:remember-failures!)
              (calendar/sync:start!))))))))

(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list accounts calendar move-local-events))
(for-each (lambda (command) (tables:set! commands:command-modes command (list calendar/page:mode)))
  (list copy-to-calendar delete-all-the-same keep-mine keep-my-version keep-servers-version let-it-go))
