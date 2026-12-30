#!tuna
(plugin (calendar confirm))
(import (calendar store) (calendar accounts) (calendar event) (calendar text) (ask) (transient) (commands)
        (only (datetime) current-instant plain-date? plain-date=? zoned-date-time->plain-date zoned-date-time-hour
              zoned-date-time-minute zoned-date-time-instant instant-seconds))

(define (%invited calendar data)
  (let ([account (and calendar (calendar/store:account (calendar/store:calendar-account calendar)))])
    (if (and account data)
        (values (length (calendar/event:guests (calendar/event:parse data) (calendar/store:account-addresses account)))
          ;; iCloud mails guests whatever it was last found to say.
          (or (calendar/store:account-mails? account)
              (string=? (calendar/store:account-url account) (calendar/accounts:icloud-url))))
        (values 0 #f))))

(define (guests? question data calendar)
  "Returns whether to go on with what QUESTION, such as Delete?, asks of the event of the iCalendar DATA in CALENDAR: asked only of one others are invited to, saying whether its server tells them."
  (let-values ([(n mails?) (%invited calendar data)])
    (or (= n 0)
        (ask:y-or-n?
          (if mails?
              (format "~a The server tells ~a ~a. " question n (if (= n 1) "person" "people"))
              (format "~a ~a invited and will not be told. ~a " n (if (= n 1) "person is" "people are") question))))))

(define (invited? data calendar)
  "Returns whether others are invited to the event of the iCalendar DATA in CALENDAR."
  (let-values ([(n mails?) (%invited calendar data)])
    (> n 0)))

(define (changed-since? title)
  "Returns whether to make a change to the event of TITLE that another came before."
  (ask:y-or-n? (format "~a changed since. Make your change anyway? " title)))

(define (%targets)
  (filter (lambda (c) (and (calendar/store:calendar-writable? c) (not (calendar/store:calendar-local? c))))
    (calendar/store:calendars)))

(define %keys "1234567890abcefghijklmnoprstuvwxyz")

(define (%events n) (format "~a event~a" n (if (= n 1) "" "s")))

;; Two accounts can each have a calendar of one name.
(define (%named calendar targets)
  (let ([name (calendar/store:calendar-name calendar)])
    (if (exists (lambda (c) (and (not (eq? c calendar)) (string=? name (calendar/store:calendar-name c)))) targets)
        (format "~a of ~a" name (calendar/store:account-name (calendar/store:account (calendar/store:calendar-account calendar))))
        name)))

(define (local-events!)
  "Asks where the events of the calendar on this computer go, or whether to delete them, saying so where no calendar of a server can take them. A quit keeps them."
  (let ([count (calendar/store:local-events)] [targets (%targets)])
    (unless (= count 0)
      (let ([choice (ask:multiple-choice
                      (if (null? targets)
                          (format "No calendar can take the ~a on this computer. " (%events count))
                          (format "Move the ~a on this computer to: " (%events count)))
                      (append
                        (map (lambda (c i)
                               (ask:option (string (string-ref %keys i)) (%named c targets) c))
                          (list-head targets (min (length targets) (string-length %keys)))
                          (iota (min (length targets) (string-length %keys))))
                        (list (ask:option "d" "delete them" 'delete) (ask:option "q" "not now" 'keep))))])
        (case choice
          [(delete)
           (when (ask:y-or-n? (format "Delete the ~a on this computer? " (%events count)))
             (calendar/store:delete-local-events!)
             (ask:message (format "Deleted the ~a on this computer" (%events count))))]
          [(keep) (void)]
          [else
           (calendar/store:move-local-events! (calendar/store:calendar-id choice))
           (ask:message (format "Moved ~a to ~a" (%events count) (%named choice targets)))])))))

;;; Which events of a series

(define-record-type (%question %make-question %question?)
  (sealed #t)
  (fields (immutable title %question-title) (immutable entries %question-entries) (immutable resume %question-resume)))

(define %asked #f)

(transient:define-menu %series-menu "Which events of a repeating event an act takes."
  (title (lambda () (let ([q (transient:scope)]) (if (%question? q) (%question-title q) "A repeating event")))))

(define (%answer value)
  (let ([q %asked])
    (when q
      (set! %asked #f)
      ((%question-resume q) (lambda () value)))))

(commands:define-command (%choose which)
  "Takes the answer to which events of a series an act takes."
  (%answer which))

(define (%which key)
  (cond [(string=? key "o") 'one] [(string=? key "f") 'later] [(string=? key "a") 'all] [else #f]))

;; A menu left by a quit, or by a key it does not have, answers nothing.
(define (%after-batch ended)
  (when (and %asked (not (eq? (transient:scope) %asked)))
    (%answer #f))
  (ended))

(define (%series title entries)
  "Pauses until the menu is answered, and returns one, later, all or #f."
  (%answer #f)
  (suspend
    (lambda (resume)
      (let ([q (%make-question title entries resume)])
        (set! %asked q)
        (transient:show! %series-menu q)))))

;;; The act

(define (%occurrence-date ref)
  (let ([data (calendar/store:data (car ref))])
    (and data
         (let ([o (calendar/event:instance (calendar/event:parse data) (cdr ref) (calendar/store:shown-zone))])
           (and o
                (let ([start (calendar/event:occurrence-start o)])
                  (if (plain-date? start) start (zoned-date-time->plain-date start))))))))

(define (%menu-title verb calendars)
  (string-append verb " a repeating event: " (calendar/event:summary calendars)
    (let ([repeat (calendar/event:repeat calendars)])
      (if (and repeat (not (eq? repeat 'never)))
          (string-append ", " (calendar/text:repeat repeat 0))
          ""))))

(define (%entries ref choices)
  (let ([date (%occurrence-date ref)])
    (map (lambda (choice)
           (case choice
             [(one) (cons "o" (if date (string-append "only this one, " (calendar/text:short-day date)) "only this one"))]
             [(later) (cons "f" "this and later ones")]
             [else (cons "a" "all of them")]))
      choices)))

;; The menu's last line, which answers nothing.
(define (%with-quit entries) (append entries (list (cons "q" "cancel"))))

(define (%refused-later)
  (ask:message "Others are invited, so this and later ones cannot be changed until invitations are sent"))

;; Which of CHOICES, a list of one, later and all, the act takes, or #f for a
;; quit.
(define (%which-events verb ref calendars calendar choices)
  (let* ([others? (invited? (calendar/store:data (car ref)) calendar)]
         [later? (and (memq 'later choices)
                      (calendar/event:splits? calendars (cdr ref)))]
         [choices (filter (lambda (c) (or (not (eq? c 'later)) later?)) choices)])
    (let ([answer (%series (%menu-title verb calendars) (%with-quit (%entries ref choices)))])
      (cond
        [(and (eq? answer 'later) others?) (%refused-later) #f]
        [else answer]))))

(define (%now) (current-instant))

(define (%addresses calendar) (calendar/store:calendar-addresses calendar))

(define (%text calendars) (calendar/event:text calendars))

;; A change that another came before is made again over what is there now,
;; once asked for.
(define (%again? c retry on-changed)
  (let ([title (calendar/store:changed-title c)])
    (if on-changed
        (begin (on-changed) #f)
        (and (changed-since? title) (retry)))))

(define (%current id)
  (or (calendar/store:data id) (errorf 'calendar "This event is no longer here")))

(define (%choices calendars change target)
  (cond
    [target '(all)]
    [(and change (calendar/event:change-rule change)) '(later all)]
    [else '(one later all)]))

(define (%made-with seen ref calendars scope change calendar target)
  "Makes the change in the store, to the scope SCOPE of the event of REF, SEEN, and returns the ref it is at."
  (let* ([id (car ref)] [instance (cdr ref)] [stamp (%now)] [addresses (%addresses calendar)])
    (cond
      [target
       (let ([data (if change (%text (calendar/event:edit calendars instance 'all change stamp addresses)) seen)])
         (calendar/store:move! id seen (calendar/store:calendar-id target) data))]
      [(and (eq? scope 'later) (calendar/event:series? calendars))
       (let-values ([(before after) (calendar/event:split calendars instance (calendar/event:new-uid) stamp addresses)])
         (if (not before)
             (begin (calendar/store:change! id seen (%text (calendar/event:edit calendars instance 'all change stamp addresses)))
               ref)
             (let ([new (calendar/store:split! id seen (%text before)
                          (%text (calendar/event:edit after instance 'all change stamp addresses)))])
               (cons (car new) instance))))]
      [else
       (calendar/store:change! id seen (%text (calendar/event:edit calendars instance (if (eq? scope 'one) 'one 'all) change stamp addresses)))
       ref])))

(define (change! verb question ref seen change target on-changed)
  "Makes CHANGE, a change of calendar/event or #f, to the event of REF, whose data SEEN the change was made from, and moves it to the calendar TARGET when one is given: of a series, asks which of its events first, and of one others are invited to, QUESTION. Returns the ref the event is at, or #f when it was not made. A change that another came before asks whether to make it all the same, or calls ON-CHANGED."
  (let* ([id (car ref)]
         [calendar (or (calendar/store:calendar-of id) (errorf 'calendar "This event is no longer here"))]
         [calendars (calendar/event:parse seen)]
         [series? (calendar/event:series? calendars)])
    (cond
      [(and target (invited? (%current id) calendar))
       (ask:message "Others are invited, so it cannot move to another calendar until invitations are sent")
       #f]
      [else
       (let ([scope (if series? (%which-events verb ref calendars calendar (%choices calendars change target)) 'all)])
         (and scope
              ;; Guests another added since the event was taken hold of count too.
              (guests? question (%current id) calendar)
              (let make ([seen seen] [calendars calendars])
                (guard (c [(calendar/store:changed-since? c)
                           (%again? c
                             (lambda ()
                               (let* ([current (%current id)] [now (calendar/event:parse current)])
                                 (unless (calendar/event:instance now (cdr ref) (calendar/store:shown-zone))
                                   (errorf 'calendar "This one was deleted or moved meanwhile"))
                                 (make current now)))
                             on-changed)])
                  (%made-with seen ref calendars scope change calendar target)))))])))

(define (delete! ref seen)
  "Deletes the event of REF, whose data SEEN it was taken from, asking first which of a series and saying whether guests are told. Returns whether it was."
  (let* ([id (car ref)]
         [calendar (or (calendar/store:calendar-of id) (errorf 'calendar "This event is no longer here"))]
         [calendars (calendar/event:parse seen)]
         [series? (calendar/event:series? calendars)]
         [scope (if series? (%which-events "Delete" ref calendars calendar '(one later all)) 'all)])
    (and scope
         (guests? "Delete?" (%current id) calendar)
         (let remove ([seen seen] [calendars calendars])
           (guard (c [(calendar/store:changed-since? c)
                      (and (changed-since? (calendar/store:changed-title c))
                           (let ([current (%current id)])
                             (and (or (invited? seen calendar) (guests? "Delete?" current calendar))
                                  (remove current (calendar/event:parse current)))))])
             (let ([instance (cdr ref)] [stamp (%now)] [addresses (%addresses calendar)])
               (case (if series? scope 'all)
                 [(one)
                  (let ([rest (calendar/event:delete-instance calendars instance stamp addresses)])
                    (if rest
                        (calendar/store:change! id seen (%text rest))
                        (calendar/store:remove! id seen)))]
                 [(later)
                  (let-values ([(before after) (calendar/event:split calendars instance "gone" stamp addresses)])
                    (if before
                        (calendar/store:change! id seen (%text before))
                        (calendar/store:remove! id seen)))]
                 [else (calendar/store:remove! id seen)])
               #t))))))

(transient:add-computed! %series-menu #f
  (lambda ()
    (let ([q (transient:scope)])
      (if (%question? q)
          (map (lambda (e) (transient:command (car e) (cdr e) %choose (%which (car e)))) (%question-entries q))
          '()))))

(advice-add! batch-ended %after-batch)
