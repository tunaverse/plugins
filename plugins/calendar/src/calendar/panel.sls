#!tuna
(plugin (calendar panel))
(import (calendar screen) (calendar store) (calendar text) (calendar sync) (calendar secrets)
        (buffers) (document) (views) (modes) (layout) (options) (haml) (tables) (hooks) (web)
        (only (datetime) make-plain-date plain-date-year plain-date-month plain-date-day plain-date=? plain-date<?
              plain-date<=? plain-date-add plain-date->iso8601 iso8601->plain-date span zoned-date-time->plain-date
              zoned-date-time-hour zoned-date-time-minute))

(define %self (current-owner))

(define %name " *calendars*")

(tables:define-table keymap "Keys in the panel of calendars.")
(tables:define-table part-keymap "Clicks on a day, calendar, colour, arrow or button of the panel of calendars.")
(hooks:define-hook mode-hook "Called in the panel of calendars as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Calendars") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %buffer #f)
;; #f follows the date of the calendar.
(define %month #f)
(define %follows #f)
(define %picking #f)
(define %stale? #f)

(define %weeks 6)

(define (%days n) (span [days n]))
(define (%add date n) (plain-date-add date (%days n)))
(define (%first-of date) (make-plain-date (plain-date-year date) (plain-date-month date) 1))

(define (%attribute node name) (document:node-attribute node name ""))
(define (%flag node name) (document:node-attribute node name #f))

(define (%draw-panel node view) (haml (:div.calendar.calendar-panel (views:draw-children view node))))
(define (%draw-box node view) (haml (:div ([class (%attribute node 'class)]) (views:draw-children view node))))
(define (%draw-line node view) (haml (:div ([class (%attribute node 'class)]) (views:draw-children view node))))
(define (%draw-title node view) (haml (:span.calendar-mini-title (views:draw-children view node))))
(define (%draw-arrow node view)
  (haml (:button.calendar-arrow ([type "button"] [tabindex "-1"] [aria-label (%attribute node 'label)]
                                 [data-tuna-at (views:keymap-mark part-keymap)])
          (%attribute node 'sign))))
(define (%draw-grid node view) (haml (:div.calendar-mini-grid (views:draw-children view node))))
(define (%draw-head node view) (haml (:span.calendar-mini-name (%attribute node 'text))))
(define (%draw-week node view) (haml (:span.calendar-mini-week (%attribute node 'text))))
(define (%draw-day node view)
  (haml (:button.calendar-mini-day
          ([type "button"] [tabindex "-1"] [aria-label (%attribute node 'label)] [data-today (%flag node 'today)] [data-outside (%flag node 'outside)] [data-busy (%flag node 'busy)]
           [data-shown (%flag node 'shown)] [data-tuna-at (views:keymap-mark part-keymap)])
          (%attribute node 'text))))
(define (%draw-row node view)
  (haml (:button.calendar-list-row ([type "button"] [tabindex "-1"] [aria-pressed (if (%flag node 'hidden) "false" "true")]
                                    [data-hidden (%flag node 'hidden)] [data-tuna-at (views:keymap-mark part-keymap)])
          (:span.calendar-swatch ([data-color (%attribute node 'color)] [data-hidden (%flag node 'hidden)] [aria-hidden "true"]))
          (:span.calendar-list-name (%attribute node 'name))
          (:span.calendar-list-note (%attribute node 'note)))))
(define (%draw-color node view)
  (haml (:button.calendar-list-row.calendar-color-choice ([type "button"] [tabindex "-1"]
                                                          [aria-current (and (%flag node 'current) "true")]
                                                          [data-tuna-at (views:keymap-mark part-keymap)])
          (:span.calendar-swatch ([data-color (%attribute node 'color)] [aria-hidden "true"]))
          (:span.calendar-list-name (%attribute node 'color)))))
(define (%draw-button node view)
  (haml (:button.ui-button ([type "button"] [tabindex "-1"] [data-tuna-at (views:keymap-mark part-keymap)])
          (%attribute node 'label))))

(buffers:define-kind %panel (content nodes) (draw %draw-panel))
(buffers:define-kind %box (content nodes) (draw %draw-box))
(buffers:define-kind %line (draw %draw-line))
(buffers:define-kind %title (inline) (draw %draw-title))
(buffers:define-kind %arrow (content atom) (inline) (text (lambda (node) "")) (draw %draw-arrow))
(buffers:define-kind %grid (content nodes) (whole) (draw %draw-grid))
(buffers:define-kind %head (content atom) (stops none) (draw %draw-head))
(buffers:define-kind %weekno (content atom) (stops none) (draw %draw-week))
(buffers:define-kind %day (content atom) (text (lambda (node) (string-append (%attribute node 'text) " "))) (draw %draw-day))
(buffers:define-kind %row (content atom) (text (lambda (node) (%attribute node 'name))) (draw %draw-row))
(buffers:define-kind %color (content atom) (text (lambda (node) (%attribute node 'color))) (draw %draw-color))
(buffers:define-kind %button (content atom) (inline) (text (lambda (node) (%attribute node 'label))) (draw %draw-button))

(define (%box-datum key class . content)
  (apply %box (list (cons 'key key) (cons 'class class)) content))

(define (%text key class . content)
  (apply %line (list (cons 'key key) (cons 'class class)) (append content '("\n"))))

(define (%month-shown)
  (let ([at (calendar/screen:date #f)])
    (unless (equal? %follows (plain-date->iso8601 at))
      (set! %follows (plain-date->iso8601 at))
      (set! %month #f))
    (or %month (%first-of at))))

(define (%last-date o)
  (let ([end (calendar/store:occurrence-end o)] [start (calendar/store:start-date o)])
    (cond
      [(calendar/store:occurrence-all-day? o) (%add end -1)]
      [else
       (let ([date (zoned-date-time->plain-date end)])
         (if (and (= 0 (zoned-date-time-hour end)) (= 0 (zoned-date-time-minute end)) (plain-date<? start date))
             (%add date -1)
             date))])))

(define (%busy from to)
  (let ([busy (make-hashtable string-hash string=?)])
    (for-each (lambda (o)
                (let loop ([date (if (plain-date<? (calendar/store:start-date o) from) from (calendar/store:start-date o))])
                  (when (and (plain-date<? date to) (plain-date<=? date (%last-date o)))
                    (hashtable-set! busy (plain-date->iso8601 date) #t)
                    (loop (%add date 1)))))
      (calendar/store:events from to))
    busy))

(define (%mini-datums)
  (let* ([month (%month-shown)]
         [first (calendar/text:week-first month)]
         [busy (%busy first (%add first (* 7 %weeks)))]
         [today (calendar/screen:today)])
    (let-values ([(shown-from shown-to) (calendar/screen:shown-dates)])
      (list
        (%text "mini-head" "calendar-mini-head"
          (%title (list (cons 'key "mini-title")) (string-append (calendar/text:month month) " " (number->string (plain-date-year month))))
          (%arrow (list (cons 'key "mini-previous") (cons 'part "mini-previous") (cons 'label "Previous month") (cons 'sign "‹")))
          (%arrow (list (cons 'key "mini-next") (cons 'part "mini-next") (cons 'label "Next month") (cons 'sign "›"))))
        (apply %grid '((key . "mini"))
          (append
            (cons (%head (list (cons 'key "wk") (cons 'text "wk")))
              (map (lambda (i)
                     (%head (list (cons 'key (format "n~a" i))
                              (cons 'text (substring (calendar/text:weekday (%add first i)) 0 1)))))
                (iota 7)))
            (apply append
              (map (lambda (week)
                     (let ([start (%add first (* 7 week))])
                       (cons (%weekno (list (cons 'key (format "w~a" week))
                                        (cons 'text (number->string (calendar/text:week-number start)))))
                         (map (lambda (i)
                                (let* ([date (%add start i)] [iso (plain-date->iso8601 date)])
                                  (%day (list (cons 'key iso) (cons 'day iso) (cons 'text (number->string (plain-date-day date)))
                                          (cons 'label (calendar/text:day-with-year date))
                                          (cons 'today (plain-date=? date today))
                                          (cons 'outside (not (= (plain-date-month date) (plain-date-month month))))
                                          (cons 'busy (hashtable-ref busy iso #f))
                                          (cons 'shown (and shown-from (plain-date<=? shown-from date) (plain-date<=? date shown-to)))))))
                           (iota 7)))))
                (iota %weeks)))))))))

(define (%note calendar)
  (cond
    [(calendar/store:calendar-gone? calendar) "deleted on the server"]
    [(calendar/store:calendar-hidden? calendar) "hidden"]
    [(calendar/sync:shared? (calendar/store:calendar-url calendar)) "shared"]
    [(not (calendar/store:calendar-server-writable? calendar)) "read only"]
    [else ""]))

(define (%row-datums calendar)
  (let ([id (calendar/store:calendar-id calendar)])
    (cons
      (%row (list (cons 'key (format "c~a" id)) (cons 'calendar id) (cons 'name (calendar/store:calendar-name calendar))
              (cons 'color (calendar/store:calendar-color calendar)) (cons 'note (%note calendar))
              (cons 'hidden (calendar/store:calendar-hidden? calendar))))
      (if (eqv? id %picking)
          (map (lambda (color)
                 (%color (list (cons 'key (string-append "p" color)) (cons 'calendar id) (cons 'color color) (cons 'choice #t)
                           (cons 'current (equal? color (calendar/store:calendar-color calendar))))))
            calendar/store:color-names)
          '()))))

;; Why a calendar the server no longer has is still here, and the events on
;; this computer while a server could take them.
(define (%below calendar)
  (let ([count (lambda () (hashtable-ref (calendar/store:resource-counts) (calendar/store:calendar-id calendar) 0))]
        [id (calendar/store:calendar-id calendar)])
    (cond
      [(calendar/store:calendar-gone? calendar)
       (let ([n (count)])
         (list (%text (format "g~a" id) "calendar-panel-note"
                 (format "Deleted on the server; ~a change~a of yours ~a not sent" n (if (= n 1) "" "s") (if (= n 1) "was" "were")))))]
      [(and (calendar/store:calendar-local? calendar) (pair? (calendar/store:two-way-accounts)) (> (count) 0))
       (list (%text (format "t~a" id) "calendar-panel-note"
               (%button (list (cons 'key "local-button") (cons 'part "local")
                              (cons 'label (if (= (count) 1)
                                               "Move or delete this event"
                                               (format "Move or delete these ~a events" (count))))))))]
      [else '()])))

(define (%account-datums account calendars)
  (let ([mine (filter (lambda (c) (eqv? (calendar/store:calendar-account c) (calendar/store:account-id account))) calendars)])
    ;; The calendar on this computer says by its name whose it is.
    (append
      (if (eq? 'local (calendar/store:account-kind account))
          '()
          (list (%text (format "a~a" (calendar/store:account-id account)) "calendar-account" (calendar/store:account-name account))
            (%text (format "w~a" (calendar/store:account-id account)) "calendar-panel-note"
              (if (calendar/store:account-two-way? account) "two-way" "read-only"))))
      (list (apply %box-datum (format "r~a" (calendar/store:account-id account)) "calendar-rows"
        (apply append (map (lambda (c) (append (%row-datums c) (%below c))) mine)))))))

(define (%sync-text accounts)
  (let ([states (map (lambda (a) (calendar/sync:state (calendar/store:account-id a))) accounts)]
        [synced (filter values (map calendar/store:account-synced accounts))])
    (cond
      [(null? accounts) "No account yet"]
      [(memq 'syncing states) "Syncing…"]
      [(exists (lambda (a) (and (eq? 'sign-in (calendar/sync:state (calendar/store:account-id a))) a)) accounts)
       => (lambda (a) (string-append (calendar/store:account-name a) ": sign in again"))]
      [(memq 'offline states)
       (if (null? synced) "Offline" (string-append "Offline. Synced " (calendar/sync:time-text (apply min synced))))]
      [(null? synced) "Not synced yet"]
      [(exists string? states) "The last sync failed"]
      [else (string-append "Synced " (calendar/sync:time-text (apply min synced)))])))

(define (%datum)
  (let ([accounts (calendar/store:accounts)] [calendars (calendar/store:calendars)])
    (apply %panel '((key . "panel"))
      (append (%mini-datums)
        (apply append (map (lambda (a) (%account-datums a calendars)) accounts))
        (list (%text "sync" "calendar-panel-sync" (%sync-text (calendar/store:synced-accounts)))
              (apply %text "buttons" "calendar-buttons"
                (append
                  (if (null? (calendar/store:synced-accounts))
                      '()
                      (list (%button '((key . "sync-button") (part . "sync") (label . "Sync  G"))) " "))
                  (list (%button '((key . "add-button") (part . "add") (label . "Add account  A")))))))))))

(define (%live) (and %buffer (buffers:live? %buffer) %buffer))

(define (%node-at v)
  (let ([token (document:token (buffers:document (views:buffer v)) (views:point v))])
    (and (document:node? token) token)))

(define (%position-of b key)
  (let ([doc (buffers:document b)])
    (let loop ([p 0])
      (let ([token (document:token doc p)])
        (cond
          [(eof-object? token) #f]
          [(and (document:node? token) (document:atom? token) (equal? key (%attribute token 'key))) p]
          [else (loop (+ p 1))])))))

(define (%first-row b)
  (let ([doc (buffers:document b)])
    (let loop ([p 0])
      (let ([token (document:token doc p)])
        (cond
          [(eof-object? token) 0]
          [(and (document:node? token) (document:node-attribute token 'calendar #f)) p]
          [else (loop (+ p 1))])))))

(define (step! v n)
  "Moves point of V to the calendar or colour N on in the panel."
  (let* ([b (views:buffer v)] [doc (buffers:document b)])
    (let loop ([p (+ (views:point v) (if (> n 0) 1 -1))] [left (abs n)])
      (let ([token (and (>= p 0) (document:token doc p))])
        (when (and token (not (eof-object? token)) (> left 0))
          (cond
            [(and (document:node? token) (document:atom? token) (document:node-attribute token 'calendar #f))
             (views:set-point! v p)
             (loop (+ p (if (> n 0) 1 -1)) (- left 1))]
            [else (loop (+ p (if (> n 0) 1 -1)) left)]))))))

(define (refresh!)
  "Draws the panel again, point staying on what it was on."
  (let ([b (%live)])
    (when (and b (calendar/store:ready?))
      (set! %stale? #f)
      (let ([places (map (lambda (v) (let ([node (%node-at v)]) (cons v (and node (%attribute node 'key))))) (views:showing b))])
        (buffers:with-read-only-inhibited b
          (buffers:reconcile! b (document:token (buffers:document b) 0) (list (%datum))))
        (for-each (lambda (place)
                    (let ([v (car place)] [key (cdr place)])
                      (let ([position (or (and key (not (equal? key "")) (%position-of b key)) (%first-row b))])
                        (unless (eqv? position (views:point v)) (views:set-point! v position)))))
          places)))))

(define (%later!) (set! %stale? #t))

;; A sidebar asks for the buffer before the calendar has been read, which
;; pauses, so it is read in a task of its own.
(define (%make-buffer!)
  (let ([b (buffers:make %name (%panel '((key . "panel"))))])
    (buffers:set-silent! b #t)
    (modes:set-major-mode mode b)
    (buffers:set-read-only! b #t)
    (buffers:with-buffer b (options:set-local! layout:view-title "Calendar" views:cursor-visible #t))
    (spawn-task (lambda (restore) (calendar/store:open!) (refresh!)))
    b))

(define (buffer)
  "Returns the panel of calendars and the small month, for a sidebar, as in (sidebar:add! \"Calendar\" 'calendar calendar/panel:buffer)."
  (unless (%live) (set! %buffer (call-as-owner %self %make-buffer!)))
  %buffer)

(define (show!)
  "Shows the panel and selects it: where it is shown already, else beside the calendar, and in a narrow view in its place."
  (calendar/store:open!)
  (let* ([b (buffer)] [shown (layout:reuse-view b)])
    (cond
      [shown (layout:select! shown)]
      [(let ([v (layout:selected-view)]) (calendar/screen:narrow? v (web:current-client))) (layout:switch-to-buffer b)]
      [else (layout:select! (layout:display-buffer b layout:display-in-other-view))])
    (refresh!)
    (let ([v (layout:selected-view)])
      (when (and (eq? (views:buffer v) b) (= (views:point v) 0))
        (views:set-point! v (%first-row b))))))

(define (part-of node)
  "Returns what NODE of the panel is: day and a date, calendar and its number, color with the calendar's number and the colour, button and its name, or #f."
  (cond
    [(document:node-attribute node 'day #f) => (lambda (iso) (values 'day (iso8601->plain-date iso) #f))]
    [(document:node-attribute node 'choice #f)
     (values 'color (document:node-attribute node 'calendar #f) (%attribute node 'color))]
    [(document:node-attribute node 'calendar #f) => (lambda (id) (values 'calendar id #f))]
    [(document:node-attribute node 'part #f) => (lambda (part) (values 'button (string->symbol part) #f))]
    [else (values #f #f #f)]))

(define (part-at v)
  "Returns what point of V is on in the panel, as part-of does."
  (let ([node (and v (eq? (views:buffer v) (%live)) (%node-at v))])
    (if node (part-of node) (values #f #f #f))))

(define (%calendar-numbered id) (find (lambda (c) (eqv? id (calendar/store:calendar-id c))) (calendar/store:calendars)))

(define (toggle! id)
  "Hides the calendar numbered ID, or shows it again."
  (let ([c (%calendar-numbered id)])
    (when c (calendar/store:set-hidden! (list (cons id (not (calendar/store:calendar-hidden? c))))))))

(define (only! id)
  "Shows the calendar numbered ID alone, or all again when it already is."
  (let* ([all (calendar/store:calendars)]
         [alone? (for-all (lambda (c) (eq? (calendar/store:calendar-hidden? c) (not (eqv? id (calendar/store:calendar-id c))))) all)])
    (calendar/store:set-hidden!
      (map (lambda (c) (cons (calendar/store:calendar-id c) (and (not alone?) (not (eqv? id (calendar/store:calendar-id c))))))
        all))))

(define (picking?) "Returns whether the colours of a calendar are offered." (and %picking #t))

(define (pick! id)
  "Offers the colours under the calendar numbered ID, or puts them away for #f or a second time."
  (set! %picking (and (not (eqv? %picking id)) id))
  (refresh!)
  (when %picking
    (let ([b (%live)] [c (%calendar-numbered id)])
      (when (and b c)
        (let ([p (%position-of b (string-append "p" (calendar/store:calendar-color c)))])
          (when p (for-each (lambda (v) (views:set-point! v p)) (views:showing b))))))))

(define (color! id color)
  "Draws the calendar numbered ID in COLOR."
  (set! %picking #f)
  (calendar/store:set-color! id color)
  (refresh!)
  (let* ([b (%live)] [p (and b (%position-of b (format "c~a" id)))])
    (when p (for-each (lambda (v) (views:set-point! v p)) (views:showing b)))))

(define (step-month! n)
  "Shows the month N on in the small month."
  (let* ([month (%month-shown)]
         [at (+ (* 12 (plain-date-year month)) (- (plain-date-month month) 1) n)])
    (set! %month (make-plain-date (div at 12) (+ 1 (mod at 12)) 1))
    (refresh!)))

(define (%drawn?) (let ([b (%live)]) (and b (pair? (views:showing b)))))

;; A raise here would skip the advice inside, which draws every page.
(define (%batch-ended ended)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (report (calendar/secrets:reportable c))])
    (when (and %stale? (%drawn?) (calendar/store:ready?)) (refresh!)))
  (ended))

(define (%mode-settings)
  (options:set-local! views:holds-all? #f views:position-description #f))

(define (%option-changed option value)
  (when (memq option (list calendar/text:week-start calendar/store:zone))
    (%later!)))

(hooks:add! mode-hook %mode-settings)
(hooks:add! calendar/store:changed %later!)
(hooks:add! calendar/sync:state-changed %later!)
(hooks:add! calendar/screen:redrawn %later!)
(hooks:add! options:changed %option-changed)
(advice-add! batch-ended %batch-ended)
