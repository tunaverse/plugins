#!tuna
(plugin dawarich)
(import (dawarich client) (dawarich account)
        (buffers) (document) (views) (layout) (modes) (keys) (commands) (ask) (hooks) (tables) (options) (web) (haml)
        (ui) (map)
        (only (datetime) span plain-date-add plain-date-subtract iso8601->plain-date format-date-time))

(define %self (current-owner))

(tables:define-table keymap "Keys on Dawarich's page.")

(hooks:define-hook mode-hook "Called in the buffer of Dawarich's page.")

(modes:define-major-mode mode
  (parent modes:special)
  (lighter "Dawarich")
  (keymap keymap)
  (hook mode-hook)
  (plugin-only #t))

(options:define-option address #f (lambda (v) (or (not v) (and (string? v) (dawarich/client:server-url v) #t)))
  "Dawarich's address, which with dawarich:key takes the place of the account M-x dawarich asks for, or #f.")

(options:define-option key #f (lambda (v) (or (not v) (dawarich/account:key-file? v)))
  "Where the API key is, (file PATH) with a file of mode 600, set together with dawarich:address, or #f.")

(define-record-type (%page %make-page %page?)
  (sealed #t)
  (fields buffer map
          ;; The date shown or asked for, a plain date, or #f until Dawarich
          ;; has said which the latest or today is.
          (mutable date)
          ;; What was asked for: a plain date, latest or today.
          (mutable request)
          ;; Counted at each request, so that a reply to an earlier one is
          ;; dropped.
          (mutable asked)
          (mutable day)
          ;; The track of each entry of the day, or #f.
          (mutable tracks)))

(define %shown #f)

(define (%trimmed text)
  (let* ([n (string-length text)]
         [from (let loop ([i 0]) (if (and (< i n) (char-whitespace? (string-ref text i))) (loop (+ i 1)) i))]
         [to (let loop ([i n]) (if (and (> i from) (char-whitespace? (string-ref text (- i 1)))) (loop (- i 1)) i))])
    (substring text from to)))

;; A request waits on the network in a wait no stop reaches, so it has a
;; thread of its own while the calling task pauses.
(define (%off-main thunk)
  (let-values ([(how detail)
                (join-task
                  (fork-task
                    (lambda (restore)
                      (guard (c [(not (warning-only? c)) (cons 'raised c)])
                        (call-with-values thunk (lambda results (cons 'returned results)))))))])
    (cond
      [(not (eq? how 'returned)) (errorf 'dawarich "the request was ~a" how)]
      [(eq? (car (car detail)) 'raised) (raise (cdr (car detail)))]
      [else (apply values (cdr (car detail)))])))

(define (%configured?) (or (address) (key)))

(define (%account)
  "Returns the address and the API key that the options give, else those kept, else #f and #f. Raises a failure when the options give no account."
  (cond
    [(and (address) (key)) (values (dawarich/client:server-url (address)) (dawarich/account:file-key (key)))]
    [(%configured?) (dawarich/client:fail 'options "Only one of dawarich:address and dawarich:key is set, and both are needed")]
    [else (dawarich/account:saved-account)]))

(define (%ask-account)
  "Asks for Dawarich's address and API key and keeps them once Dawarich takes the key. Returns whether it did."
  (let-values ([(kept-address kept-key) (dawarich/account:saved-account)])
    (let* ([text (%trimmed (if kept-address
                               (ask:line (format "Dawarich address (default ~a): " kept-address) kept-address)
                               (ask:line "Dawarich address: ")))]
           [address (and (not (string=? text "")) (dawarich/client:server-url text))])
      (if (not address)
          (begin
            (ask:message "That is no address the key can be sent to: give https://, or http:// for this computer")
            #f)
          (let ([key (%trimmed (ask:password "Dawarich API key: "))])
            (cond
              [(not (dawarich/client:usable-key? key))
               (ask:message "That is no API key, so nothing was kept")
               #f]
              [else
               (ask:message "Asking Dawarich…")
               (guard (c [(dawarich/client:failure? c)
                          (ask:message (string-append (condition-message c) ", so nothing was kept"))
                          #f])
                 (%off-main (lambda () (dawarich/client:check address key)))
                 (dawarich/account:save! address key)
                 (ask:message "Dawarich took the key")
                 #t)]))))))

(define (%entries p) (let ([day (%page-day p)]) (if day (dawarich/client:day-entries day) '())))

(define (%child b start i)
  "Returns the node numbered I of those that stand one after another from START."
  (let ([node (document:token (buffers:document b) start)])
    (if (= i 0) node (%child b (document:node-end node) (- i 1)))))

;; The page's parts, in the order %open makes them.
(define (%head-node b) (%child b 1 0))
(define (%map-node b) (%child b 1 2))
(define (%note-node b) (%child b 1 3))
(define (%list-node b) (%child b 1 4))

(define (%head-part b i) (%child b (+ (document:node-start (%head-node b)) 1) i))

(define (%two n) (if (< n 10) (format "0~a" n) (number->string n)))

(define (%long seconds)
  (let ([minutes (exact (floor (/ seconds 60)))])
    (if (< minutes 60)
        (format "~a min" minutes)
        (format "~a h ~a" (quotient minutes 60) (%two (remainder minutes 60))))))

(define (%distance distance unit) (format "~,1f ~a" (inexact distance) unit))

(define (%time entry-time) (substring entry-time 11 16))

(define (%kind entry)
  (if (eq? (dawarich/client:entry-kind entry) 'stop)
      "Stop"
      (case (dawarich/client:entry-mode entry)
        [("driving") "Drive"]
        [("walking") "Walk"]
        [("running") "Run"]
        [("cycling") "Cycle"]
        [("bus") "Bus"]
        [("train") "Train"]
        [("flying") "Flight"]
        [("boat") "Boat"]
        [("motorcycle") "Motorcycle"]
        [("stationary") "Stayed"]
        [else "Trip"])))

(define (%what p entry)
  (cond
    [(eq? (dawarich/client:entry-kind entry) 'stop) (or (dawarich/client:entry-name entry) "Unnamed place")]
    [(> (dawarich/client:entry-distance entry) 0)
     (%distance (dawarich/client:entry-distance entry) (dawarich/client:day-unit (%page-day p)))]
    [else ""]))

;; As Dawarich's own page does, a trip mostly spent standing shows the time
;; spent moving.
(define (%duration entry)
  (let ([whole (dawarich/client:entry-seconds entry)]
        [moving (dawarich/client:entry-moving-seconds entry)])
    (if (and moving (< 0 moving (* whole 4/5)))
        (string-append (%long moving) " moving")
        (%long whole))))

(define (%since entry)
  (let ([since (dawarich/client:entry-since entry)])
    (and since (format-date-time "since %-d %B" (iso8601->plain-date since)))))

(define (%row p entry)
  (let ([since (%since entry)])
    (haml (:div.dawarich-row
            (:span.dawarich-time (%time (dawarich/client:entry-start entry)))
            (:span.dawarich-kind (%kind entry))
            (:span.dawarich-what (:span (%what p entry)) (when since (:small.dawarich-aside since))
              (when (dawarich/client:entry-doubted? entry) (:small.dawarich-aside "low confidence")))
            (:span.dawarich-long (%duration entry))))))

(define (%summary day)
  (let ([stops (length (filter (lambda (e) (eq? (dawarich/client:entry-kind e) 'stop)) (dawarich/client:day-entries day)))]
        [distance (dawarich/client:day-distance day)])
    (cond
      [(null? (dawarich/client:day-entries day)) ""]
      [else (format "~a~a ~a"
              (if distance (string-append (%distance distance (dawarich/client:day-unit day)) "  ·  ") "")
              stops (if (= stops 1) "stop" "stops"))])))

(define (%set-text! b node text)
  (buffers:reconcile! b node (if (string=? text "") '() (list text))))

(define (%show-head! p note)
  (let ([b (%page-buffer p)] [date (%page-date p)] [day (%page-day p)])
    (%set-text! b (%head-part b 0) (if date (format-date-time "%A %-d %B %Y" date) "Dawarich"))
    (%set-text! b (%head-part b 1) (if day (%summary day) ""))
    (%set-text! b (%note-node b) note)))

(define (%has-place? p i)
  (let ([entry (list-ref (%entries p) i)])
    (or (dawarich/client:entry-position entry) (vector-ref (%page-tracks p) i))))

(define (%show-map! p chosen)
  "Draws the entry numbered CHOSEN of the day on the map, or every entry when CHOSEN is #f."
  (let* ([b (%page-buffer p)]
         [m (%page-map p)]
         [all (%entries p)]
         [numbers (if chosen (list chosen) (iota (length all)))]
         [tracks (filter values (map (lambda (i) (vector-ref (%page-tracks p) i)) numbers))]
         [points (fold-right
                   (lambda (i points)
                     (let ([position (dawarich/client:entry-position (list-ref all i))])
                       (if position (cons (list (car position) (cdr position) "") points) points)))
                   '() numbers)])
    (map:set-points! m points)
    (map:set-tracks! m tracks)
    (buffers:reconcile! b (%map-node b) (if (and (null? tracks) (null? points)) '() (list (map:atom m))))))

(define (%show-only! p i)
  (cond
    [(%has-place? p i) (%show-map! p i)]
    [(eq? (dawarich/client:entry-kind (list-ref (%entries p) i)) 'stop)
     (ask:message "Dawarich has no position for this stop")]
    [else (ask:message "Dawarich has no line for this trip")]))

(define (%show! p note)
  "Draws PAGE's day, or nothing when it has none, under NOTE."
  (let* ([b (%page-buffer p)]
         [entries (list->vector (%entries p))]
         [unit (and (%page-day p) (dawarich/client:day-unit (%page-day p)))])
    (when unit
      (buffers:with-buffer b (options:set-local! map:units (if (equal? unit "mi") 'imperial 'metric))))
    (%show-head! p note)
    (%show-map! p #f)
    (ui:set-rows! b (%list-node b) (vector-length entries)
      (lambda (i) (%row p (vector-ref entries i)))
      (lambda (i) (%show-only! p i)))
    (when (> (vector-length entries) 0)
      (for-each (lambda (view) (ui:select-row! (%list-node b) view 0)) (views:showing b)))))

(define (%tracks day)
  (list->vector
    (map (lambda (entry)
           (let ([line (filter pair? (dawarich/client:entry-line entry))])
             (and (pair? line) (map:track line))))
      (dawarich/client:day-entries day))))

(define (%fetch address key request)
  "Returns the date REQUEST names, its day and the day's tracks. Waits, so call it off the main thread."
  (let* ([date (case request
                 [(today) (dawarich/client:today address key)]
                 [(latest) (or (dawarich/client:latest-date address key) (dawarich/client:today address key))]
                 [else request])]
         [day (dawarich/client:fetch-day address key date)])
    (values date day (%tracks day))))

(define (%failure-note c)
  (cond
    [(not (dawarich/client:failure? c)) "The day could not be read; *Messages* says why"]
    [(eq? (dawarich/client:failure-kind c) 'refused)
     (string-append (condition-message c)
       (if (key)
           (format ". Put another in ~a, then g" (cadr (key)))
           ". M-x dawarich:set-account takes another"))]
    [else (string-append (condition-message c) ". g asks again")]))

(define (%load! p request)
  (%page-asked-set! p (+ (%page-asked p) 1))
  (%page-request-set! p request)
  (%page-date-set! p (and (not (symbol? request)) request))
  (%page-day-set! p #f)
  (%page-tracks-set! p (vector))
  (%show! p "Asking Dawarich…")
  (let ([asked (%page-asked p)])
    (define (current?) (and (= asked (%page-asked p)) (buffers:live? (%page-buffer p))))
    (call-as-owner %self
      (lambda ()
        (spawn-task
          (lambda (restore)
            (guard (c [(not (warning-only? c))
                       (when (current?)
                         (%show! p (%failure-note c)))
                       (unless (dawarich/client:failure? c) (raise c))])
              (let*-values ([(address key) (%account)]
                            [(date day tracks) (%off-main (lambda () (%fetch address key request)))])
                (when (current?)
                  (%page-date-set! p date)
                  (%page-day-set! p day)
                  (%page-tracks-set! p tracks)
                  (%show! p (if (null? (dawarich/client:day-entries day)) "Nothing recorded on this day" "")))))))))))

(define (%the-page who)
  (unless (and %shown (buffers:live? (%page-buffer %shown)) (eq? (%page-buffer %shown) (views:buffer (views:command-view who))))
    (errorf who "this is not Dawarich's page"))
  %shown)

(define (%open)
  "Returns the page, made if there is none."
  (unless (and %shown (buffers:live? (%page-buffer %shown)))
    (call-as-owner %self
      (lambda ()
        (let ([b (buffers:make (buffers:free-name "*Dawarich*")
                   (%root '()
                     (%head '() (%date '()) (%total '()))
                     (%bar '()
                       (previous-button '() "◀ Previous") " " (next-button '() "Next ▶") " "
                       (today-button '() "Today") " " (date-button '() "Date…") " "
                       (whole-button '() "Whole day") " " (in-button '() "+") " " (out-button '() "−") " "
                       (reload-button '() "Reload"))
                     (%map-place '())
                     (%note '())
                     (ui:list '())))])
          (buffers:set-silent! b #t)
          (modes:set-major-mode mode b)
          (buffers:set-read-only! b #t)
          (buffers:with-buffer b
            (options:set-local! views:cursor-visible #f views:hand-scroll-moves-point #f views:position-description #f
              views:scroll-margin 0))
          (set! %shown (%make-page b (map:make b) #f 'latest 0 #f (vector)))))))
  %shown)

(commands:define-command (dawarich)
  "Shows the latest day with a trip from Dawarich, asking for its address and API key the first time unless the options give them."
  (when (or (%configured?)
            (let-values ([(address key) (dawarich/account:saved-account)]) address)
            (%ask-account))
    (let* ([p (%open)] [b (%page-buffer p)] [shown (layout:reuse-view b)])
      (if shown (layout:select! shown) (layout:switch-to-buffer b))
      (%load! p 'latest))))

(commands:define-command (set-account)
  "Asks for Dawarich's address and API key again, and keeps them when Dawarich takes the key."
  (cond
    [(%configured?) (ask:message "Your configuration gives the account, in dawarich:address and dawarich:key")]
    [(and (%ask-account) %shown (buffers:live? (%page-buffer %shown)))
     (%load! %shown (%page-request %shown))]))

(define (%move-day! who days)
  (let* ([p (%the-page who)] [date (%page-date p)])
    (cond
      [(not date) (ask:message "No day is shown yet")]
      [(< days 0) (%load! p (plain-date-subtract date (span [days (- days)])))]
      [else (%load! p (plain-date-add date (span [days days])))])))

(commands:define-command (next-day [n (commands:prefix-number)])
  "Shows the day N days later."
  (%move-day! 'dawarich:next-day n))

(commands:define-command (previous-day [n (commands:prefix-number)])
  "Shows the day N days earlier."
  (%move-day! 'dawarich:previous-day (- n)))

(commands:define-command (today)
  "Shows today, in Dawarich's time zone."
  (%load! (%the-page 'dawarich:today) 'today))

(commands:define-command (goto-date)
  "Shows the day of a date typed as 2026-06-18."
  (let* ([p (%the-page 'dawarich:goto-date)]
         [text (%trimmed (ask:line "Date (YYYY-MM-DD): "))]
         [date (and (= (string-length text) 10) (iso8601->plain-date text))])
    (if date
        (%load! p date)
        (ask:message (format "~a is not a date such as 2026-06-18" text)))))

(define (%step-row! who n)
  (let* ([p (%the-page who)]
         [view (views:command-view who)]
         [rows (%list-node (%page-buffer p))]
         [at (ui:selected-row rows view)]
         [count (length (%entries p))])
    (when (> count 0)
      (ui:select-row! rows view (if at (max 0 (min (- count 1) (+ at n))) 0)))))

(commands:define-command (next-row [n (commands:prefix-number)])
  "Moves to the next stop or trip."
  (%step-row! 'dawarich:next-row n))

(commands:define-command (previous-row [n (commands:prefix-number)])
  "Moves to the previous stop or trip."
  (%step-row! 'dawarich:previous-row (- n)))

(commands:define-command (whole-day)
  "Shows the whole day on the map."
  (%show-map! (%the-page 'dawarich:whole-day) #f))

(commands:define-command (reload)
  "Asks Dawarich for the day again."
  (let ([p (%the-page 'dawarich:reload)])
    (%load! p (or (%page-date p) (%page-request p)))))

(ui:define-button previous-button previous-day)
(ui:define-button next-button next-day)
(ui:define-button today-button today)
(ui:define-button date-button goto-date)
(ui:define-button whole-button whole-day)
(ui:define-button in-button map:zoom-in)
(ui:define-button out-button map:zoom-out)
(ui:define-button reload-button reload)

(define (%draw-root node view) (haml (:div.dawarich-page (views:draw-children view node))))
(define (%draw-head node view) (haml (:div.dawarich-head (views:draw-children view node))))
(define (%draw-date node view) (haml (:span.dawarich-date (views:draw-children view node))))
(define (%draw-total node view) (haml (:span.dawarich-total (views:draw-children view node))))
(define (%draw-bar node view) (haml (:div.dawarich-bar (views:draw-children view node))))
(define (%draw-map-place node view) (haml (:div.dawarich-map (views:draw-children view node))))
(define (%draw-note node view) (haml (:div.dawarich-note (views:draw-children view node))))

(buffers:define-kind %root (content nodes) (draw %draw-root))
(buffers:define-kind %head (content nodes) (draw %draw-head))
(buffers:define-kind %date (draw %draw-date))
(buffers:define-kind %total (draw %draw-total))
(buffers:define-kind %bar (draw %draw-bar))
(buffers:define-kind %map-place (content nodes) (draw %draw-map-place))
(buffers:define-kind %note (draw %draw-note))

(keys:bind! keymap "f" next-day)
(keys:bind! keymap "b" previous-day)
(keys:bind! keymap "." today)
(keys:bind! keymap "j" goto-date)
(keys:bind! keymap "n" next-row)
(keys:bind! keymap "p" previous-row)
(keys:bind! keymap "0" whole-day)
(keys:bind! keymap "+" map:zoom-in)
(keys:bind! keymap "-" map:zoom-out)
(keys:bind! keymap "g" reload)

(tables:set! web:stylesheets 'dawarich "dawarich/page.css")

(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list dawarich set-account))
(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list next-day previous-day today goto-date next-row previous-row whole-day reload))
