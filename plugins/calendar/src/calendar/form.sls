#!tuna
(plugin (calendar form))
(import (calendar screen) (calendar store) (calendar grid) (calendar words) (calendar text) (calendar event) (calendar merge)
        (calendar confirm) (calendar page)
        (buffers) (document) (views) (modes) (layout) (text) (commands) (undo) (completion) (minibuffer) (saved) (hooks)
        (options) (ask) (tables) (keys) (web) (haml)
        (only (datetime) current-instant instant->zoned-date-time instant-add instant-seconds zoned-date-time-instant
              zoned-date-time-time-zone plain-date? plain-date-add plain-date=? plain-date<? plain-date-until span span-days
              zoned-date-time-hour zoned-date-time-minute zoned-date-time->plain-date make-plain-date-time
              plain-date-time->zoned-date-time plain-date-year plain-date-month plain-date-day plain-date-weekday
              time-zone time-zone-name zoned-date-time-with-time-zone))

(options:define-option duration 60 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "The minutes an event lasts when only its start is given.")

(options:define-option default "" string?
  "The name of the calendar new events go into before one has been used; empty for a calendar of a server.")

(saved:define-saved line-history '() (lambda (v) (and (list? v) (for-all string? v))))

(saved:define-saved last-calendar #f (lambda (v) (or (not v) (fixnum? v))))

(define (%days n) (span [days n]))

(define (%now) (instant->zoned-date-time (current-instant) (calendar/store:shown-zone)))

(define (%today) (zoned-date-time->plain-date (%now)))

(define (%writable) (filter calendar/store:calendar-writable? (calendar/store:calendars)))

;; Two accounts can each have a calendar of one name.
(define (%calendar-name calendar)
  (let ([name (calendar/store:calendar-name calendar)])
    (if (exists (lambda (c) (and (not (eqv? (calendar/store:calendar-id c) (calendar/store:calendar-id calendar)))
                                 (string-ci=? name (calendar/store:calendar-name c))))
          (%writable))
        (format "~a of ~a" name
          (calendar/store:account-name (calendar/store:account (calendar/store:calendar-account calendar))))
        name)))

(define (%calendar-named name)
  (find (lambda (c) (string-ci=? name (%calendar-name c))) (%writable)))

(define (%new-calendar)
  "Returns the calendar a new event goes into."
  (let ([open (remp calendar/store:calendar-hidden? (%writable))])
    (or (find (lambda (c) (and (eqv? (calendar/store:calendar-id c) (last-calendar)) (not (calendar/store:calendar-local? c)))) open)
        (find (lambda (c) (string-ci=? (default) (%calendar-name c))) open)
        (calendar/store:default-calendar))))

(define (%used! calendar) (saved:set! last-calendar (calendar/store:calendar-id calendar)))

;;; The line

(define %prompt #f)
(define %move-prompt #f)
;; The days and times of an event that names none: those dragged, or the date
;; at point.
(define %first #f)
(define %last #f)
(define %times #f)
(define %dragged? #f)

(tables:define-table prompt-keymap "Keys in the prompt of a new event's line.")

(define (%read text)
  (let ([now (%now)])
    (calendar/words:read-line text (zoned-date-time->plain-date now)
      (+ (* 60 (zoned-date-time-hour now)) (zoned-date-time-minute now))
      %first %last %times (calendar/text:clock) (duration) (map %calendar-name (%writable)))))

(define (%line-calendar line)
  (or (and (calendar/words:line-calendar line) (%calendar-named (calendar/words:line-calendar line)))
      (%new-calendar)))

(define (%last-day line) (span-days (plain-date-until (calendar/words:line-first line) (calendar/words:line-last line))))

(define (%when first last start end)
    (cond
      [(and (not start) (plain-date=? first last)) (calendar/text:short-day first)]
      [(not start) (string-append (calendar/text:short-day first) " – " (calendar/text:short-day last))]
      [(< end 1440) (string-append (calendar/text:short-day first) ", " (calendar/text:range start end))]
      [else (string-append (calendar/text:short-day first) " " (calendar/text:time start) " – "
              (calendar/text:short-day (plain-date-add first (%days (div end 1440)))) " " (calendar/text:time end))]))

(define (%line-when line)
  (%when (calendar/words:line-first line) (calendar/words:line-last line)
    (calendar/words:line-start line) (calendar/words:line-end line)))

(define (%said-title title) (if (string=? "" title) "(No title)" title))

(define (%repeat-said repeat)
  (if repeat (string-append ", " (calendar/text:repeat repeat (plain-date-year (%today)))) ""))

(define (%describe line)
  (string-append (%said-title (calendar/words:line-title line)) " · " (%line-when line)
    (%repeat-said (calendar/words:line-repeat line))
    (if (string=? "" (calendar/words:line-place line)) "" (string-append " · at " (calendar/words:line-place line)))
    " · " (%calendar-name (%line-calendar line))
    (cond
      [(calendar/words:line-unread line)
       => (lambda (unread) (string-append " · " unread " is no repeat, so it stays in the title · RET saves"))]
      [else " · RET saves"])))

(define (%ghost line)
  (let ([start (calendar/words:line-start line)])
    (calendar/grid:make-ghost (calendar/words:line-first line) start
      (if start (calendar/words:line-end line) (+ 1 (%last-day line)))
      (%said-title (calendar/words:line-title line)) (calendar/store:calendar-color (%line-calendar line)) #f)))

(define (%slot-ghost)
  (let ([line (%read "")])
    (calendar/grid:make-ghost %first (and %times (car %times))
      (if %times (cdr %times) (+ 1 (%last-day line)))
      "New event" (calendar/store:calendar-color (%line-calendar line)) #f)))

(define (%preview! prompt)
  (let ([text (minibuffer:input prompt)])
    (if (string=? "" text)
        ;; A dragged block stays until words say otherwise.
        (calendar/screen:set-ghost! (and %dragged? (%slot-ghost)))
        (let ([line (%read text)])
          (calendar/screen:set-ghost! (%ghost line))
          (minibuffer:message! prompt (%describe line))))))

(define (%input-changed prompt)
  (cond
    [(eq? prompt %prompt) (%preview! prompt)]
    [(and %move-prompt (eq? prompt (car %move-prompt)))
     (minibuffer:message! prompt ((cdr %move-prompt) (minibuffer:input prompt)))]))

;; A hook, since a winder on the main thread runs at each pause too.
(define (%ended prompt)
  (when (and %move-prompt (eq? prompt (car %move-prompt))) (set! %move-prompt #f))
  (when (eq? prompt %prompt)
    (set! %prompt #f)
    (calendar/screen:set-ghost! #f)))

(define (%times-of first last start end)
  "Returns the start and end that the dates FIRST and LAST and the minutes START and END from FIRST give, in the shown zone, and the start that the clocks skip, or #f."
  (if start
      (let-values ([(from skipped?) (calendar/store:moment first start)])
        (let-values ([(to end-skipped?) (calendar/store:moment first end)])
          ;; A start that moved on may pass its end.
          (let ([to (if (< (%seconds from) (%seconds to)) to (%add-minutes from (- end start)))])
            (values from to (and skipped? from)))))
      (values first (plain-date-add last (%days 1)) #f)))

(define (%seconds moment) (instant-seconds (zoned-date-time-instant moment)))

(define (%add-minutes moment minutes)
  (instant->zoned-date-time (instant-add (zoned-date-time-instant moment) (span [minutes minutes]))
    (zoned-date-time-time-zone moment)))

(define (%add-data calendar uid title place from to notes repeat)
  "Returns the iCalendar data of a new event of TITLE, at PLACE, from FROM to TO, with NOTES and repeating as REPEAT, a repeat or #f, its calendars those of CALENDAR."
  (let ([calendars (calendar/event:new uid (current-instant) title place from to)])
    (calendar/event:text
      (if (or repeat (not (string=? "" notes)))
          (calendar/event:edit (calendar/event:parse (calendar/event:text calendars)) "" 'all
            (calendar/event:make-change #f #f (and (not (string=? "" notes)) notes) #f #f #f repeat)
            (current-instant) (calendar/store:calendar-addresses calendar))
          calendars))))

(define (%add-line! line)
  (let ([calendar (%line-calendar line)] [start (calendar/words:line-start line)] [first (calendar/words:line-first line)])
    (let-values ([(from to skipped)
                  (%times-of first (calendar/words:line-last line) start (calendar/words:line-end line))])
      (let ([ref (calendar/store:add! (calendar/store:calendar-id calendar)
                   (%add-data calendar (calendar/event:new-uid) (calendar/words:line-title line) (calendar/words:line-place line)
                     from to "" (calendar/words:line-repeat line)))])
        (%used! calendar)
        (values ref
          (string-append "Added " (%said-title (calendar/words:line-title line)) ", " (%line-when line)
            (%repeat-said (calendar/words:line-repeat line))
            (if skipped
                (string-append ". " (calendar/text:time start) " does not exist that day, so it starts at "
                  (calendar/text:time (+ (* 60 (zoned-date-time-hour skipped)) (zoned-date-time-minute skipped))))
                "")))))))

(define (as-form!)
  "Ends the prompt of a new event's line, to open the form with what it says."
  (let ([prompt (minibuffer:current-prompt)])
    (when (eq? prompt %prompt)
      (minibuffer:exit! prompt (list (minibuffer:input prompt))))))

(define (quick! first last times dragged?)
  "Reads a new event from one line and adds it. A line that names no day takes the days from FIRST to LAST, and one that names no time TIMES, the pair of its start and end in minutes, or #f for whole days. DRAGGED? says those were chosen on the grid, which the prompt then says, its ghost standing before a word is typed. Returns the ref, the first date and what was done, or #f three times when nothing was typed."
  (set! %first first)
  (set! %last last)
  (set! %times times)
  (set! %dragged? dragged?)
  (let ([text (minibuffer:call-with-setup
                (lambda (prompt)
                  (set! %prompt prompt)
                  (minibuffer:add-keymap! prompt prompt-keymap)
                  (when dragged? (calendar/screen:set-ghost! (%slot-ghost))))
                (lambda ()
                  (minibuffer:read
                    (if dragged?
                        (string-append "New event, "
                          (%when first last (and times (car times)) (and times (cdr times))) ": ")
                        "New event: ")
                    line-history)))])
    (cond
      [(pair? text)
       (%new-from-line! (%read (car text)) (car text))
       (values #f #f #f)]
      [(string=? "" text) (values #f #f #f)]
      [else
       (let ([line (%read text)])
         (let-values ([(ref said) (%add-line! line)])
           (values ref (calendar/words:line-first line) said)))])))

;;; The form

(define %labels '("Title" "When" "Where" "Calendar" "Repeat" "Zone"))

;; The buffer's text is the form: a line a field, a blank line and the notes.
(define-record-type (%form %make-form %form?)
  (sealed #t)
  (fields
    kind                              ; new, edit or duplicate
    ref                               ; of the event edited or duplicated
    (mutable seen)                    ; its data, as this form was made from it
    originals                         ; each field's text as written here
    first                             ; the date the event now starts on
    start                             ; its start minute, or #f for whole days
    length                            ; minutes, or days for whole days
    zone                              ; the zone it is written in, or #f
    calendar                          ; the calendar it is in, or goes into
    (mutable version)                 ; the buffer's version the echoes are of
    (mutable asked)))                 ; changed or gone, once said

(define %forms (make-weak-eq-hashtable))

(tables:define-table keymap "Keys in the form of an event.")
(tables:define-table button-keymap "Clicks on a button of the form.")
(hooks:define-hook mode-hook "Called in each form when its mode is set.")

(modes:define-major-mode mode (parent text:mode) (lighter "Event") (keymap keymap) (hook mode-hook) (plugin-only #t))

(buffers:define-layer %labelled (read-only))
;; The first label has no line break before it to refuse what is typed there.
(buffers:define-layer %first-labelled (read-only) (sticky before))
(buffers:define-layer %echoed (priority 10))

(define (%draw-echo node view)
  (haml (:span.calendar-echo ([data-level (document:node-attribute node 'level "")])
          (:span.calendar-echo-text (document:node-attribute node 'text "")))))

(buffers:define-kind %echo (content atom) (inline) (text (lambda (node) "")) (draw %draw-echo))

(define (%draw-buttons node view)
  (haml (:span.calendar-form-buttons
          (:button.ui-button ([type "button"] [tabindex "-1"] [data-tuna-at (views:keymap-mark button-keymap "save")])
            "Save  C-c C-c")
          (:button.ui-button ([type "button"] [tabindex "-1"] [data-tuna-at (views:keymap-mark button-keymap "discard")])
            "Discard  C-c C-k"))))

(buffers:define-kind %form-buttons (content atom) (inline) (text (lambda (node) "")) (draw %draw-buttons))

;; The value of a field starts in this column.
(define %column 10)

(define (%label name)
  (string-append name ":" (make-string (- %column (string-length name) 1) #\space)))

(define (%text-of originals notes)
  (string-append
    (fold-left (lambda (text name) (string-append text (%label name) (cdr (assoc name originals)) "\n")) "" %labels)
    "\n" notes "\n"))

(define (%lines text)
  (let loop ([i 0] [start 0] [out '()])
    (cond
      [(= i (string-length text)) (reverse (cons (cons start (substring text start i)) out))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (cons start (substring text start i)) out))]
      [else (loop (+ i 1) start out)])))

(define (%trimmed text)
  (let* ([n (string-length text)]
         [from (let loop ([i 0]) (if (and (< i n) (char-whitespace? (string-ref text i))) (loop (+ i 1)) i))]
         [to (let loop ([i n]) (if (and (> i from) (char-whitespace? (string-ref text (- i 1)))) (loop (- i 1)) i))])
    (substring text from to)))

(define (%body buffer)
  (let ([doc (buffers:document buffer)])
    (document:text doc 1 (- (document:length doc) 1))))

(define (%parse text)
  "Returns the fields of the form TEXT, each a list of its name, its value and the offsets of the value, the notes, and the offset of a line that is no field, or #f."
  (let loop ([lines (%lines text)] [fields '()] [seen '()])
    (if (null? lines)
        (values (reverse fields) "" #f)
        (let ([at (car (car lines))] [line (cdr (car lines))])
          (if (string=? "" line)
              (values (reverse fields)
                (let ([from (+ at 1)])
                  (if (< from (string-length text)) (substring text from (string-length text)) ""))
                #f)
              (let ([name (find (lambda (name)
                                  (let ([n (+ 1 (string-length name))])
                                    (and (>= (string-length line) n)
                                         (string-ci=? (string-append name ":") (substring line 0 n)))))
                            %labels)])
                (if (or (not name) (member name seen))
                    (values (reverse fields) "" at)
                    (let* ([from (+ 1 (string-length name))] [rest (substring line from (string-length line))])
                      (loop (cdr lines)
                        (cons (list name (%trimmed rest) (+ at from) (+ at (string-length line))) fields)
                        (cons name seen))))))))))

(define (%value fields name)
  (cond [(assoc name fields) => cadr] [else #f]))

(define (%minute time) (+ (* 60 (zoned-date-time-hour time)) (zoned-date-time-minute time)))

(define (%wall-in date minute zone)
  (let* ([day (plain-date-add date (%days (div minute 1440)))] [minute (mod minute 1440)])
    (plain-date-time->zoned-date-time
      (make-plain-date-time (plain-date-year day) (plain-date-month day) (plain-date-day day) (div minute 60) (mod minute 60))
      zone)))

(define (%zone-named name)
  "Returns the name of the time zone NAME says, a name the computer knows or the city one is named for, or #f."
  (cond
    [(calendar/event:known-zone name) name]
    [else
     (let* ([wanted (list->string (map (lambda (c) (if (char=? c #\space) #\_ (char-downcase c))) (string->list name)))]
            [found (filter (lambda (zone)
                             (let ([n (string-length zone)] [m (string-length wanted)])
                               (and (> n m) (char=? #\/ (string-ref zone (- n m 1)))
                                    (string-ci=? wanted (substring zone (- n m) n)))))
                     (%zone-names))])
       (and (= (length found) 1) (car found)))]))

(define %zones-read #f)

(define (%zone-names)
  (unless %zones-read
    (set! %zones-read
      (guard (c [(i/o-error? c) '("UTC")])
        (call-with-input-file "/usr/share/zoneinfo/zone.tab"
          (lambda (port)
            (let loop ([names '("UTC")])
              (let ([line (get-line port)])
                (cond
                  [(eof-object? line) (reverse names)]
                  [(or (string=? line "") (char=? #\# (string-ref line 0))) (loop names)]
                  [else
                   (let* ([tab (lambda (from) (let loop ([i from]) (cond [(= i (string-length line)) i] [(char=? #\tab (string-ref line i)) i] [else (loop (+ i 1))])))]
                          [a (tab 0)] [b (tab (+ a 1))] [c (tab (+ b 1))])
                     (loop (cons (substring line (+ b 1) c) names)))])))))))) 
  %zones-read)

;;; What a form says

;; What the text of a form's fields comes to: a list of the changes each
;; field made, and what each echo says, or what a field cannot be read as.
(define-record-type (%reading %make-reading %reading?)
  (sealed #t)
  (fields title place notes start end zone repeat calendar ghost echoes errors))

(define (%date-words date) (calendar/text:day-with-year date))

(define (%here from to zone)
  (let ([shown (calendar/store:shown-zone)])
    (let ([a (zoned-date-time-with-time-zone from shown)] [b (zoned-date-time-with-time-zone to shown)])
      (if (= (%minute a) (%minute from))
          ""
          (string-append " (" (calendar/text:range (%minute a) (%minute b)) " here)")))))

(define (%timed-words from to)
  (let ([first (zoned-date-time->plain-date from)] [last (zoned-date-time->plain-date to)])
    (if (plain-date=? first last)
        (string-append (%date-words first) ", " (calendar/text:time (%minute from)) " to " (calendar/text:time (%minute to))
          ", " (calendar/text:duration (div (- (%seconds to) (%seconds from)) 60)))
        (string-append (%date-words first) " " (calendar/text:time (%minute from)) " to " (%date-words last) " "
          (calendar/text:time (%minute to)) ", " (calendar/text:duration (div (- (%seconds to) (%seconds from)) 60))))))

(define (%whole-words first last)
  (if (plain-date=? first last)
      (string-append (%date-words first) ", all day")
      (format "~a to ~a, ~a days" (%date-words first) (%date-words last) (+ 1 (span-days (plain-date-until first last))))))

(define (%has-words text words)
  (let loop ([i 0])
    (and (<= (+ i (string-length words)) (string-length text))
         (or (string-ci=? words (substring text i (+ i (string-length words)))) (loop (+ i 1))))))

(define (%when-read form text zone date)
  "Returns the start and end, plain dates or zoned date-times, TEXT of a When line gives, what it says in words, and why it cannot be read."
  (let-values ([(when why) (calendar/words:read-when text (%today) date (calendar/text:clock))])
    (if (not when)
        (values #f #f #f why)
        (let* ([first (calendar/words:when-first when)] [last (calendar/words:when-last when)]
               [original (cdr (assoc "When" (%form-originals form)))]
               [dropped-all-day? (and (%has-words original "all day") (not (%has-words text "all day"))
                                      (not (calendar/words:when-start when)) (plain-date=? first (%form-first form)))]
               [start (cond [dropped-all-day? (* 9 60)] [else (calendar/words:when-start when)])])
          (if (not start)
              (values first (plain-date-add last (%days 1))
                (string-append (%whole-words first last) (if (%form-start form) "; the hours are dropped" ""))
                #f)
              (let* ([end (cond
                            [(calendar/words:when-end when)]
                            [dropped-all-day? (* 10 60)]
                            [(and (eq? (%form-kind form) 'new) (not (%form-start form))) (+ start (duration))]
                            [(%form-start form) (+ start (%form-length form))]
                            [else (+ start (duration))])]
                     [tz (if zone (time-zone zone) (calendar/store:shown-zone))]
                     [from (%wall-in first start tz)] [to (%wall-in first end tz)]
                     [to (if (< (%seconds from) (%seconds to)) to (%add-minutes from (- end start)))]
                     [asked (mod start 1440)])
                (values from to
                  (string-append (%timed-words from to) (%here from to zone)
                    (if (= asked (%minute from)) ""
                        (string-append "; " (calendar/text:time asked) " does not exist that day"))
                    (if dropped-all-day? "; all day was removed: write it to keep it" ""))
                  #f)))))))

(define (%read-form form)
  "Returns the reading of the text of the form FORM, whose buffer is BUFFER."
  (let ([buffer (%buffer-of form)])
    (let-values ([(fields notes stray) (%parse (%body buffer))])
      (let* ([originals (%form-originals form)]
             [errors '()] [echoes '()]
             [fail! (lambda (name text) (set! errors (cons (cons name text) errors)))]
             [echo! (lambda (name text) (set! echoes (cons (cons name text) echoes)))]
             [value (lambda (name) (or (%value fields name) (cdr (assoc name originals))))]
             [changed? (lambda (name) (not (string=? (value name) (cdr (assoc name originals)))))]
             [new? (eq? (%form-kind form) 'new)])
        (when stray (fail! stray "This line is no field; a blank line ends the fields"))
        (let* (;; The zone typed times are in.
               [zone-text (value "Zone")]
               [zone (cond
                       [(string=? zone-text "") (%form-zone form)]
                       [(and (not (changed? "Zone")) (%form-zone form)) (%form-zone form)]
                       [(%zone-named zone-text)]
                       [else (fail! "Zone" (string-append "No time zone of that name: " zone-text)) (%form-zone form)])]
               [zone (and zone (calendar/event:known-zone zone) zone)]
               [when-text (value "When")]
               [when? (or new? (changed? "When"))])
          (when (and (changed? "Zone") (not (string=? "" zone-text)) zone (not (string=? zone zone-text)))
            (echo! "Zone" zone))
          (let-values ([(start end words why) (%when-read form when-text zone (%form-first form))])
            (cond
              [why (fail! "When" why)]
              [else (echo! "When" words)])
            (let* ([date (cond [(plain-date? start) start] [start (zoned-date-time->plain-date start)] [else (%form-first form)])]
                   [repeat-text (value "Repeat")]
                   [repeat (cond
                             [(or new? (changed? "Repeat"))
                              (let ([read (calendar/words:read-repeat repeat-text date)])
                                (unless read (fail! "Repeat" (string-append "Not a repeat: " repeat-text)))
                                read)]
                             [else #f])]
                   [calendar-text (value "Calendar")]
                   [calendar (cond
                               [(changed? "Calendar")
                                (or (%calendar-named calendar-text)
                                    (begin (fail! "Calendar" (string-append "No calendar of that name takes changes: " calendar-text)) #f))]
                               [new? (%form-calendar form)]
                               [else #f])])
              (when (and repeat (not (eq? repeat 'never)))
                (echo! "Repeat" (%repeat-words repeat date)))
              (%make-reading
                (and (changed? "Title") (value "Title"))
                (and (changed? "Where") (value "Where"))
                (and (not (string=? (%trimmed notes) (%trimmed (cdr (assoc "Notes" originals))))) (%trimmed notes))
                (and when? (not why) start)
                (and when? (not why) end)
                (and (changed? "Zone") zone)
                repeat
                calendar
                (and (not why)
                     (%make-form-ghost form (value "Title") (or calendar (%form-calendar form)) start end))
                (reverse echoes)
                (reverse errors)))))))))

(define (%repeat-words repeat date)
  (let ([first (calendar/words:first-on-rule repeat date)])
    (string-append (calendar/text:repeat repeat (plain-date-year date))
      (if (plain-date=? first date) "" (string-append "; starts " (calendar/text:short-day first))))))

(define (%make-form-ghost form title calendar start end)
  (let ([origin (and (eq? (%form-kind form) 'edit) (%form-ref form))]
        [color (calendar/store:calendar-color calendar)]
        [title (%said-title title)])
    (if (plain-date? start)
        (calendar/grid:make-ghost start #f (span-days (plain-date-until start end)) title color origin)
        (let* ([shown (calendar/store:shown-zone)]
               [a (zoned-date-time-with-time-zone start shown)] [minute (%minute a)])
          (calendar/grid:make-ghost (zoned-date-time->plain-date a) minute
            (+ minute (max 15 (div (- (%seconds end) (%seconds start)) 60))) title color origin)))))

;;; Echoes

(define %buffers-by-form (make-weak-eq-hashtable))

(define (%buffer-of form) (eq-hashtable-ref %buffers-by-form form #f))

;; Where each field's line ends, in the buffer's positions.
(define (%field-ends buffer)
  (let-values ([(fields notes stray) (%parse (%body buffer))])
    (values (map (lambda (f) (list (car f) (+ 1 (caddr f)) (+ 1 (cadddr f)))) fields)
      (and stray (+ 1 stray)))))

(define (%echo-datum text level) (%echo (list (cons 'text text) (cons 'level level))))

(define (%spans form reading)
  (let-values ([(ends stray) (%field-ends (%buffer-of form))])
    (let* ([errors (%reading-errors reading)]
           [echoes (%reading-echoes reading)]
           [field-spans
            (apply append
              (map (lambda (field)
                     (let* ([name (car field)] [from (cadr field)] [to (caddr field)]
                            [error (assoc name errors)]
                            [echo (assoc name echoes)])
                       (append
                         (if (and error (< from to)) (list (list from to '((face . calendar.error)))) '())
                         (if (or error echo)
                             (list (list to to (list (cons 'after (%echo-datum (cdr (or error echo)) (if error "error" ""))))))
                             '()))))
                ends))]
           [stray-spans
            (let ([message (%stray-message errors)])
              (if (and stray message)
                  (let ([to (%line-end (%buffer-of form) stray)])
                    (list (list stray to (list (cons 'face 'calendar.error) (cons 'after (%echo-datum message "error"))))))
                  '()))])
      (append field-spans stray-spans))))

(define (%stray-message errors)
  (cond [(find (lambda (e) (number? (car e))) errors) => cdr] [else #f]))

(define (%line-end buffer at)
  (let ([doc (buffers:document buffer)])
    (let loop ([p at]) (if (or (= p (- (document:length doc) 1)) (eqv? (document:token doc p) #\newline)) p (loop (+ p 1))))))

(define (%echo! form)
  (let* ([buffer (%buffer-of form)] [reading (%read-form form)]
         [doc (buffers:document buffer)] [end (- (document:length doc) 1)]
         ;; Before the last line break, since a view draws nothing beside an
         ;; empty line at the very end.
         [buttons (max 1 (- end 1))]
         [spans (append (%spans form reading)
                  (list (list buttons buttons (list (cons 'after (%form-buttons '()))))))])
    (%form-version-set! form (buffers:version buffer))
    (buffers:set-spans! (buffers:layer buffer %echoed) 0 (document:length doc) spans)
    reading))

(define %ghosting #f)

(define (%show-ghost! form reading)
  (set! %ghosting form)
  (calendar/screen:set-ghost! (%reading-ghost reading)))

(define (%clear-ghost! form)
  (when (eq? form %ghosting)
    (set! %ghosting #f)
    (calendar/screen:set-ghost! #f)))

;; A ghost stands for what a form in sight would save over or add.
(define (%ghost-stands? form buffer)
  (and (pair? (views:showing buffer))
       (or (not (eq? (%form-kind form) 'edit))
           (let ([current (calendar/store:data (car (%form-ref form)))])
             (and current (%has? current (cdr (%form-ref form))))))))

;; After each batch a form typed in says again what it reads, and draws where
;; it would land, or no longer does.
(define (%after-batch ended)
  (vector-for-each
    (lambda (buffer)
      (let ([form (eq-hashtable-ref %forms buffer #f)])
        (when (and form (buffers:live? buffer))
          (guard (c [(not (or (cancelled? c) (warning-only? c))) (report c)])
            (let ([typed? (not (= (buffers:version buffer) (%form-version form)))])
              (cond
                [(not (%ghost-stands? form buffer))
                 (%clear-ghost! form)
                 (when typed? (%echo! form))]
                [(or typed? (not %ghosting)) (%show-ghost! form (%echo! form))]))))))
    (hashtable-keys %forms))
  (ended))

(define (%killed buffer)
  (let ([form (eq-hashtable-ref %forms buffer #f)])
    (when form
      (eq-hashtable-delete! %forms buffer)
      (%clear-ghost! form))))

;;; Opening

;; Each label is read-only, with the line break before it, so that no key
;; takes a field's name or joins two fields; so is the blank line.
(define (%protect! buffer text)
  (let ([length (document:length (buffers:document buffer))])
    (buffers:set-spans! (buffers:layer buffer %first-labelled) 0 length (list (%label-span 1 (+ 1 %column) 1)))
    (let loop ([lines (cdr (%lines text))] [spans '()])
      (let ([at (+ 1 (car (car lines)))] [line (cdr (car lines))])
        (if (string=? "" line)
            (buffers:set-spans! (buffers:layer buffer %labelled) 0 length
              (reverse (cons (%label-span (- at 1) (+ at 1) 'blank) spans)))
            (loop (cdr lines) (cons (%label-span (- at 1) (+ at %column) at) spans)))))))

;; Spans with one value that touch would join, and take the empty value
;; between them.
(define (%label-span from to id)
  (list from to (list (cons 'face 'calendar.label) (cons 'id id))))

(define (%open! form text name)
  (let ([buffer (buffers:make (buffers:free-name name) "")])
    (buffers:insert! buffer 1 text)
    (undo:forget! buffer)
    (modes:set-major-mode mode buffer)
    (eq-hashtable-set! %forms buffer form)
    (eq-hashtable-set! %buffers-by-form form buffer)
    (%protect! buffer text)
    (let ([shown (%display! buffer)])
      (layout:select! shown)
      (views:set-point! shown (+ 1 %column (string-length (cdr (assoc "Title" (%form-originals form)))))))
    (%show-ghost! form (%echo! form))
    buffer))

;; Beside the calendar, whose grid shows where it will land; from an event's
;; page, or in a narrow view, in that view's place.
(define (%display! buffer)
  (let* ([v (layout:selected-view)]
         [beside? (and (eq? (views:buffer v) (calendar/screen:buffer))
                       (not (calendar/screen:narrow? v (web:current-client))))])
    (layout:display-buffer buffer (if beside? layout:display-in-other-view layout:display-in-selected-view))))

(define (%originals title when where calendar repeat zone notes)
  (list (cons "Title" title) (cons "When" when) (cons "Where" where) (cons "Calendar" calendar) (cons "Repeat" repeat)
    (cons "Zone" zone) (cons "Notes" notes)))

(define (%existing-form form)
  (let ([found (find (lambda (buffer)
                       (let ([other (eq-hashtable-ref %forms buffer #f)])
                         (and other (buffers:live? buffer) (eq? (%form-kind other) (%form-kind form))
                              (equal? (%form-ref other) (%form-ref form)))))
                 (vector->list (hashtable-keys %forms)))])
    found))

(define (%new-form first last start end title where notes repeat calendar)
  (let* ([zone-name (time-zone-name (calendar/store:shown-zone))]
         [name (and zone-name (calendar/event:known-zone zone-name) zone-name)]
         [long (if start (- end start) (+ 1 (span-days (plain-date-until first last))))])
    (%make-form 'new #f #f
      (%originals title
        (string-append (calendar/text:when-field first last start (and start end)) (if start "" " all day"))
        where (%calendar-name calendar) (calendar/text:repeat-field (or repeat 'never)) (if start (or name "") "") notes)
      first start long (and start name) calendar -1 #f)))

(define (new! first last start end)
  "Opens the form of a new event from the date FIRST to LAST, its START and END the minutes from the start of FIRST, or #f for whole days."
  (calendar/store:open!)
  (let ([form (%new-form first last start end "" "" "" #f (%new-calendar))])
    (%open! form (%text-of (%form-originals form) "") "*new event*")
    (let ([v (layout:selected-view)])
      (views:set-point! v (+ 1 %column)))))

(define (%new-from-line! line text)
  (let* ([calendar (%line-calendar line)]
         [start (calendar/words:line-start line)]
         [form (%new-form (calendar/words:line-first line) (calendar/words:line-last line) start
                 (and start (calendar/words:line-end line))
                 (calendar/words:line-title line) (calendar/words:line-place line) ""
                 (calendar/words:line-repeat line) calendar)])
    (%open! form (%text-of (%form-originals form) "") "*new event*")))

(define (%when-of occurrence zone)
  "Returns the first date, start minute or #f, end minute or #f, last date and length of the OCCURRENCE, shown in ZONE."
  (let ([start (calendar/event:occurrence-start occurrence)] [end (calendar/event:occurrence-end occurrence)])
    (if (plain-date? start)
        (let ([last (plain-date-add end (%days -1))])
          (values start #f #f last (+ 1 (span-days (plain-date-until start last)))))
        (let* ([first (zoned-date-time->plain-date start)]
               [from (%minute start)]
               [to (+ (* 1440 (span-days (plain-date-until first (zoned-date-time->plain-date end)))) (%minute end))])
          (values first from to first (div (- (%seconds end) (%seconds start)) 60))))))

(define (%form-of kind ref)
  (let* ([data (or (calendar/store:data (car ref)) (errorf 'calendar "This event is no longer here"))]
         [calendar (calendar/store:calendar-of (car ref))]
         [calendars (calendar/event:parse data)]
         [shown (calendar/store:shown-zone)]
         [found (calendar/event:instance calendars (cdr ref) shown)])
    (unless found (errorf 'calendar "This event is no longer here"))
    (let* ([component (calendar/event:occurrence-component found)]
           [zone-name (calendar/event:zone-name component)]
           [known (and zone-name (calendar/event:known-zone zone-name))]
           [found (if known (calendar/event:instance calendars (cdr ref) known) found)])
      (let-values ([(first start end last length)
                    (%when-of found (if known zone-name #f))])
        (let ([repeat (calendar/event:repeat calendars)]
              [target (if (eq? kind 'duplicate)
                          (if (calendar/store:calendar-writable? calendar) calendar (%new-calendar))
                          calendar)])
          (%make-form kind ref data
            (%originals (calendar/event:title component)
              (string-append (calendar/text:when-field first last start end) (if start "" " all day"))
              (calendar/event:place component) (%calendar-name target) (calendar/text:repeat-field repeat)
              (if (and start zone-name) zone-name "") (calendar/event:notes component))
            first start length (and start zone-name) target -1 #f))))))

(define (%writable-event? ref)
  "Returns whether the event of REF takes a change, saying why not."
  (let ([calendar (calendar/store:calendar-of (car ref))])
    (unless calendar (errorf 'calendar "This event is no longer here"))
    (or (calendar/store:calendar-writable? calendar)
        (begin (ask:message (calendar/store:read-only-text calendar)) #f))))

(define (edit! ref)
  "Opens the form of the event of REF, or the one already open for it."
  (when (%writable-event? ref)
    (let* ([form (%form-of 'edit ref)] [open (%existing-form form)])
      (if open
          (layout:select! (%display! open))
          (%open! form (%text-of (%form-originals form) (cdr (assoc "Notes" (%form-originals form))))
            (string-append "*edit " (%said-title (cdr (assoc "Title" (%form-originals form)))) "*"))))))

(define (duplicate! ref)
  "Opens the form of a copy of the event of REF, with nobody invited."
  (let ([form (%form-of 'duplicate ref)])
    (%open! form (%text-of (%form-originals form) (cdr (assoc "Notes" (%form-originals form)))) "*duplicate event*")))

;;; Saving

(define (%form-here)
  (let* ([b (buffers:current)] [form (eq-hashtable-ref %forms b #f)])
    (unless form (errorf 'calendar "Not the form of an event"))
    (values form b)))

(define (%close! form buffer)
  (%clear-ghost! form)
  (eq-hashtable-delete! %forms buffer)
  (buffers:set-modified! buffer #f)
  (let ([v (layout:selected-view)])
    (when (eq? (views:buffer v) buffer) (commands:run layout:quit-view)))
  (when (buffers:live? buffer) (buffers:kill! buffer)))

(define (%first-error reading)
  (car (%reading-errors reading)))

(define (%change-of reading)
  (calendar/event:make-change (%reading-title reading) (%reading-place reading) (%reading-notes reading)
    (%reading-start reading) (%reading-end reading) (%reading-zone reading) (%reading-repeat reading)))

(define (%changes? reading)
  (or (%reading-title reading) (%reading-place reading) (%reading-notes reading) (%reading-start reading)
      (%reading-zone reading) (%reading-repeat reading)))

(define (%shown-date start)
  (if (plain-date? start) start (zoned-date-time->plain-date (zoned-date-time-with-time-zone start (calendar/store:shown-zone)))))

(define (%show-saved! ref date title said)
  (calendar/screen:tell! said)
  (let ([b (calendar/screen:buffer)])
    (let ([v (and b (layout:reuse-view b))])
      (when v (calendar/screen:point-at! v ref date title)))))

(define (%added form reading base once?)
  "Returns the data of the event the form FORM of a new one says, BASE being the event it copies, or #f. ONCE? makes a copy of a series a single event."
  (let* ([calendar (or (%reading-calendar reading) (%form-calendar form))]
         [rule (let ([r (%reading-repeat reading)]) (and r (not (eq? r 'never)) r))])
    (if base
        (let* ([uid (calendar/event:new-uid)]
               [copy (calendar/event:duplicate (calendar/event:parse base) (cdr (%form-ref form)) uid)]
               [copy (calendar/event:parse (calendar/event:text copy))]
               [change (calendar/event:make-change (%reading-title reading) (%reading-place reading) (%reading-notes reading)
                         (%reading-start reading) (%reading-end reading) (%reading-zone reading)
                         (or (%reading-repeat reading) (and once? 'never)))])
          (calendar/event:text
            (if (or once? (%changes? reading))
                (calendar/event:edit copy (calendar/event:first-id copy) 'all change (current-instant)
                  (calendar/store:calendar-addresses calendar))
                copy)))
        (%add-data calendar (calendar/event:new-uid) (or (%reading-title reading) (cdr (assoc "Title" (%form-originals form))))
          (or (%reading-place reading) (cdr (assoc "Where" (%form-originals form))))
          (%reading-start reading) (%reading-end reading)
          (or (%reading-notes reading) (cdr (assoc "Notes" (%form-originals form)))) rule))))

(define (%save-new! form buffer reading base once?)
  (let* ([calendar (or (%reading-calendar reading) (%form-calendar form))]
         [data (%added form reading base once?)]
         [ref (calendar/store:add! (calendar/store:calendar-id calendar) data)]
         [title (calendar/event:summary (calendar/event:parse data))]
         [date (calendar/event:first-date (calendar/event:parse data) (calendar/store:shown-zone))])
    (%used! calendar)
    (%close! form buffer)
    (%show-saved! ref date title (string-append "Added " title))))

(define (%has? data instance)
  (and (calendar/event:instance (calendar/event:parse data) instance (calendar/store:shown-zone)) #t))

(define (%save-edit! form buffer reading)
  (let* ([ref (%form-ref form)] [seen (%form-seen form)]
         [current (calendar/store:data (car ref))]
         [calendar (calendar/store:calendar-of (car ref))]
         [target (let ([c (%reading-calendar reading)])
                   (and c calendar (not (eqv? (calendar/store:calendar-id c) (calendar/store:calendar-id calendar))) c))]
         [title (or (%reading-title reading) (cdr (assoc "Title" (%form-originals form))))])
    (cond
      [(not current)
       (if (eq? (%form-asked form) 'gone)
           ;; It was deleted while the form stood; what is here is kept as a
           ;; new event, with nobody invited.
           (%save-new! form buffer reading (%form-seen form) #f)
           (begin
             (%form-asked-set! form 'gone)
             (ask:message "This event was deleted meanwhile; C-c C-c again adds it as a new one")))]
      [(not (or (%changes? reading) target))
       (%close! form buffer)
       (ask:message "Nothing changed")]
      [(not (%has? current (cdr ref)))
       (if (eq? (%form-asked form) 'gone)
           (%save-new! form buffer reading (%form-seen form) #t)
           (begin
             (%form-asked-set! form 'gone)
             (ask:message "This one was deleted or moved meanwhile; C-c C-c again adds it as a new event")))]
      [else
       (let ([result (calendar/confirm:change! (if target "Move" "Change") (if target "Move?" "Save?") ref seen
                       (and (%changes? reading) (%change-of reading)) target
                       (lambda () (%changed-meanwhile! form buffer)))])
         (when result
           (let ([date (cond
                         [(%reading-start reading) => %shown-date]
                         [else (%shown-date-of result (%form-first form))])])
             (%close! form buffer)
             (%show-saved! result date (%said-title title) (string-append "Saved " (%said-title title)))
             (calendar/page:follow! ref result date (%said-title title)))))])))

(define (%shown-date-of ref fallback)
  (let ([o (calendar/store:find-occurrence ref fallback)])
    (if o (calendar/store:start-date o) fallback)))

;; Nothing is written; the next save goes over what is there now.
(define (%changed-meanwhile! form buffer)
  (let* ([current (calendar/store:data (car (%form-ref form)))]
         [fields (if current (calendar/merge:differences (%form-seen form) current) '())])
    ;; What the form was opened on is kept while it is all that has the instance.
    (when (and current (%has? current (cdr (%form-ref form)))) (%form-seen-set! form current))
    (ask:message
      (format "Changed meanwhile: ~a. C-c C-c again saves yours"
        (if (null? fields) "the event" (fold-left (lambda (a b) (string-append a ", " b)) (car fields) (cdr fields)))))))

(define (save!)
  "Saves what the form in the current buffer says, unless a field cannot be read."
  (let-values ([(form buffer) (%form-here)])
    (let ([reading (%echo! form)])
      (cond
        [(pair? (%reading-errors reading))
         (ask:message (cdr (%first-error reading)))]
        [(eq? (%form-kind form) 'new) (%save-new! form buffer reading #f #f)]
        [(eq? (%form-kind form) 'duplicate) (%save-new! form buffer reading (%form-seen form) #f)]
        [else (%save-edit! form buffer reading)]))))

(define (discard!)
  "Throws away the form in the current buffer."
  (let-values ([(form buffer) (%form-here)])
    (%close! form buffer)
    (ask:message "Threw the form away")))

;;; Completing and moving in the form

(completion:define-category calendar-category "Calendars that take changes.")
(completion:define-category zone-category "Time zones.")

(define (return!)
  "Moves point to the end of the next field's line, or starts a line in the notes."
  (let-values ([(form buffer) (%form-here)])
    (let* ([v (views:current)] [point (views:point v)])
      (let-values ([(ends stray) (%field-ends buffer)])
        (let loop ([ends ends])
          (cond
            [(null? ends) (buffers:insert! buffer point "\n")]
            [(<= (cadr (car ends)) point (caddr (car ends)))
             (if (pair? (cdr ends))
                 (views:set-point! v (caddr (cadr ends)))
                 ;; Past the last field is the line the notes start on.
                 (views:set-point! v (+ 2 (caddr (car ends)))))]
            [else (loop (cdr ends))]))))))

(define (field-end?)
  "Returns whether point is at the end of a field's line, where killing the line would take the next field's name."
  (let-values ([(form buffer) (%form-here)])
    (let-values ([(ends stray) (%field-ends buffer)])
      (let ([point (views:point (views:current))])
        (and (exists (lambda (f) (= point (caddr f))) ends) #t)))))

(define (%field-at)
  "Returns the name of the field point is in the value of, and where the value starts and ends, or three #f."
  (let* ([v (views:current)] [b (views:buffer v)] [point (views:point v)]
         [form (eq-hashtable-ref %forms b #f)])
    (if (not form)
        (values #f #f #f)
        (let-values ([(ends stray) (%field-ends b)])
          (let ([field (find (lambda (f) (<= (cadr f) point (caddr f))) ends)])
            (if field
                (values (car field) (let skip ([p (cadr field)])
                                      (if (and (< p point) (eqv? (document:token (buffers:document b) p) #\space)) (skip (+ p 1)) p))
                  (caddr field))
                (values #f #f #f)))))))

(define (%value-region)
  (let-values ([(name from to) (%field-at)])
    (and name
         (let ([candidates
                (cond
                  [(string=? name "Calendar") (map %calendar-name (%writable))]
                  [(string=? name "Zone") (%zone-names)]
                  [else #f])])
           (and candidates
                (completion:region from to
                  (list (completion:source (candidates (lambda (prefix) (list->vector candidates)))
                          (category (if (string=? name "Zone") zone-category calendar-category))
                          (in-order) (styles (list completion:any-order))))))))))

(define (%mode-settings)
  (hooks:add-local! completion:find-region %value-region))

;;; Moving far

(define (%move-read text)
  (let-values ([(date minute) (calendar/words:read-move text (%today) (%today) (calendar/text:clock))])
    (if (or date minute) (values #t (cons date minute)) (values #f (string-append "Not a time: " text)))))

(define (%moved-times o answer)
  "Returns the start and end of the occurrence O moved to ANSWER, a date and a minute of the day, each #f for what stays."
  (let ([date (car answer)] [minute (cdr answer)]
        [start (calendar/event:occurrence-start o)] [end (calendar/event:occurrence-end o)])
    (if (plain-date? start)
        (begin
          (when minute (errorf 'calendar "An event of whole days moves by date"))
          (values date (plain-date-add date (%days (span-days (plain-date-until start end))))))
        (let* ([there (zoned-date-time-with-time-zone start (calendar/store:shown-zone))]
               [date (or date (zoned-date-time->plain-date there))]
               [minute (or minute (%minute there))])
          (let-values ([(from skipped?) (calendar/store:moment date minute)])
            (values from (%add-minutes from (div (- (%seconds end) (%seconds start)) 60))))))))

(define (%moment-words moment)
  (if (plain-date? moment)
      (calendar/text:short-day moment)
      (string-append (calendar/text:short-day (%shown-date moment)) ", "
        (calendar/text:time (%minute (zoned-date-time-with-time-zone moment (calendar/store:shown-zone)))))))

(define (%read-move o)
  "Asks where to move the occurrence O, saying the date read while it is typed."
  (let ([said (lambda (text)
                (let-values ([(read? answer) (%move-read text)])
                  (if (and read? (not (and (plain-date? (calendar/event:occurrence-start o)) (cdr answer))))
                      (let-values ([(from to) (%moved-times o answer)])
                        (string-append (%moment-words from) " · RET moves"))
                      "")))])
    (let loop ([complaint #f])
      (let-values ([(read? answer)
                    (%move-read
                      (minibuffer:call-with-setup
                        (lambda (prompt)
                          (set! %move-prompt (cons prompt said))
                          (when complaint (minibuffer:message! prompt complaint)))
                        (lambda () (minibuffer:read "Move to: "))))])
        (if read? answer (loop answer))))))

(define (move-to! ref)
  "Asks a date, a time or both, and moves the event of REF there, keeping its length."
  (when (%writable-event? ref)
    (let* ([data (calendar/store:data (car ref))]
           [o (calendar/event:instance (calendar/event:parse data) (cdr ref) (calendar/store:shown-zone))]
           [title (calendar/event:shown-title (calendar/event:occurrence-component o))])
      (let-values ([(from to) (%moved-times o (%read-move o))])
        (let ([result (calendar/confirm:change! "Move" "Move?" ref data
                        (calendar/event:make-change #f #f #f from to #f #f) #f #f)])
          (when result
            (%show-saved! result (%shown-date from) title
              (string-append "Moved " title " to " (%moment-words from) "."))
            (calendar/page:follow! ref result (%shown-date from) title)))))))

(advice-add! batch-ended %after-batch)
(hooks:add! buffers:killed %killed)
(hooks:add! mode-hook %mode-settings)
(hooks:add! minibuffer:input-changed %input-changed)
(hooks:add! minibuffer:prompt-ended %ended)
