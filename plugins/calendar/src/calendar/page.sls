#!tuna
(plugin (calendar page))
(import (calendar store) (calendar text) (calendar event) (calendar merge) (buffers) (document) (views) (modes) (layout) (haml) (tables)
        (hooks) (options) (browse-url)
        (only (datetime) current-instant instant->zoned-date-time instant-seconds plain-date? plain-date=? plain-date-add plain-date-until plain-date-year
              span span-days zoned-date-time->plain-date zoned-date-time-hour zoned-date-time-minute zoned-date-time-instant
              zoned-date-time-with-time-zone))

(tables:define-table keymap "Keys on the page of an event.")
(tables:define-table button-keymap "Clicks on a button of an event's page, whose part names it.")
(tables:define-table link-keymap "Clicks and RET on an address in the page of an event.")
(hooks:define-hook mode-hook "Called in the page of an event as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Event") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %buffer #f)
(define %ref #f)
(define %date #f)

(define (%attribute node name) (document:node-attribute node name ""))

(define (%draw-page node view)
  (haml (:div ([class (%attribute node 'class)]) (views:draw-children view node))))

(define (%draw-line node view)
  (haml (:div ([class (%attribute node 'class)]) (views:draw-children view node))))

(define (%draw-label node view) (haml (:span.calendar-label (views:draw-children view node))))

(define (%draw-value node view) (haml (:span.calendar-value (views:draw-children view node))))

(define (%draw-swatch node view) (haml (:span.calendar-swatch ([data-color (%attribute node 'color)] [aria-hidden "true"]))))

(define (%draw-button node view)
  (haml (:button.ui-button ([type "button"] [tabindex "-1"]) (%attribute node 'label))))

(buffers:define-kind %page (content nodes) (draw %draw-page))
(buffers:define-kind %line (draw %draw-line))
(buffers:define-kind %label (inline) (draw %draw-label))
(buffers:define-kind %value (inline) (draw %draw-value))
(buffers:define-kind %swatch (content atom) (inline) (draw %draw-swatch))
(buffers:define-kind %button (content atom) (inline) (text (lambda (node) (%attribute node 'label))) (draw %draw-button)
  (keymap button-keymap))

;; Not an anchor with an address, which the browser would follow beside the
;; command.
(define (%draw-link node view)
  (haml (:a.ui-link.calendar-link ([role "link"] [title (%attribute node 'url)]
                                   [data-tuna-at (views:keymap-mark link-keymap)])
          (%attribute node 'url))))

(buffers:define-kind %link (content atom) (inline) (text (lambda (node) (%attribute node 'url))) (draw %draw-link)
  (keymap link-keymap))

(define (%text class . content)
  (apply %line (list (cons 'class class)) (append content '("\n"))))

(define (%buttons . buttons)
  (apply %text "calendar-buttons"
    (map (lambda (b) (%button (list (cons 'part (car b)) (cons 'label (cdr b))))) buttons)))

(define (%url-end text start)
  (let loop ([i start])
    (if (or (= i (string-length text)) (char-whitespace? (string-ref text i)) (memv (string-ref text i) '(#\< #\> #\")))
        ;; What closes a sentence or a bracket is not part of the address.
        (let trim ([i i])
          (if (and (> i start) (memv (string-ref text (- i 1)) '(#\. #\, #\; #\: #\! #\? #\) #\] #\} #\')))
              (trim (- i 1))
              i))
        (loop (+ i 1)))))

(define (%url-start? text i)
  (define (at? word)
    (and (<= (+ i (string-length word)) (string-length text))
         (string-ci=? word (substring text i (+ i (string-length word))))))
  (and (or (= i 0) (not (char-alphabetic? (string-ref text (- i 1)))))
       (or (at? "http://") (at? "https://"))))

(define (%linked text)
  "Returns the parts of TEXT, the addresses in it as links."
  (let loop ([i 0] [from 0] [parts '()])
    (define (with-text end) (if (> end from) (cons (substring text from end) parts) parts))
    (cond
      [(= i (string-length text)) (reverse (with-text i))]
      [(%url-start? text i)
       (let* ([end (%url-end text i)] [url (substring text i end)])
         (if (browse-url:openable? url)
             (loop end end (cons (%link (list (cons 'url url))) (with-text i)))
             (loop (+ i 1) from parts)))]
      [else (loop (+ i 1) from parts)])))

(define (url-at v)
  "Returns the address of the link point of V is on, or #f."
  (let ([node (document:token (buffers:document (views:buffer v)) (views:point v))])
    (and (document:node? node) (document:node-attribute node 'url #f))))

(define (%field label value)
  (%text "calendar-field" (%label '() label " ") (apply %value '() (%linked value))))

(define (%days n) (span [days n]))

(define (%this-year)
  (plain-date-year (zoned-date-time->plain-date (instant->zoned-date-time (current-instant) (calendar/store:shown-zone)))))

(define (%day date)
  (if (= (plain-date-year date) (%this-year))
      (calendar/text:day date)
      (calendar/text:day-with-year date)))

(define (%minute time) (+ (* 60 (zoned-date-time-hour time)) (zoned-date-time-minute time)))

(define (%span-text start end)
  (cond
    [(plain-date? start)
     (let ([last (plain-date-add end (%days -1))])
       (if (plain-date=? start last)
           (string-append (%day start) ", all day")
           (string-append (%day start) " – " (%day last))))]
    [(plain-date=? (zoned-date-time->plain-date start) (zoned-date-time->plain-date end))
     (string-append (%day (zoned-date-time->plain-date start)) ", "
       (calendar/text:range (%minute start) (%minute end)))]
    [else
     (string-append (%day (zoned-date-time->plain-date start)) " " (calendar/text:time (%minute start)) " – "
       (%day (zoned-date-time->plain-date end)) " " (calendar/text:time (%minute end)))]))

(define (%when o)
  (%span-text (calendar/store:occurrence-start o) (calendar/store:occurrence-end o)))

(define (%there o)
  "Returns when the timed occurrence O is in the zone it was written in, where that differs from the zone shown, else #f."
  (let* ([name (calendar/store:occurrence-zone o)]
         [zone (and name (not (calendar/store:occurrence-all-day? o)) (calendar/event:known-zone name))])
    (and zone
         (let ([start (calendar/store:occurrence-start o)] [end (calendar/store:occurrence-end o)])
           (let ([there (zoned-date-time-with-time-zone start zone)] [there-end (zoned-date-time-with-time-zone end zone)])
             (and (not (and (= (%minute there) (%minute start))
                            (plain-date=? (zoned-date-time->plain-date there) (zoned-date-time->plain-date start))))
                  (string-append
                    (if (plain-date=? (zoned-date-time->plain-date there) (zoned-date-time->plain-date start))
                        ""
                        (string-append (calendar/text:short-day (zoned-date-time->plain-date there)) ", "))
                    (calendar/text:range (%minute there) (%minute there-end)) " in " (calendar/text:city name))))))))

(define (%how-long o)
  (let ([start (calendar/store:occurrence-start o)] [end (calendar/store:occurrence-end o)])
    (if (calendar/store:occurrence-all-day? o)
        (let ([days (span-days (plain-date-until start end))])
          (if (= days 1) "all day" (format "~a days" days)))
        (let ([length (calendar/text:duration
                        (div (- (instant-seconds (zoned-date-time-instant end)) (instant-seconds (zoned-date-time-instant start))) 60))]
              [ahead (calendar/text:relative start end (current-instant))])
          (if ahead (string-append length " · " ahead) length)))))

(define (%lines text)
  (let loop ([chars (string->list text)] [line '()] [out '()])
    (cond
      [(null? chars) (reverse (cons (list->string (reverse line)) out))]
      [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) out))]
      [else (loop (cdr chars) (cons (car chars) line) out)])))

(define (%first-occurrence data)
  (let* ([calendars (calendar/event:parse data)]
         [zone (calendar/store:shown-zone)]
         [date (calendar/event:first-date calendars zone)])
    (and date
         (let-values ([(found expanded?) (calendar/event:occurrences calendars date (plain-date-add date (%days 1)) zone)])
           (and (pair? found) (car found))))))

(define (%when-of data)
  (let ([o (%first-occurrence data)])
    (if o (%span-text (calendar/event:occurrence-start o) (calendar/event:occurrence-end o)) "at no time")))

(define (%value-of data label)
  "Returns what the data of one side has in the field of LABEL, in words."
  (let ([o (and data (%first-occurrence data))])
    (cond
      [(not o) "nothing"]
      [(string=? label "When") (%when-of data)]
      [else
       (let ([component (calendar/event:occurrence-component o)])
         (cond
           [(string=? label "Title") (calendar/event:shown-title component)]
           [(string=? label "Where") (%or-nothing (calendar/event:place component))]
           [(string=? label "Notes") (%or-nothing (calendar/event:notes component))]
           [(string=? label "Guests") (%or-nothing (%listed (calendar/event:guests (calendar/event:parse data) '())))]
           [else "changed"]))])))

(define (%or-nothing text) (if (string=? "" text) "nothing" text))

(define (%listed words)
  (if (null? words) "" (fold-left (lambda (text word) (string-append text ", " word)) (car words) (cdr words))))

(define (%others-of calendar)
  (filter (lambda (c) (and (calendar/store:calendar-writable? c) (not (calendar/store:calendar-local? c))
                           (not (eqv? (calendar/store:calendar-id c) (calendar/store:calendar-id calendar)))))
    (calendar/store:calendars)))

(define (copy-targets ref)
  "Returns the calendars the event of REF, refused or gone from the server, can be copied to."
  (let ([calendar (calendar/store:calendar-of (car ref))])
    (if calendar (%others-of calendar) '())))

(define (%copy-button calendar)
  (let ([others (%others-of calendar)])
    (if (null? others)
        '()
        (list (cons "copy" (if (null? (cdr others))
                                     (string-append "Copy to " (calendar/store:calendar-name (car others)) "  m")
                                     "Copy to…  m"))))))

(define (%has-guests? data calendar)
  (let ([account (calendar/store:account (calendar/store:calendar-account calendar))])
    (and account data
         (pair? (calendar/event:guests (calendar/event:parse data) (calendar/store:account-addresses account))))))

(define (%box heading lines buttons)
  (apply %page '((class . "calendar-question"))
    (%text "calendar-question-title" "⚠ " heading)
    (append (map (lambda (line) (%text "calendar-question-text" line)) lines)
      (list (apply %buttons buttons)))))

(define (%word label)
  (cond
    [(string=? label "When") "time"]
    [(string=? label "Where") "place"]
    [else (string-downcase label)]))

(define (%tried base data)
  "Returns what was tried in putting DATA in place of BASE, in words."
  (cond
    [(not data) "You deleted this event."]
    [(not base) "You made this event."]
    [else
     (let ([changed (calendar/merge:differences base data)])
       (if (equal? changed '("When"))
           (string-append "You moved this to " (%when-of data) ".")
           (string-append "You changed its " (%listed (map %word changed)) ".")))]))

(define (%refused-box v calendar)
  (let* ([base (calendar/store:versions-base v)] [data (calendar/store:versions-data v)]
         [tried (%tried base data)]
         [answer (calendar/store:versions-answer v)])
    (%box "Not sent"
      (append
        (list (string-append tried (if answer (string-append " " answer) "")))
        (list (cond
                [(not data) "It is not deleted there. Others still see it."]
                [(and base (member "When" (calendar/merge:differences base data)))
                 (string-append "Your change is kept on this computer. Others still see " (%when-of base) ".")]
                [else "Your change is kept on this computer."]))
        (if (%has-guests? data calendar) '("A copy has nobody invited.") '()))
      (append
        (list (cons "put-back" "Put back  k"))
        (if data (%copy-button calendar) '())
        (list (cons "try" "Try again  R"))))))

(define (%conflict-box v calendar)
  (let ([base (calendar/store:versions-base v)] [data (calendar/store:versions-data v)] [server (calendar/store:versions-server v)])
    (let-values ([(clashes mine theirs) (calendar/merge:kept-apart base data server)])
      (%box "Changed in two places"
        (append
          (list "This event was changed here and on the server. Nothing is overwritten until you choose.")
          (apply append
            (map (lambda (label)
                   (append
                     (if base
                         (list (string-append (if (string=? label "When") "It" label) " was " (%value-of base label) "."))
                         '())
                     (list (string-append "Here: " (%value-of data label))
                       (string-append "On the server: " (%value-of server label)))))
              clashes))
          (let ([kept (append (map (lambda (label) (string-append label " (yours)")) mine)
                        (map (lambda (label) (string-append label " (the server's)")) theirs))])
            (if (null? kept) '() (list (string-append "Either way keeps: " (%listed kept) "."))))
          (if (or (%has-guests? data calendar) (%has-guests? server calendar))
              '("Keeping both makes a second event with nobody invited.")
              '()))
        (list (cons "keep-mine" "Keep mine  m") (cons "take-servers" "Take the server's  s")
          (cons "keep-both" "Keep both  b"))))))

(define (%gone-box v calendar title)
  (let ([data (calendar/store:versions-data v)])
    (if (calendar/store:calendar-gone? calendar)
        (%box "Deleted on the server"
          (append
            (list (string-append "The server no longer has the calendar " (calendar/store:calendar-name calendar)
                    ". What you changed in " title " was not sent.")
              (string-append "Letting it go removes " title " from this computer."))
            (if (%has-guests? data calendar) '("A copy has nobody invited.") '()))
          (append (%copy-button calendar) (list (cons "let-go" "Let it go  n"))))
        (%box "Deleted on the server"
          (list (string-append title " was deleted on the server, and you changed it here. Keep your version?")
            (string-append "Letting it go removes " title " from this computer."))
          (list (cons "keep-version" "Keep your version  y") (cons "let-go" "Let it go  n"))))))

(define (%changed-there-box v moved?)
  (let* ([base (calendar/store:versions-base v)] [there (calendar/store:versions-server v)]
         ;; Named as it was when deleted, which the server's may no longer be.
         [name (calendar/event:summary (calendar/event:parse base))]
         [changed (calendar/merge:differences base there)])
    (%box "Changed on the server"
      (list (string-append "You " (if moved? "moved " "deleted ") name (if moved? " to another calendar" "") ", and "
              (if (equal? changed '("When"))
                  (string-append "it was changed on the server since, to " (%when-of there))
                  (string-append "its " (%listed (map %word changed)) (if (= 1 (length changed)) " was" " were")
                    " changed on the server since"
                    (if (member "When" changed) (string-append ", to " (%when-of there)) "")))
              ". It is not deleted. Delete it all the same?"))
      (list (cons "delete-anyway" "Delete all the same  y") (cons "keep-servers" "Keep the server's  n")))))

(define (%question v title moved?)
  "Returns the datums of what is asked of the event of the versions V, none when nothing is."
  (let ([calendar (calendar/store:versions-calendar v)])
    (case (calendar/store:versions-problem v)
      [(refused) (list (%refused-box v calendar))]
      [(conflict) (list (%conflict-box v calendar))]
      [(gone-there) (list (%gone-box v calendar title))]
      [(changed-there) (list (%changed-there-box v moved?))]
      [else '()])))

(define (problem)
  "Returns what waits for an answer of the event the page shows, refused, conflict, gone-there or changed-there, or #f."
  (let ([v (and %ref (calendar/store:versions (car %ref)))])
    (and v (calendar/store:versions-problem v))))

(define (%component-of o)
  "Returns the data of the occurrence O's event and the component it is read from, or two #f."
  (let* ([ref (calendar/store:occurrence-ref o)]
         [data (calendar/store:data (car ref))]
         [found (and data (calendar/event:instance (calendar/event:parse data) (cdr ref) (calendar/store:shown-zone)))])
    (if found
        (values (calendar/event:parse data) (calendar/event:occurrence-component found))
        (values #f #f))))

(define (%next-dates calendars instance)
  (let ([dates (calendar/event:upcoming calendars instance 4 (calendar/store:shown-zone))])
    (if (or (null? dates) (null? (cdr dates)))
        '()
        (list (%field "Then" (%listed (map calendar/text:short-day (cdr dates))))))))

(define (%repeat-lines o calendars component)
  (cond
    [(not (calendar/store:occurrence-expanded? o))
     (list (%field "Repeats" "by a rule Tuna cannot edit"))]
    [(not (calendar/store:occurrence-repeats? o))
     (list (%field "Repeats" "no"))]
    [else
     (let ([repeat (calendar/event:repeat calendars)])
       (append
         (list (%field "Repeats" (if repeat (calendar/text:repeat repeat (%this-year)) "by a rule Tuna cannot edit")))
         (if (calendar/event:changed-alone? calendars component)
             (list (%text "calendar-muted" "Changed from the series"))
             '())
         (%next-dates calendars (cdr (calendar/store:occurrence-ref o)))))]))

(define (%answer-mark answer)
  (case answer
    [(accepted) (values "✓" "accepted")]
    [(tentative) (values "?" "maybe")]
    [(declined) (values "✗" "declined")]
    [(organiser) (values "✓" "organiser")]
    [else (values "✉" "no answer yet")]))

(define (%guests component calendar)
  (let* ([account (calendar/store:account (calendar/store:calendar-account calendar))]
         [invited (calendar/event:invitees component (if account (calendar/store:account-addresses account) '()))])
    (if (null? invited)
        '()
        (list (apply %page '((class . "calendar-guests"))
                (%text "calendar-section" (format "~a ~a" (length invited) (if (= 1 (length invited)) "person" "people")))
                (map (lambda (guest)
                       (let-values ([(mark word) (%answer-mark (cadr guest))])
                         (%text "calendar-guest" mark " " (if (caddr guest) "You" (car guest)) " "
                           (%value '() word))))
                  invited))))))

(define (%reminder minutes)
  (cond
    [(not minutes) "at a time of its own"]
    [(= minutes 0) "when it starts"]
    [(= 0 (mod minutes 1440)) (format "~a day~a before" (div minutes 1440) (if (= minutes 1440) "" "s"))]
    [else (string-append (calendar/text:duration minutes) " before")]))

(define (%reminders component)
  (let ([alarms (calendar/event:reminders component)])
    (if (null? alarms) '() (list (%field "Remind" (%listed (map %reminder alarms)))))))

(define (%actions calendar)
  (if (calendar/store:calendar-writable? calendar)
      (list (%buttons '("edit" . "Edit  e") '("move" . "Move  t") '("duplicate" . "Duplicate  C") '("delete" . "Delete  D")))
      (list (%text "calendar-muted" (calendar/store:read-only-text calendar))
        (%buttons '("duplicate" . "Duplicate  C")))))

(define (%event-datum o question)
  (let ([calendar (calendar/store:occurrence-calendar o)])
    (let-values ([(calendars component) (%component-of o)])
      (apply %page '((class . "calendar-page"))
        (%text "calendar-close" (%button '((part . "close") (label . "Close  q"))))
        (append
          question
          (list
            (%text "calendar-page-title" (%swatch (list (cons 'color (calendar/store:calendar-color calendar)))) " "
              (calendar/store:occurrence-title o))
            (%text "calendar-page-when" (%when o) (let ([there (%there o)]) (if there (string-append ", " there) "")))
            (%text "calendar-muted" (%how-long o))
            (apply %page '((class . "calendar-fields"))
              (append
                (if (string=? "" (calendar/store:occurrence-place o)) '() (list (%field "Where" (calendar/store:occurrence-place o))))
                (list (%field "Calendar" (calendar/store:calendar-name calendar)))
                (if component (%repeat-lines o calendars component) '())
                (if component (%reminders component) '()))))
          (if component (%guests component calendar) '())
          (list
            (apply %page '((class . "calendar-notes"))
              (if (string=? "" (calendar/store:occurrence-notes o))
                  '()
                  (cons (%text "calendar-section" "Notes")
                    (map (lambda (line) (apply %text "calendar-note" (%linked line))) (%lines (calendar/store:occurrence-notes o)))))))
          ;; A question is answered before the event is changed.
          (if (pair? question) '() (%actions calendar)))))))

(define (%gone-datum)
  (%page '((class . "calendar-page")) (%text "calendar-close" (%button '((part . "close") (label . "Close  q"))))
    (%text "calendar-page-title" "This event is no longer here")))

(define (buffer) "Returns the buffer of the page, or #f." (and %buffer (buffers:live? %buffer) %buffer))

(define (shown) "Returns the ref and date the page shows." (values %ref %date))

(define (%name o) (format "*event ~a*" (calendar/store:occurrence-title o)))

(define (place-point! v)
  "Puts point of the view V of a page on its title, not on the button above it."
  (views:set-point! v (%title-position (buffers:document (views:buffer v)))))

(define (%title-position doc)
  (let loop ([p 0])
    (let ([token (document:token doc p)])
      (cond
        [(eof-object? token) 0]
        [(and (document:node? token) (equal? "calendar-page-title" (document:node-attribute token 'class #f))) p]
        [else (loop (+ p 1))]))))

(define (%write! b o)
  (let ([datum (if o
                   (let ([v (calendar/store:versions (car (calendar/store:occurrence-ref o)))])
                     (%event-datum o (if v
                                              (%question v (calendar/store:occurrence-title o)
                                                (and (calendar/store:waits-for (car (calendar/store:occurrence-ref o))) #t))
                                              '())))
                   (%gone-datum))])
    (buffers:with-read-only-inhibited b
      (buffers:splice! b 0 (document:length (buffers:document b)) (document:from-datum datum)))
    (for-each place-point! (views:showing b))))

(define (show! ref date)
  "Returns the page of the event of REF on the plain date DATE, or #f when the event is gone."
  (let ([o (calendar/store:find-occurrence ref date)])
    (and o
         (let ([b (or (buffer)
                      (let ([b (buffers:make (buffers:free-name (%name o)) (%page '((class . "calendar-page")) (%text "calendar-page-title" "")))])
                        (buffers:set-silent! b #t)
                        (modes:set-major-mode mode b)
                        (buffers:set-read-only! b #t)
                        b))])
           (set! %buffer b)
           (set! %ref ref)
           (set! %date date)
           (unless (string=? (buffers:name b) (%name o)) (buffers:rename! b (buffers:free-name (%name o))))
           (%write! b o)
           b))))

(define (follow! from ref date title)
  "Shows the event of REF and of TITLE on the plain date DATE on the page, when it shows FROM, which a change moved there."
  (when (and (buffer) (equal? from %ref))
    (show! (calendar/store:moved-ref ref date title) date)))

(define (%changed)
  (when (and (buffer) %ref)
    (%write! %buffer (calendar/store:find-occurrence %ref %date))))

(define (%mode-settings)
  (options:set-local! views:holds-all? #f views:position-description #f))

(hooks:add! mode-hook %mode-settings)
(hooks:add! calendar/store:changed %changed)
