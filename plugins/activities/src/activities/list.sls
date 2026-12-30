#!tuna
(plugin (activities list))
(import (activities store) (activities text) (activities route) (activities importing)
        (buffers) (document) (views) (modes) (editing) (header-line) (ui) (icons) (keys) (hooks) (options) (tables)
        (timers) (web) (haml)
        (only (datetime) zoned-date-time-day zoned-date-time-year))

(define %self (current-owner))

(define %name "*Activities*")

(tables:define-table keymap "Keys in the list of activities.")

(tables:define-table row-keymap "Clicks on a row of the list of activities.")

(tables:define-table heading-keymap "Clicks on a heading of the list of activities, whose part names the column.")

(tables:define-table filter-keymap "Keys while the filter takes text, before those of the list.")

(tables:define-table filter-click-keymap "Clicks on the filter of the list of activities, whose part says which.")

(hooks:define-hook mode-hook "Called in the list of activities as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Activities") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define columns '(date sport name distance time pace climb heart))

(define (%column? v) (and (memq v columns) #t))

(define (column-name column)
  (case column
    [(date) "Date"] [(sport) "Sport"] [(name) "Name"] [(distance) "Distance"] [(time) "Time"] [(pace) "Pace"] [(climb) "Climb"]
    [(heart) "Heart"]))

(define (%check-column who v) (unless (%column? v) (assertion-violation who "not a column" v)))

(define %activities '())
(define %files (make-eqv-hashtable))
(define %shown '())
(define %sorted-by 'date)
(define %reversed? #f)

(define (sorted-by) %sorted-by)
(define (reversed?) %reversed?)

(define (buffer) "Returns the buffer *Activities*, or #f." (buffers:find %name))

(define (%moving a) (activities/store:figure a 'moving-time))

(define (%value a column)
  (case column
    [(date) (activities/store:activity-start a)]
    [(sport) (string-downcase (activities/text:sport-word (activities/store:activity-sport a)))]
    [(name) (string-downcase (activities/text:title a))]
    [(distance) (activities/store:figure a 'distance)]
    [(time) (%moving a)]
    [(pace) (activities/store:figure a 'average-speed)]
    [(climb) (activities/store:figure a 'climb)]
    [(heart) (activities/store:figure a 'average-heart-rate)]))

;; Words go up at first, and dates and figures down: the newest, the
;; longest and the fastest first. A row without the figure comes last
;; either way.
(define (%ordered activities)
  (let* ([words? (memq %sorted-by '(sport name))] [up? (if words? (not %reversed?) %reversed?)]
         [before? (cond [(and words? up?) string<?] [words? string>?] [up? <] [else >])]
         [keyed (map (lambda (a) (cons (%value a %sorted-by) a)) activities)])
    (let-values ([(known unknown) (partition (lambda (k) (and (car k) (not (equal? "" (car k))))) keyed)])
      (map cdr (append (list-sort (lambda (a b) (before? (car a) (car b))) known) unknown)))))

(define (%words text)
  (let loop ([chars (string->list (string-downcase text))] [word '()] [words '()])
    (let ([ended (if (null? word) words (cons (list->string (reverse word)) words))])
      (cond
        [(null? chars) ended]
        [(char-whitespace? (car chars)) (loop (cdr chars) '() ended)]
        [else (loop (cdr chars) (cons (car chars) word) words)]))))

(define (%contains? text word)
  (let ([n (string-length word)])
    (let loop ([i 0])
      (and (fx<= (fx+ i n) (string-length text))
           (or (string=? word (substring text i (fx+ i n))) (loop (fx+ i 1)))))))

(define (%searched a)
  (string-downcase
    (format "~a ~a ~a ~a" (activities/text:title a) (activities/text:sport-name (activities/store:activity-sport a))
      (activities/text:date-and-time (activities/store:activity-local-start a)) (or (activities/store:activity-notes a) ""))))

(define (%matching activities text)
  (let ([words (%words text)])
    (if (null? words)
        activities
        (filter (lambda (a) (let ([searched (%searched a)]) (for-all (lambda (w) (%contains? searched w)) words))) activities))))

;; Newest first, so those that can overlap one follow it, up to the
;; longest time an activity takes.
(define (%count-files! activities)
  (hashtable-clear! %files)
  (let ([longest (fold-left (lambda (longest a) (max longest (or (activities/store:figure a 'elapsed-time) 0))) 0 activities)])
    (let loop ([rest activities])
      (when (pair? rest)
        (let ([a (car rest)])
          (let next ([others (cdr rest)])
            (when (and (pair? others)
                       (<= (- (activities/store:activity-start a) (activities/store:activity-start (car others))) longest))
              (when (activities/store:overlap? a (car others))
                (for-each (lambda (x) (hashtable-update! %files (activities/store:activity-id x) (lambda (n) (+ n 1)) 1))
                  (list a (car others))))
              (next (cdr others)))))
        (loop (cdr rest))))))

(define (%refuse node edit) #f)

(define %filtering? #f)

;; A line break would hide what is before it.
(define (%filter-edit? node edit)
  (and %filtering?
       (let ([doc (buffers:piece-document (buffers:edit-inserted edit))]) (= 1 (document:line doc (document:length doc))))))

(define (%draw-quiet node view) (haml (:span.activities-quiet (views:draw-children view node))))

(define (%attribute node key) (document:node-attribute node key #f))

(define (%draw-route id)
  (let ([path (%route id)])
    (haml (:span.activities-route
            (when path
              (:svg ([viewBox (format "0 0 ~a ~a" route-width route-height)] [aria-hidden "true"]) (:path ([d path]))))))))

(define (%draw-name node view)
  (let ([files (%attribute node 'files)])
    (list
      (%draw-route (%attribute node 'id))
      (haml (:span.activities-name ([data-made (and (%attribute node 'made) "true")])
              (:span.activities-title (views:draw-children view node))
              (when files (:span.activities-tag (number->string files) " files")))))))

(define (%draw-cell node view)
  (let* ([part (%attribute node 'part)] [unit (%attribute node 'unit)])
    (haml (:span ([class (format "activities-~a" part)])
            (views:draw-children view node) (when unit (:small unit))))))

;; A mark asks every keymap what a click does, so the rows of a draw share
;; one.
(define %row-mark (make-thread-parameter #f))

;; An hour is one length down the whole list, so times compare across
;; sports, which distances do not.
(define (%draw-row node view)
  (let ([time (%attribute node 'time)] [point (views:point view)])
    (haml (:li.activities-row ([data-sport (%attribute node 'sport)]
                               [aria-current (and (fx< (document:node-start node) point (document:node-end node)) "true")]
                               [style (string-append "--activities-hours:" (%attribute node 'hours))]
                               [data-tuna-at (or (%row-mark) (views:keymap-mark row-keymap))])
            (views:draw-children view node)
            (:span.activities-bar ([title time] [aria-hidden "true"]) (:i))))))

(define (%draw-note node view) (haml (:li.activities-note (views:draw-children view node))))

(define (%draw-filter-text node view) (haml (:span.activities-filter-text (views:draw-children view node))))

(define (%draw-filter node view)
  (haml (:li.activities-filter ([data-editing (and %filtering? "true")])
          (:span.activities-filter-field ([data-tuna-at (and (not %filtering?) (views:keymap-mark filter-click-keymap "edit"))])
            (icons:icon 'search "/") (views:draw-children view node))
          (:button.ui-action ([type "button"] [tabindex "-1"] [aria-label "Clear the filter"] [title "Clear the filter  c"]
                              [data-tuna-at (views:keymap-mark filter-click-keymap "clear")])
            (icons:icon 'close "×")))))

;; A month sticks to the top while its rows pass under it. Where the first
;; row drawn is inside a month, its name is drawn above that row.
(define (%draw-list node view)
  (let ([month #f])
    (haml (:ul.ui-list.activities-list ([data-dated (and (eq? %sorted-by 'date) "true")])
            (parameterize ([%row-mark (views:keymap-mark row-keymap)])
              (views:draw-children view node
              (lambda (child html)
                (let ([its (and (document:node? child) (%attribute child 'month))])
                  (cond
                    [(or (not its) (equal? its month)) html]
                    [else
                     (set! month its)
                     (if (equal? its (%attribute child 'key)) html (list (%heading its) html))])))))))))

(define (%heading content) (haml (:li.ui-list-heading.activities-month (:span content))))

(define (%draw-month node view) (%heading (views:draw-children view node)))

(buffers:define-kind %list (content nodes) (consent %refuse) (draw %draw-list))
(buffers:define-kind %row (whole) (consent %refuse) (draw %draw-row))
(buffers:define-kind %month (whole) (stops none) (consent %refuse) (draw %draw-month))
(buffers:define-kind %cell (inline) (draw %draw-cell))
(buffers:define-kind %title (inline) (draw %draw-name))
(buffers:define-kind %quiet (inline) (draw %draw-quiet))
(buffers:define-kind %note (consent %refuse) (draw %draw-note))
(buffers:define-kind %filter (whole) (stops children) (consent %refuse) (draw %draw-filter))
(buffers:define-kind %filter-text (inline) (consent %filter-edit?) (draw %draw-filter-text))

(define (%one-line text) (list->string (map (lambda (c) (if (or (char<? c #\space) (char=? c #\delete)) #\space c)) (string->list text))))

;; Cells end in a tab, which the page does not show, so that rows copied
;; are columns wherever they are put.
(define (%row-datum a month)
  (let* ([sport (activities/store:activity-sport a)] [id (activities/store:activity-id a)] [when (activities/store:activity-local-start a)]
         [figure (lambda (name) (activities/store:figure a name))]
         [distance (figure 'distance)] [time (or (%moving a) 0)] [speed (figure 'average-speed)]
         [climb (figure 'climb)] [heart (figure 'average-heart-rate)] [files (hashtable-ref %files id #f)]
         [cell (lambda (part unit . content) (apply %cell (list (cons 'part part) (cons 'unit unit)) content))]
         [shown (lambda (v text-of) (if (and v (> v 0)) (text-of v) ""))]
         [day (zoned-date-time-day when)])
    (%row (list (cons 'key id) (cons 'sport (symbol->string sport)) (cons 'time (activities/text:clock time))
                (cons 'hours (format "~,3f" (inexact (/ time 3600)))) (cons 'month month))
      (if (eq? %sorted-by 'date)
          (cell 'date #f (%quiet '() (string-append (activities/text:short (activities/text:weekday when)) " ")) (number->string day) "\t")
          (cell 'date #f (activities/text:short-date when) "\t"))
      (cell 'sport #f (activities/text:sport-word sport) "\t")
      (%title (list (cons 'id id) (cons 'made (not (activities/store:activity-name a))) (cons 'files files))
        (%one-line (activities/text:title a)) "\t")
      (cell 'distance (and distance (> distance 0) (string-append " " (activities/text:length-unit)))
        (shown distance activities/text:length-text) "\t")
      (cell 'time #f (activities/text:clock time) "\t")
      (if (and speed (> speed 0))
          (cell 'pace #f (activities/text:rate-text sport speed) (%quiet '() (string-append " " (activities/text:rate-unit sport))) "\t")
          (cell 'pace #f "\t"))
      (cell 'climb #f (shown climb activities/text:height-text) "\t")
      (cell 'heart #f (shown heart activities/text:count))
      "\n")))

;; Only a list in order of date has its months together.
(define (%row-datums)
  (let ([dated? (eq? %sorted-by 'date)])
    (let loop ([rest %shown] [month #f] [out '()])
      (if (null? rest)
          (reverse out)
          (let* ([when (activities/store:activity-local-start (car rest))]
                 [its (and dated? (format "~a ~a" (activities/text:month when) (zoned-date-time-year when)))]
                 [row (%row-datum (car rest) its)])
            (loop (cdr rest) its
              (if (equal? its month) (cons row out) (cons* row (%month (list (cons 'key its) (cons 'month its)) its "\n") out))))))))

(define (%note-text)
  (cond
    [(pair? %activities) "No activity matches"]
    [%read? "No activities yet. Press i to import a file, or I a folder."]
    [else "Reading…"]))

(define (%filter-datum text) (%filter '((key . filter)) (%filter-text '() text) "\n"))

(define (%datums)
  (append
    (if (or %filtering? (not (string=? "" (filter-text)))) (list (%filter-datum (filter-text))) '())
    (if (null? %shown)
        (list (%note '((key . note)) (%note-text) "\n"))
        (%row-datums))))

(define (%root b) (document:token (buffers:document b) 0))

(define (%children b)
  (let ([root (%root b)] [found '()])
    (document:for-each-child root (fx+ (document:node-start root) 1) (fx- (document:node-end root) 1)
      (lambda (child at) (when (document:node? child) (set! found (cons child found)))))
    (reverse found)))

(define (%key node) (%attribute node 'key))

(define (%child-keyed children key) (find (lambda (n) (equal? key (%key n))) children))

(define (%child-at children point)
  (find (lambda (n) (and (fx< point (document:node-end n)) (not (string? (%key n))))) children))

(define (%filter-range b)
  (let ([line (find (lambda (n) (eq? 'filter (%key n))) (%children b))])
    (if line
        (let ([field (document:token (buffers:document b) (fx+ (document:node-start line) 1))])
          (cons (fx+ (document:node-start field) 1) (fx- (document:node-end field) 1)))
        #f)))

(define (filter-text)
  "Returns what the list is filtered by, or the empty text."
  (let* ([b (buffer)] [range (and b (%filter-range b))])
    (if range (buffers:text-between (buffers:document b) (car range) (cdr range)) "")))

;; A row that changed its place is made anew there, which leaves a cursor
;; behind, so each view's cursor is put back in its row.
(define (%places b)
  (let ([children (%children b)])
    (map (lambda (view)
           (let* ([point (views:point view)] [node (%child-at children point)])
             (list view (and node (%key node)) (if node (fxmax 1 (fx- point (document:node-start node))) 1))))
      (views:showing b))))

(define (%place-in node offset) (fxmin (fx+ (document:node-start node) offset) (fx- (document:node-end node) 2)))

(define (%go-to! view node offset) (views:set-point! view (%place-in node offset)))

(define (%restore-places! b places)
  (let ([children (%children b)])
    (for-each
      (lambda (place)
        (let* ([view (car place)] [point (views:point view)] [same (%child-keyed children (cadr place))]
               [node (or same (%child-at children point) (car (reverse children)))])
          (unless (fx< (document:node-start node) point (document:node-end node)) (%go-to! view node (if same (caddr place) 1)))))
      places)))

(define %filtered-by "")

(define (%write! b)
  (set! %filtered-by (filter-text))
  (set! %shown (%ordered (%matching %activities %filtered-by)))
  (let ([places (%places b)])
    (buffers:with-read-only-inhibited b (buffers:reconcile! b (%root b) (%datums)))
    (%restore-places! b places)))

(define (%first-row b) (find (lambda (n) (let ([key (%key n)]) (or (fixnum? key) (eq? key 'note)))) (%children b)))

(define (%show-first! b)
  (let ([row (%first-row b)])
    (for-each (lambda (view) (%go-to! view row 1) (views:place! view 1 'start)) (views:showing b))))

(define %read? #f)
(define %reader #f)
(define %again? #f)

(define (%at-work? task) (and task (not (eq? (task-state task) 'done))))

;; A folder's import changes the activities many times a second.
(define %rest-while-importing 1/2)

(define (%importing?) (let-values ([(done total again?) (activities/importing:progress)]) (and done #t)))

(define (%read!)
  (let ([found (activities/store:activities)] [b (buffer)])
    (when b
      (set! %read? #t)
      (set! %activities found)
      (%count-files! found)
      (%write! b)
      (%find-routes!))))

(define (refresh!)
  "Reads the activities again and shows them, soon."
  (set! %again? #t)
  (unless (%at-work? %reader)
    (set! %reader
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (let loop ()
                (when (and %again? (buffer))
                  (set! %again? #f)
                  (%read!)
                  (when (%importing?) (timers:sleep %rest-while-importing))
                  (loop))))))))))

(define (%changed ids) (when (buffer) (refresh!)))

(define (%units-changed) (let ([b (buffer)]) (when b (%write! b))))

;; An activity's figures are kept with its route, which they tell apart
;; from the one before a newer reader read its file again.
(define %routes (make-eqv-hashtable))

(define (%route id) (let ([kept (hashtable-ref %routes id #f)]) (and kept (cdr kept))))

(define (%route-key a) (map (lambda (name) (activities/store:figure a name)) '(elapsed-time distance climb)))

(define (%route-known? a)
  (let ([kept (hashtable-ref %routes (activities/store:activity-id a) #f)]) (and kept (equal? (car kept) (%route-key a)))))

(define %route-finder #f)

(define %routes-at-once 40)

(define (%take n items) (if (fx> (length items) n) (list-head items n) items))

(define (%route-of a series)
  (let ([latitude (assq 'latitude series)] [longitude (assq 'longitude series)])
    (and latitude longitude (route-path (cdr latitude) (cdr longitude)))))

(define (%find-routes!)
  (unless (%at-work? %route-finder)
    (set! %route-finder
      (spawn-task
        (lambda (restore)
          (let loop ()
            (let ([wanted (%take %routes-at-once (remp %route-known? %activities))])
              (when (and (pair? wanted) (buffer))
                (for-each
                  (lambda (a path) (hashtable-set! %routes (activities/store:activity-id a) (cons (%route-key a) path)))
                  wanted (activities/store:map-samples %route-of wanted 'latitude 'longitude))
                (loop)))))))))

(define (open!)
  "Returns the buffer *Activities*, made if there is none, and reads the activities."
  (or (buffer)
      (let ([b (buffers:make %name (%list '() (%note '((key . note)) "Reading…\n")))])
        (buffers:set-silent! b #t)
        (modes:set-major-mode mode b)
        (buffers:set-read-only! b #t)
        (set! %filtering? #f)
        (set! %filtered-by "")
        (set! %read? #f)
        (refresh!)
        (activities/importing:read-stale!)
        b)))

(define (%check-view who view)
  (unless (and (views:view? view) (eq? (views:buffer view) (buffer))) (assertion-violation who "not a view of the list" view)))

(define (activity-at view)
  "Returns the activity of the row that VIEW's point is in, or #f."
  (%check-view 'activities/list:activity-at view)
  (let ([node (%child-at (%children (buffer)) (views:point view))])
    (and node (find (lambda (a) (eqv? (%key node) (activities/store:activity-id a))) %shown))))

(define (shows? id) (exists (lambda (a) (eqv? id (activities/store:activity-id a))) %shown))

(define (neighbour id n)
  "Returns the activity N rows below the one of ID, or #f; above it for a negative N."
  (let loop ([rest %shown] [above '()])
    (cond
      [(null? rest) #f]
      [(eqv? id (activities/store:activity-id (car rest)))
       (let ([rows (if (< n 0) above (cdr rest))] [k (- (abs n) 1)]) (and (< -1 k (length rows)) (list-ref rows k)))]
      [else (loop (cdr rest) (cons (car rest) above))])))

;; A view goes back to a buffer where it left it, whatever the buffer's
;; last point, so a list no view shows is shown for the moment.
(define (select! id view)
  "Puts point on the row of ID, if it is there, in every view of the list, or in VIEW for when it shows the list again."
  (let* ([b (buffer)] [row (and b (%child-keyed (%children b) id))] [views (if b (views:showing b) '())])
    (when row
      (if (pair? views)
          (for-each (lambda (view) (%go-to! view row 1)) views)
          (let ([shown (views:buffer view)])
            (views:set-buffer! view b)
            (%go-to! view row 1)
            (when shown (views:set-buffer! view shown)))))))

(define (sort-by! column reverse?)
  (%check-column 'activities/list:sort-by! column)
  (set! %sorted-by column)
  (set! %reversed? (and reverse? #t))
  (let ([b (buffer)])
    (when b
      (%write! b)
      (%show-first! b))))

(define %filter-before "")

(modes:define-minor-mode takes-filter? "Whether the filter of the list of activities takes text."
  (state () (and %filtering? (eq? (buffers:current) (buffer))))
  (depth -10)
  (keymap filter-keymap))

(define (start-filter!)
  "Takes text to filter the list by."
  (let ([b (buffer)])
    (unless %filtering? (set! %filter-before (filter-text)))
    (set! %filtering? #t)
    (buffers:set-read-only! b #f)
    (%write! b)
    (let ([end (cdr (%filter-range b))]) (for-each (lambda (view) (views:set-point! view end)) (views:showing b)))))

(define (%set-filter! b text)
  (let ([range (%filter-range b)])
    (when range
      (buffers:with-read-only-inhibited b
        (buffers:splice! b (car range) (cdr range) (document:from-utf8 (string->utf8 text)))))))

(define (end-filter! text)
  "Keeps TEXT as the filter, or for #f what was typed, and puts point on the first row it leaves."
  (let ([b (buffer)])
    (when text (%set-filter! b text))
    (set! %filtering? #f)
    (buffers:set-read-only! b #t)
    (%write! b)
    (%show-first! b)))

(define (cancel-filter!) "Puts back the filter from before typing." (end-filter! %filter-before))

;; A raise here would skip the advice inside, which draws every client.
(define (%batch-ended ended)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (report c)])
    (let ([b (and %filtering? (buffer))])
      (when (and b (not (string=? %filtered-by (filter-text)))) (%write! b))))
  (ended))

(define (%killed b) (when (string=? %name (buffers:name b)) (set! %filtering? #f)))

(define (%key-of-each-column)
  (map (lambda (binding) (cons (cdr binding) (car binding))) (keys:bindings keymap)))

(define %sort-commands (make-eq-hashtable))

(define (set-sort-command! column command)
  "Says that COMMAND sorts by COLUMN, for the key a heading's title tells."
  (%check-column 'activities/list:set-sort-command! column)
  (hashtable-set! %sort-commands column command))

(define (%heading-title column sorted?)
  (let* ([key (assq (hashtable-ref %sort-commands column #f) (%key-of-each-column))]
         [text (if sorted? "Reverse the order" (string-append "Sort by " (string-downcase (column-name column))))])
    (if key (string-append text "  " (cdr key)) text)))

(define (%down?) (if (memq %sorted-by '(sport name)) %reversed? (not %reversed?)))

(define (%draw-heading column)
  (let* ([sorted? (eq? column %sorted-by)]
         [text (case column
                 [(distance) (string-append "Distance, " (activities/text:length-unit))]
                 [(climb) (string-append "Climb, " (activities/text:height-unit))]
                 [else (column-name column)])])
    (haml (:span ([class (format "activities-~a" column)])
            (:button ([type "button"] [tabindex "-1"] [title (%heading-title column sorted?)]
                      [aria-sort (and sorted? (if (%down?) "descending" "ascending"))]
                      [data-tuna-at (views:keymap-mark heading-keymap (symbol->string column))])
              text (when sorted? (icons:icon (if (%down?) 'arrow-down 'arrow-up) (if (%down?) "↓" "↑"))))))))

(define %hours-drawn 24)

(define (%show-headings view)
  (and (eq? (views:buffer view) (buffer))
       (haml (:span.activities-headings
               (:span.activities-columns ([data-dated (and (eq? %sorted-by 'date) "true")])
                 (map %draw-heading columns)
                 (:span.activities-bar ([aria-hidden "true"])
                   (map (lambda (h) (haml (:span.activities-hour (format "~a h" (+ h 1))))) (iota %hours-drawn))))))))

(define (%describe-position view)
  (let ([all (length %activities)] [shown (length %shown)] [by (string-downcase (column-name %sorted-by))])
    (if (= all shown) (format "~a by ~a" all by) (format "~a of ~a by ~a" shown all by))))

(ui:define-segment headings (show %show-headings))

(define (%set-local-options)
  (options:set-local! views:wrap-lines #f header-line:least-columns 73 views:position-description %describe-position
    ;; A row has some thirty elements, so two screens beyond each edge make
    ;; half a megabyte of every screen, and one still outruns the wheel.
    views:drawn-screens 1
    ;; The room a month's name takes from the rows under it.
    views:scroll-margin 2))

(hooks:add! mode-hook %set-local-options)
(tables:set! header-line:segments headings (header-line:moving 10))
(tables:set! web:stylesheets 'activities-list "list.css")
(hooks:add! activities/store:changed %changed)
(hooks:add! buffers:killed %killed)
(hooks:add! activities/text:units-changed %units-changed)
(advice-add! batch-ended %batch-ended)
;; A row takes two lines in a narrow view.
(keys:remap! keymap editing:next-line editing:next-logical-line)
(keys:remap! keymap editing:previous-line editing:previous-logical-line)
