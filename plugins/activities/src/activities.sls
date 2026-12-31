#!tuna
(plugin activities)
(import (activities store) (activities importing) (activities text) (activities results) (activities list) (activities page)
        (commands) (ask) (buffers) (editing) (keys) (layout) (views) (ui) (transient) (status-line) (haml) (paths) (files) (hooks) (options) (tables))

;; Only a folder the user asked for is told of when done, not a run that
;; reads stale originals again.
(define %folder-asked? #f)

(define (%here? path)
  (or (string=? "/" (paths:computer path))
      (begin (ask:message "Activities are imported from this computer only") #f)))

(define (%added-or-known path outcome)
  (let ([found (activities/store:outcome-activities outcome)])
    (cond
      [(null? found) (path-last path)]
      [(null? (cdr found)) (activities/text:title (car found))]
      [else (format "~a activities from ~a" (length found) (path-last path))])))

(define (%said path outcome)
  (case (activities/store:outcome-status outcome)
    [(unread) (activities/results:refusal (path-last path) (activities/store:outcome-reason outcome))]
    [(known deleted)
     (let ([found (activities/store:outcome-activities outcome)])
       (format "Already here: ~a" (if (pair? found) (activities/text:title (car found)) (path-last path))))]
    [(added)
     (let* ([found (activities/store:outcome-activities outcome)]
            [subject (%added-or-known path outcome)]
            [distance (and (pair? found) (null? (cdr found)) (activities/store:figure (car found) 'distance))])
       (cond
         [(and (pair? found) (null? (cdr found)) (pair? (activities/results:joined outcome)))
          (format "Imported another recording of ~a" subject)]
         [distance (format "Imported ~a, ~a" subject (activities/text:distance distance))]
         [else (format "Imported ~a" subject)]))]))

(commands:define-command (import-file [path (ask:file-name "Import activity: ")])
  "Imports the activity file at PATH, and says what came of it."
  (let ([path (files:expanded-path path)])
    (when (%here? path)
      (let ([extension (activities/store:extension path)])
        (if (not (tables:ref activities/store:formats extension))
            (ask:message (if extension
                             (format "Nothing reads .~a files" extension)
                             (format "Nothing reads ~a" (path-last path))))
            (begin
              (ask:message (%said path (activities/store:import-file! path)))
              (activities/importing:read-stale!)))))))

(commands:define-command (import-folder [path (ask:file-name "Import activities in folder: ")])
  "Imports every activity file under the folder at PATH, showing how it goes in *activities import*."
  (let ([path (files:expanded-path path)])
    (when (%here? path)
      (set! %folder-asked? #t)
      (activities/importing:import-folder! path)
      (layout:display-buffer (activities/results:buffer)))))

(commands:define-command (stop-import)
  "Stops an import after the file in hand, and called again, at once."
  (activities/importing:stop!))

(define (%say-when-done)
  (let-values ([(done total again?) (activities/importing:progress)])
    (when (and %folder-asked? (not done))
      (set! %folder-asked? #f)
      (ask:message (activities/results:closing-line)))))


(define (%in-list?) (let ([b (buffers:current)]) (and b (eq? b (activities/list:buffer)))))

(define (%check-list who) (unless (%in-list?) (error who "Not the list of activities")))

(commands:define-command (show)
  "Shows the list of activities."
  (let* ([b (activities/list:open!)] [shown (layout:reuse-view b)])
    (if shown (layout:select! shown) (layout:switch-to-buffer b))))

(commands:define-command (sort-by [column (%read-column)])
  "Sorts the activities by COLUMN, the newest, the longest and the fastest first; again reverses them."
  (%check-list 'activities:sort-by)
  (activities/list:sort-by! column (and (eq? column (activities/list:sorted-by)) (not (activities/list:reversed?)))))

(define (%read-column)
  (ask:choice "Sort by: "
    (map (lambda (column) (cons (string-downcase (activities/list:column-name column)) column)) activities/list:columns)))

(commands:define-command (sort-by-date) "Sorts the activities by date; again reverses them." (sort-by 'date))
(commands:define-command (sort-by-sport) "Sorts the activities by sport; again reverses them." (sort-by 'sport))
(commands:define-command (sort-by-name) "Sorts the activities by name; again reverses them." (sort-by 'name))
(commands:define-command (sort-by-distance) "Sorts the activities by distance; again reverses them." (sort-by 'distance))
(commands:define-command (sort-by-time) "Sorts the activities by moving time; again reverses them." (sort-by 'time))
(commands:define-command (sort-by-pace) "Sorts the activities by average speed; again reverses them." (sort-by 'pace))
(commands:define-command (sort-by-climb) "Sorts the activities by climb; again reverses them." (sort-by 'climb))
(commands:define-command (sort-by-heart-rate) "Sorts the activities by average heart rate; again reverses them." (sort-by 'heart))

(commands:define-command (sort-by-next)
  "Sorts the activities by the column after the one they are sorted by, and after the last by the first."
  (let ([rest (cdr (memq (activities/list:sorted-by) activities/list:columns))])
    (sort-by (if (null? rest) (car activities/list:columns) (car rest)))))

(commands:define-command (reverse-order)
  "Reverses the order of the activities."
  (%check-list 'activities:reverse-order)
  (activities/list:sort-by! (activities/list:sorted-by) (not (activities/list:reversed?))))

;; The headings are drawn beside the view, so a click on one is in the
;; layout's own buffer.
(define (%clicked-view who event)
  (unless (keys:event? event) (assertion-violation who "not a mouse event" event))
  (let* ([posn (keys:event-start event)] [node (views:posn-node posn)] [view (views:posn-view posn)])
    (if (and node view (eq? (views:buffer view) layout:buffer)) (layout:part-view node) view)))

(define (%run-in! view command) (layout:select! view) (views:with-view view (commands:run command)))

(commands:define-command (sort-by-clicked [event (keys:command-event)])
  "Sorts the activities by the column whose heading was clicked; again reverses them."
  (let ([view (%clicked-view 'activities:sort-by-clicked event)] [part (views:posn-part (keys:event-start event))])
    (when (and view part)
      (layout:select! view)
      (views:with-view view (sort-by (string->symbol part))))))

(commands:define-command (start-filter)
  "Takes text to filter the activities by: those with every word of it in their name, sport, date or notes stay."
  (%check-list 'activities:start-filter)
  (activities/list:start-filter!))

(commands:define-command (finish-filter)
  "Keeps the filter as typed, and goes to the first activity it leaves."
  (%check-list 'activities:finish-filter)
  (activities/list:end-filter! #f))

(commands:define-command (cancel-filter)
  "Puts back the filter from before typing, and goes to the first activity."
  (%check-list 'activities:cancel-filter)
  (activities/list:cancel-filter!))

(commands:define-command (clear-filter)
  "Shows every activity again."
  (%check-list 'activities:clear-filter)
  (activities/list:end-filter! ""))

(commands:define-command (press-filter [event (keys:command-event)])
  "Edits the filter clicked, or clears it when its mark was clicked."
  (let ([view (%clicked-view 'activities:press-filter event)])
    (when view (%run-in! view (if (equal? "clear" (views:posn-part (keys:event-start event))) clear-filter start-filter)))))

(define (%in-page?) (activities/page:page? (buffers:current)))

(define (%page who) (if (%in-page?) (buffers:current) (error who "Not the page of an activity")))

(define (%activity who)
  (cond
    [(%in-page?) (activities/page:activity (buffers:current))]
    [(and (%in-list?) (activities/list:activity-at (views:current)))]
    [else (error who "No activity here")]))

(define (%check-activity who v) (unless (activities/store:activity? v) (assertion-violation who "not an activity" v)))

(define (%in-this-view b) (layout:switch-to-buffer b))

(define (%in-other-view b) (layout:select! (layout:display-buffer b layout:display-in-other-view)))

(define (%beside b) (layout:display-buffer b layout:display-in-other-view))

(commands:define-command (open [activity (%activity 'activities:open)])
  "Shows ACTIVITY, the one at point, on a page of its own."
  (%check-activity 'activities:open activity)
  (%in-this-view (activities/page:open! activity)))

(commands:define-command (open-in-other-view [activity (%activity 'activities:open-in-other-view)])
  "Shows ACTIVITY, the one at point, in another view and selects that view."
  (%check-activity 'activities:open-in-other-view activity)
  (%in-other-view (activities/page:open! activity)))

(commands:define-command (display [activity (%activity 'activities:display)])
  "Shows ACTIVITY, the one at point, in another view and leaves the list selected."
  (%check-activity 'activities:display activity)
  (%beside (activities/page:open! activity))
  (void))

;; A view whose part was deleted shows its buffer until the batch ends.
(define (%on-screen? b) (exists layout:view-node (views:showing b)))

(define (%close! b) (when (and (buffers:live? b) (not (%on-screen? b)) (not (activities/page:writing? b))) (buffers:kill! b)))

;; The page left is closed, or reading the list to its end would leave a
;; buffer an activity.
(define (%go-to-neighbour! who n)
  (let* ([b (%page who)] [a (activities/page:activity b)])
    (unless (activities/list:buffer) (error who "The list of activities is closed"))
    (let ([next (activities/list:neighbour (activities/store:activity-id a) n)])
      (if (not next)
          (ask:message
            (cond
              [(not (activities/list:shows? (activities/store:activity-id a))) "The list's filter leaves this activity out"]
              [(> n 0) "No next activity"]
              [else "No previous activity"]))
          (let ([new (activities/page:open! next)])
            (activities/list:select! (activities/store:activity-id next) (layout:selected-view))
            (when (activities/page:page? b) (activities/page:look-alike! new b))
            (%in-this-view new)
            (%close! b))))))

(commands:define-command (next-activity [n (commands:prefix-number)])
  "Shows the activity N rows down in the list, and closes this one."
  (%go-to-neighbour! 'activities:next-activity n))

(commands:define-command (previous-activity [n (commands:prefix-number)])
  "Shows the activity N rows up in the list, and closes this one."
  (%go-to-neighbour! 'activities:previous-activity (- n)))

(commands:define-command (quit)
  "Closes the page, and shows what its view showed before."
  (let ([b (%page 'activities:quit)])
    (layout:quit-view)
    (%close! b)))

(define (%set-axis! b axis)
  (unless (activities/page:by-distance? b) (error 'activities:toggle-axis "This activity has no distance"))
  (activities/page:set-axis! b axis))

(commands:define-command (toggle-axis)
  "Draws the graphs over time, or over distance."
  (let ([b (%page 'activities:toggle-axis)]) (%set-axis! b (if (eq? 'time (activities/page:axis b)) 'distance 'time))))

(define (%check-mapped who b) (unless (activities/page:mapped? b) (error who "This activity has no map")))

(commands:define-command (color-track)
  "Colours the track on the map by the next of the graphs, and after the last in one colour again."
  (let ([b (%page 'activities:color-track)])
    (%check-mapped 'activities:color-track b)
    (let* ([series (map car (activities/page:graphs b))] [now (activities/page:tint b)] [rest (if now (cdr (memq now series)) series)])
      (activities/page:set-tint! b (and (pair? rest) (car rest))))))

(define (%choose-lap! who n)
  (let* ([b (%page who)] [count (activities/page:lap-count b)] [now (activities/page:lap b)])
    (when (= count 0) (error who "This activity has no laps"))
    (activities/page:choose-lap! b (max 0 (min (- count 1) (cond [now (+ now n)] [(> n 0) (- n 1)] [else (+ count n)]))))))

(commands:define-command (next-lap [n (commands:prefix-number)])
  "Marks the lap N after the one marked, on the graphs, in the table and on the map."
  (%choose-lap! 'activities:next-lap n))

(commands:define-command (previous-lap [n (commands:prefix-number)])
  "Marks the lap N before the one marked, on the graphs, in the table and on the map."
  (%choose-lap! 'activities:previous-lap (- n)))

(define %step 1/200)

(commands:define-command (cursor-forward [n (commands:prefix-number)])
  "Moves the cursor of the graphs and its mark on the map on, by N two-hundredths of the whole."
  (activities/page:move-cursor! (%page 'activities:cursor-forward) (* n %step)))

(commands:define-command (cursor-backward [n (commands:prefix-number)])
  "Moves the cursor of the graphs and its mark on the map back, by N two-hundredths of the whole."
  (activities/page:move-cursor! (%page 'activities:cursor-backward) (- (* n %step))))

(commands:define-command (clear-marks)
  "Takes away the cursor of the graphs and the mark on a lap."
  (activities/page:clear-choices! (%page 'activities:clear-marks))
  (keys:keyboard-quit))

(define %rows-a-step 3)

(commands:define-command (scroll-forward [n (commands:prefix-number)])
  "Scrolls the page forward by a few lines."
  (views:scroll-up (* n %rows-a-step)))

(commands:define-command (scroll-backward [n (commands:prefix-number)])
  "Scrolls the page back by a few lines."
  (views:scroll-down (* n %rows-a-step)))

;; More lines than any page has, since views tells no end of a page to
;; scroll to.
(define %all-lines 1000000)

(commands:define-command (scroll-to-start)
  "Scrolls the page to its start."
  (views:scroll-down %all-lines))

(commands:define-command (scroll-to-end)
  "Scrolls the page to its end."
  (views:scroll-up %all-lines))

(commands:define-command (refresh)
  "Reads the list, or the activity of the page, again. Both follow every change by themselves."
  (cond
    [(%in-list?) (activities/list:refresh!)]
    [else (activities/page:refresh! (%page 'activities:refresh))]))

(define (%revert-by-refresh) (options:set-local! buffers:revert-function refresh))

(define (%called a) (format "~a, ~a" (activities/text:title a) (activities/text:short-date (activities/store:activity-local-start a))))

(define (%read-name who)
  (let ([a (%activity who)])
    (values a (ask:line-with-history (format "Rename ~a to: " (%called a)) (or (activities/store:activity-name a) "") #f))))

(define (%blank? text) (for-all char-whitespace? (string->list text)))

(commands:define-command (rename [(activity name) (%read-name 'activities:rename)])
  "Names ACTIVITY, the one shown or at point, NAME, or for an empty one gives it back the name of its file."
  (%check-activity 'activities:rename activity)
  (unless (string? name) (assertion-violation 'activities:rename "not a string" name))
  (activities/store:rename! activity (if (%blank? name) #f name)))

(commands:define-command (write-notes)
  "Writes the notes of the activity shown or at point, on its page, until C-c C-c keeps them."
  (unless (%in-page?) (open (%activity 'activities:write-notes)))
  (let ([view (layout:selected-view)]) (activities/page:start-notes! (views:buffer view) view)))

(commands:define-command (keep-notes)
  "Keeps the notes as they are written."
  (activities/page:keep-notes! (%page 'activities:keep-notes)))

(commands:define-command (cancel-notes)
  "Puts back the notes from before they were written."
  (activities/page:cancel-notes! (%page 'activities:cancel-notes)))

(commands:define-command (delete [activity (%activity 'activities:delete)])
  "Deletes ACTIVITY, the one shown or at point, with all its recordings, once the user agrees. Their files are kept, and importing one by name brings it back."
  (%check-activity 'activities:delete activity)
  (when (ask:y-or-n? (let ([n (%recording-count activity)])
                       (if (= n 1)
                           (format "Delete ~a? " (%called activity))
                           (format "Delete ~a and its ~a recordings? " (%called activity) n))))
    (activities/store:delete! activity)
    (ask:message (format "Deleted ~a" (%called activity)))))

;; ---- the recordings of an activity

(define (%recording-count a) (length (activities/store:activity-recording-ids a)))

(define (%check-several who a)
  (when (= 1 (%recording-count a)) (error who "This activity has one recording")))

(define (%recording-choices offered recordings)
  (map (lambda (r)
         (vector (activities/page:recording-label r recordings) r
           (format "~a, ~a long" (string-upcase (activities/store:recording-format r))
             (activities/text:clock (or (activities/store:recording-figure r 'elapsed-time) 0)))))
    offered))

(define (%read-main who)
  (let ([a (%activity who)])
    (%check-several who a)
    (let ([recordings (activities/store:recordings a)])
      (values a (activities/store:recording-id
                  (ask:choice (format "Judge ~a by: " (%called a))
                    (%recording-choices (remp activities/store:recording-main? recordings) recordings)))))))

(commands:define-command (choose-main [(activity recording) (%read-main 'activities:choose-main)])
  "Has ACTIVITY, the one shown or at point, judged by RECORDING, the id of one of its recordings, which lends it what it has."
  (%check-activity 'activities:choose-main activity)
  (activities/store:choose-main! activity recording))

(define (%read-split who)
  (let ([a (%activity who)])
    (%check-several who a)
    (values a (activities/store:recording-id
                (let ([recordings (activities/store:recordings a)])
                  (ask:choice (format "Split off from ~a: " (%called a)) (%recording-choices recordings recordings)))))))

(commands:define-command (split [(activity recording) (%read-split 'activities:split)])
  "Makes of RECORDING, the id of one of ACTIVITY's recordings, an activity of its own, for good."
  (%check-activity 'activities:split activity)
  (activities/store:split! activity recording)
  (ask:message (format "Split off from ~a, as a workout of its own" (%called activity))))

;; As many as a list to type in can hold.
(define %most-offered 100)

(define (%unique choices)
  (let ([seen (make-hashtable string-hash string=?)])
    (map (lambda (c)
           (let* ([label (vector-ref c 0)] [n (+ 1 (hashtable-ref seen label 0))])
             (hashtable-set! seen label n)
             (if (= n 1) c (vector (format "~a (~a)" label n) (vector-ref c 1) (vector-ref c 2)))))
      choices)))

(define (%activity-choice a)
  (let ([distance (activities/store:figure a 'distance)] [elapsed (activities/store:figure a 'elapsed-time)]
        [start (activities/store:activity-local-start a)])
    (vector (format "~a, ~a" (activities/text:title a) (activities/text:date-and-time start)) a
      (format "~a~a" (if distance (string-append (activities/text:distance distance) ", ") "")
        (activities/text:clock (or elapsed 0))))))

(define (%read-join who)
  (let* ([a (%activity who)] [near (activities/store:nearest a %most-offered)])
    (when (null? near) (error who "No other activity to join"))
    (values a (ask:choice (format "Join to ~a: " (%called a)) (%unique (map %activity-choice near))))))

(commands:define-command (join [(activity other) (%read-join 'activities:join)])
  "Puts the recordings of OTHER, one of the activities nearest in time, in ACTIVITY, the one shown or at point, for good."
  (%check-activity 'activities:join activity)
  (%check-activity 'activities:join other)
  (activities/store:join! activity other)
  (ask:message (format "Joined to ~a" (%called activity))))

(define (%ordinal n) (case n [(1) "1st"] [(2) "2nd"] [(3) "3rd"] [else (format "~ath" n)]))

(define (%read-source)
  (let ([order (activities/store:source-order)] [sources (activities/store:sources)])
    (when (null? sources) (error 'activities:order-sources "No recording says its source"))
    (ask:choice
      (if (null? order)
          "Prefer the recordings of: "
          (format "Prefer, before ~a: " (%joined order)))
      (append
        (map (lambda (source)
               (let loop ([rest order] [n 1])
                 (cond
                   [(null? rest) (vector source source "")]
                   [(string=? source (car rest)) (vector source source (%ordinal n))]
                   [else (loop (cdr rest) (+ n 1))])))
          sources)
        (if (null? order) '() (list (vector "No order" #f "the order is cleared")))))))

(define (%joined names)
  (fold-left (lambda (all name) (string-append all ", " name)) (car names) (cdr names)))

(commands:define-command (order-sources [source (%read-source)])
  "Prefers the recordings of SOURCE, a device or program, before the others, or for #f clears the order. The order says which recording an activity is judged by where none was chosen."
  (if source
      (begin
        (activities/store:prefer-source! source)
        (ask:message (format "Preferred: ~a" (%joined (activities/store:source-order)))))
      (begin
        (activities/store:clear-source-order!)
        (ask:message "The order of sources is cleared"))))

(ui:define-action filter-action (title "Filter") (icon 'search "/") (command start-filter))
(ui:define-action import-action (title "Import a file") (icon 'add "+") (command import-file))
(ui:define-action previous-action (title "Previous activity") (icon 'chevron-up "↑") (command previous-activity))
(ui:define-action next-action (title "Next activity") (icon 'chevron-down "↓") (command next-activity))
(ui:define-action rename-action (title "Rename") (icon 'edit "R") (command rename))
(ui:define-action notes-action (title "Write notes") (icon 'note "N") (command write-notes))
(ui:define-action delete-action (title "Delete") (icon 'trash "D") (command delete))

(transient:define-menu list-menu "What the list of activities shows, and what is done with the activity at point.")
(transient:define-menu page-menu "What the page of an activity shows, and what is done with it.")

(commands:define-command (show-menu)
  "Shows the menu of everything the list or the page can do."
  (cond
    [(%in-list?) (transient:show! list-menu)]
    [(%in-page?) (transient:show! page-menu)]
    [else (error 'activities:show-menu "Not the list or the page of an activity")]))

(ui:define-action menu-action (title "Menu") (icon 'menu "≡") (command show-menu))

;; In groups, of which a narrow view, with no room for all, leaves out those
;; marked seldom, and a phone's those marked often too.
(define %list-actions (list (list "activities-often" filter-action) (list "activities-seldom" import-action) (list "activities-always" menu-action)))
(define %page-actions
  (list (list "activities-often" previous-action next-action) (list "activities-seldom" rename-action notes-action delete-action)
        (list "activities-always" menu-action)))

(define (%actions-of view)
  (let ([b (views:buffer view)])
    (cond
      [(not b) '()]
      [(eq? b (activities/list:buffer)) %list-actions]
      [(activities/page:page? b) %page-actions]
      [else '()])))

(tables:define-table button-keymap "Clicks on the buttons in the status line of the list and the page of an activity.")

(define (%action-name action) (symbol->string (commands:command-name (ui:action-command action))))

(define (%show-buttons view)
  (let ([groups (%actions-of view)])
    (and (pair? groups)
         (haml (:span.activities-buttons
                 (map (lambda (group)
                        (haml (:span ([class (car group)])
                                (ui:draw-actions view (cdr group) (lambda (a) (views:keymap-mark button-keymap (%action-name a)))))))
                   groups))))))

(ui:define-segment buttons (show %show-buttons))

(commands:define-command (press-button [event (keys:command-event)])
  "Runs the command of the button clicked, in its view."
  (let* ([view (%clicked-view 'activities:press-button event)] [name (views:posn-part (keys:event-start event))]
         [action (and view (find (lambda (a) (equal? name (%action-name a))) (apply append (map cdr (%actions-of view)))))])
    (when action (%run-in! view (ui:action-command action)))))

(define (%after text prefix)
  (let ([n (string-length prefix)])
    (and (>= (string-length text) n) (string=? prefix (substring text 0 n)) (substring text n (string-length text)))))

(commands:define-command (press-page [event (keys:command-event)])
  "Does what the part of the page clicked is for: marks a lap or clears its mark, colours the track, changes the axis, writes the notes, or chooses, splits off, joins or orders recordings."
  (let* ([view (%clicked-view 'activities:press-page event)] [part (views:posn-part (keys:event-start event))])
    (when (and view part)
      (layout:select! view)
      (views:with-view view
        (let ([b (%page 'activities:press-page)])
          (cond
            [(%after part "lap:") => (lambda (n) (let ([n (string->number n)]) (activities/page:choose-lap! b (and (not (eqv? n (activities/page:lap b))) n))))]
            [(%after part "tint:") =>
             (lambda (series) (let ([series (string->symbol series)]) (activities/page:set-tint! b (and (not (eq? series (activities/page:tint b))) series))))]
            [(%after part "along:") => (lambda (axis) (%set-axis! b (string->symbol axis)))]
            [(%after part "main:") =>
             (lambda (id) (choose-main (activities/page:activity b) (string->number id)))]
            [(%after part "split:") =>
             (lambda (id) (split (activities/page:activity b) (string->number id)))]
            [(string=? part "join") (commands:run join)]
            [(string=? part "sources") (commands:run order-sources)]
            [(string=? part "notes") (write-notes)]))))))

(define (%read-value question choices) (ask:choice question (map (lambda (c) (cons c c)) choices)))

;; A value past the last choice comes as #f, and is the first again.
(define (%choice-entry key description choices current choose!)
  (transient:variable key description current choices (lambda (v) (choose! (or v (car ((if (procedure? choices) choices (lambda () choices))))))) %read-value))

(define (%with-value name value) (format "~a (~a)" name value))

(define (%importing?) (let-values ([(done total again?) (activities/importing:progress)]) (and done #t)))

(define (%add-recordings-group! menu)
  (transient:add! menu "Recordings"
    (transient:shown-if %has-several? (transient:command "m" "Choose the main one" choose-main))
    (transient:shown-if %has-several? (transient:command "u" "Split one off" split))
    (transient:command "j" "Join another workout" join)
    (transient:command "S" "Order sources" order-sources)))

(define (%add-import-group! menu)
  (transient:add! menu "Import"
    (transient:command "i" "A file" import-file)
    (transient:command "I" "A folder" import-folder)
    (transient:shown-if %importing? (transient:staying-command "x" "Stop" stop-import))))

(define (%axis-text) (if (eq? 'time (activities/page:axis (buffers:current))) "time" "distance"))

(define %one-colour "one colour")

(define (%tint-choices) (cons %one-colour (map (lambda (g) (string-downcase (cdr g))) (activities/page:graphs (buffers:current)))))

(define (%tint-text)
  (let* ([b (buffers:current)] [g (assq (activities/page:tint b) (activities/page:graphs b))]) (if g (string-downcase (cdr g)) %one-colour)))

(define (%choose-tint! text)
  (let* ([b (buffers:current)] [g (find (lambda (g) (string=? text (string-downcase (cdr g)))) (activities/page:graphs b))])
    (activities/page:set-tint! b (and g (car g)))))

(define (%has-map?) (and (%in-page?) (activities/page:mapped? (buffers:current))))

(define (%has-axes?) (and (%in-page?) (activities/page:by-distance? (buffers:current))))

(define (%has-laps?) (and (%in-page?) (> (activities/page:lap-count (buffers:current)) 0)))

(define (%has-several?)
  (let ([a (cond [(%in-page?) (activities/page:activity (buffers:current))]
                 [(%in-list?) (activities/list:activity-at (views:current))]
                 [else #f])])
    (and a (> (%recording-count a) 1))))


(define (%bind-click! keymap command)
  (for-each (lambda (key) (keys:bind! keymap key command)) '("<mouse-1>" "<double-mouse-1>"))
  (for-each (lambda (key) (keys:bind! keymap key keys:ignore)) '("<down-mouse-1>" "<double-down-mouse-1>" "<drag-mouse-1>")))

(keys:bind! activities/list:keymap "/" start-filter)
(keys:bind! activities/list:keymap "c" clear-filter)
(keys:bind! activities/list:keymap "n" editing:next-logical-line)
(keys:bind! activities/list:keymap "p" editing:previous-logical-line)
(for-each
  (lambda (key column command)
    (keys:bind! activities/list:keymap key command)
    (activities/list:set-sort-command! column command))
  '("s d" "s t" "s n" "s l" "s m" "s p" "s c" "s h") activities/list:columns
  (list sort-by-date sort-by-sport sort-by-name sort-by-distance sort-by-time sort-by-pace sort-by-climb sort-by-heart-rate))
(keys:bind! activities/list:keymap "s s" sort-by)
(keys:bind! activities/list:keymap "R" reverse-order)
(for-each (lambda (key command) (keys:bind! activities/list:filter-keymap key command))
  '("<printing-char>" "SPC" "DEL" "RET" "TAB" "<home>" "<end>")
  (list editing:self-insert editing:self-insert editing:delete-backward-char finish-filter keys:ignore
        editing:move-beginning-of-line editing:move-end-of-line))
;; modes:special gives editing:self-insert's keys to keys:undefined, in
;; whichever keymap binds them.
(keys:remap! activities/list:filter-keymap editing:self-insert editing:self-insert)
(for-each (lambda (pair) (keys:remap! activities/list:filter-keymap (car pair) (cdr pair)))
  (list (cons keys:keyboard-quit cancel-filter) (cons editing:next-line finish-filter) (cons editing:previous-line finish-filter)))

(%bind-click! activities/list:heading-keymap sort-by-clicked)
(%bind-click! activities/list:filter-click-keymap press-filter)
(%bind-click! activities/page:click-keymap press-page)
(%bind-click! button-keymap press-button)
(for-each (lambda (key) (keys:bind! activities/list:row-keymap key open)) '("<mouse-1>" "<mouse-2>"))
(for-each (lambda (key command) (keys:bind! activities/list:keymap key command))
  '("RET" "o" "C-o") (list open open-in-other-view display))
(for-each (lambda (key command) (keys:bind! activities/page:keymap key command))
  '("M-n" "M-p" "n" "p" "<right>" "<left>" "t" "c" "q")
  (list next-activity previous-activity next-lap previous-lap cursor-forward cursor-backward toggle-axis color-track quit))
(for-each (lambda (pair) (keys:remap! activities/page:keymap (car pair) (cdr pair)))
  (list (cons keys:keyboard-quit clear-marks) (cons editing:next-line scroll-forward) (cons editing:previous-line scroll-backward)
        (cons editing:beginning-of-buffer scroll-to-start) (cons editing:end-of-buffer scroll-to-end)
        (cons editing:forward-char cursor-forward) (cons editing:backward-char cursor-backward)))
(for-each
  (lambda (keymap)
    (for-each (lambda (key command) (keys:bind! keymap key command))
      '("r" "N" "d" "i" "I" "?" "m" "u" "j" "S")
      (list rename write-notes delete import-file import-folder show-menu choose-main split join order-sources)))
  (list activities/list:keymap activities/page:keymap))
(for-each (lambda (key command) (keys:bind! activities/page:notes-keymap key command))
  '("<printing-char>" "SPC" "DEL" "RET" "<left>" "<right>" "<home>" "<end>" "C-c C-c" "C-c C-k")
  (list editing:self-insert editing:self-insert editing:delete-backward-char editing:newline editing:backward-char editing:forward-char
        editing:move-beginning-of-line editing:move-end-of-line keep-notes cancel-notes))
;; The page's own keymap gives these another meaning.
(for-each (lambda (command) (keys:remap! activities/page:notes-keymap command command))
  (list editing:self-insert editing:next-line editing:previous-line editing:beginning-of-buffer editing:end-of-buffer
        editing:forward-char editing:backward-char keys:keyboard-quit))

(hooks:add! activities/list:mode-hook %revert-by-refresh)
(hooks:add! activities/page:mode-hook %revert-by-refresh)

(transient:add! list-menu "Show"
  (transient:staying-command "s" (lambda () (%with-value "Sort by" (string-downcase (activities/list:column-name (activities/list:sorted-by))))) sort-by-next)
  (%choice-entry "R" "Reversed" '("on" "off") (lambda () (if (activities/list:reversed?) "on" "off"))
    (lambda (v) (activities/list:sort-by! (activities/list:sorted-by) (string=? v "on"))))
  (transient:command "/" (lambda () (%with-value "Filter" (if (string=? "" (activities/list:filter-text)) "none" (activities/list:filter-text)))) start-filter)
  (transient:shown-if (lambda () (not (string=? "" (activities/list:filter-text)))) (transient:staying-command "c" "Clear the filter" clear-filter)))
(transient:add! list-menu "Activity at point"
  (transient:command "RET" "Open" open)
  (transient:command "o" "Open in another view" open-in-other-view)
  (transient:command "C-o" "Show in another view" display)
  (transient:command "r" "Rename" rename)
  (transient:command "N" "Write notes" write-notes)
  (transient:command "d" "Delete" delete))
(%add-recordings-group! list-menu)
(%add-import-group! list-menu)

(transient:add! page-menu "Show"
  (transient:shown-if %has-axes? (%choice-entry "t" "Graphs over" '("distance" "time") %axis-text (lambda (v) (%set-axis! (buffers:current) (string->symbol v)))))
  (transient:shown-if %has-map? (%choice-entry "c" "Track coloured by" %tint-choices %tint-text %choose-tint!))
  (transient:shown-if %has-laps? (transient:staying-command "n" "Next lap" next-lap))
  (transient:shown-if %has-laps? (transient:staying-command "p" "Previous lap" previous-lap))
  (transient:staying-command "<right>" "Cursor forward" cursor-forward)
  (transient:staying-command "<left>" "Cursor back" cursor-backward)
  (transient:staying-command "C-g" "Clear both" clear-marks))
(for-each
  (lambda (key action)
    (transient:add! page-menu "Map"
      (transient:shown-if %has-map? (transient:staying-command key (ui:action-title action) (ui:action-command action)))))
  '("+" "-" "0") activities/page:map-actions)
(transient:add! page-menu "Activity"
  (transient:command "M-n" "Next" next-activity)
  (transient:command "M-p" "Previous" previous-activity)
  (transient:command "r" "Rename" rename)
  (transient:command "N" "Write notes" write-notes)
  (transient:command "d" "Delete" delete)
  (transient:command "q" "Close" quit))
(%add-recordings-group! page-menu)
(%add-import-group! page-menu)

(for-each (lambda (command) (tables:set! commands:command-modes command (list activities/list:mode)))
  (list sort-by sort-by-next sort-by-date sort-by-sport sort-by-name sort-by-distance sort-by-time sort-by-pace sort-by-climb sort-by-heart-rate
        reverse-order start-filter clear-filter open open-in-other-view display))
(for-each (lambda (command) (tables:set! commands:command-modes command (list activities/page:mode)))
  (list next-activity previous-activity quit toggle-axis color-track next-lap previous-lap cursor-forward cursor-backward clear-marks
        scroll-forward scroll-backward scroll-to-start scroll-to-end keep-notes cancel-notes))
(for-each (lambda (command) (tables:set! commands:command-modes command (list activities/list:mode activities/page:mode)))
  (list rename write-notes delete refresh show-menu choose-main split join))
;; Their keys are in the list and the page, but they work anywhere.
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list import-file import-folder show stop-import order-sources))
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list sort-by-clicked finish-filter cancel-filter press-filter press-button press-page))
(tables:set! status-line:segments buttons (status-line:right 20))
(hooks:add! activities/importing:progressed %say-when-done)
