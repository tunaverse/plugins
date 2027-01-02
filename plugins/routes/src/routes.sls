#!tuna
(plugin routes)
(import (routes model) (routes screen) (routes page) (routes list) (routes form) (brouter) (timers) (activities text) (map) (plugins)
        (buffers) (views) (layout) (editing) (commands) (keys) (modes) (ask) (files) (hooks) (options) (tables) (transient)
        (web))

(define %self (current-owner))

(define (%get alist key) (cdr (assq key alist)))

;;; Where a command is

(define (%on-page who)
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (unless (and b (routes/page:page? b)) (error who "Not on the page of a route"))
    view))

(define (%planning who)
  (%on-page who)
  (when (routes/page:viewing) (error who "A saved route is only looked at; press e to change it")))

(define (%selected who)
  (%planning who)
  (or (routes/page:selected) (error who "No point is selected")))

(define (%points) (let ([s (routes/page:summary)]) (if s (%get s 'points) '())))

(define (%sport) (%get (routes/page:summary) 'sport))

(define (%preferences) (%get (routes/page:summary) 'preferences))

(define (%redraw . ignored)
  (when (routes/page:buffer) (routes/page:redraw!)))

;;; Showing

(define (%display! b)
  (let ([shown (layout:reuse-view b)])
    (if shown (layout:select! shown) (layout:switch-to-buffer b))))

(define (%show-page! id)
  (let ([b (routes/page:make!)])
    (routes/page:show! id)
    (%display! b)))

(commands:define-command (plan)
  "Opens the route planner on the route being planned."
  (%show-page! #f))

(commands:define-command (show)
  "Lists the saved routes."
  (%display! (routes/list:open!)))

;;; Gestures on the route

(commands:define-command (undo)
  "Takes back the last gesture on the route."
  (%planning 'routes:undo)
  (unless (routes/model:undo!) (ask:message "Nothing to undo")))

(commands:define-command (redo)
  "Does again the gesture last taken back."
  (%planning 'routes:redo)
  (unless (routes/model:redo!) (ask:message "Nothing to redo")))

(commands:define-command (reverse)
  "Turns the route round."
  (%planning 'routes:reverse)
  (routes/model:reverse!))

(commands:define-command (close-loop)
  "Adds a stretch from the last point back to the first."
  (%planning 'routes:close-loop)
  (routes/model:close-loop!))

(commands:define-command (out-and-back)
  "Comes back to the start the way the route went."
  (%planning 'routes:out-and-back)
  (unless (%one-way?) (error 'routes:out-and-back "The route already returns to its start"))
  (routes/model:out-and-back!))

(define (%one-way?) (not (routes/screen:loop? (%points))))

(define (%points-text n) (format "~a point~a" n (if (= n 1) "" "s")))

(commands:define-command (clear)
  "Empties the route, once the user agrees; one undo brings it back."
  (%planning 'routes:clear)
  (let ([n (length (routes/model:points))])
    (when (or (= n 0) (ask:y-or-n? (format "Clear this route and its ~a? " (%points-text n))))
      (routes/page:select! #f)
      (routes/model:clear!))))

;;; Choices

(commands:define-command (choices)
  "Opens or closes the choices of sport and ways."
  (%planning 'routes:choices)
  (routes/page:choose! (not (routes/page:choosing?))))

(define (%set-preference! key value)
  (routes/model:set-preferences! (map (lambda (p) (if (eq? (car p) key) (cons key value) p)) (%preferences))))

(define (%toggle-avoid! what)
  (let ([avoid (%get (%preferences) 'avoid)])
    (%set-preference! 'avoid (if (memq what avoid) (remq what avoid) (cons what avoid)))))

(define (%read-label question labels)
  (ask:choice question (map (lambda (l) (cons (cdr l) (car l))) labels)))

(commands:define-command (set-sport [sport (%read-label "Sport: " routes/screen:sport-labels)])
  "Sets the sport and works the route out again."
  (%planning 'routes:set-sport)
  (routes/model:set-sport! sport))

(commands:define-command (toggle-shortest)
  "Takes the shortest ways, or the best again."
  (%planning 'routes:toggle-shortest)
  (%set-preference! 'way (if (eq? (%get (%preferences) 'way) 'shortest) 'best 'shortest)))

(commands:define-command (set-surface [surface (%read-label "Surface: " '((any . "Any") (paved . "Paved") (unpaved . "Unpaved")))])
  "Sets the surface the ways should have."
  (%planning 'routes:set-surface)
  (%set-preference! 'surface surface))

(commands:define-command (set-trail-grade [grade (ask:choice "Hardest trail: " (map (lambda (n) (cons (format "T~a" n) n)) '(1 2 3 4 5 6)))])
  "Sets the hardest grade of trail taken on foot."
  (%planning 'routes:set-trail-grade)
  (%set-preference! 'trail grade))

(commands:define-command (toggle-signed)
  "Prefers signed routes, or no longer."
  (%planning 'routes:toggle-signed)
  (%set-preference! 'signed (not (%get (%preferences) 'signed))))

(commands:define-command (avoid-main-roads)
  "Avoids main roads, or no longer."
  (%planning 'routes:avoid-main-roads)
  (%toggle-avoid! 'main-roads))

(commands:define-command (avoid-hills)
  "Avoids hills, or no longer."
  (%planning 'routes:avoid-hills)
  (%toggle-avoid! 'hills))

(commands:define-command (avoid-steps)
  "Avoids steps, or no longer."
  (%planning 'routes:avoid-steps)
  (%toggle-avoid! 'steps))

(commands:define-command (avoid-ferries)
  "Avoids ferries, or no longer."
  (%planning 'routes:avoid-ferries)
  (%toggle-avoid! 'ferries))

(define (%change-speed! by)
  (let* ([sport (%sport)]
         ;; A step is half a unit as shown.
         [step (* 0.5 (/ (activities/text:length-metres) 1000.0))])
    (routes/model:set-speed! sport (max step (+ (routes/model:speed sport) (* by step))))))

(commands:define-command (faster)
  "Raises the speed on the flat that the times of this sport are worked out from."
  (%on-page 'routes:faster)
  (%change-speed! 1))

(commands:define-command (slower)
  "Lowers the speed on the flat that the times of this sport are worked out from."
  (%on-page 'routes:slower)
  (%change-speed! -1))

;;; Downloads

(define %download #f)

(define (%asked-needs)
  (if (routes/page:ask-download?)
      (routes/model:needs)
      (let ([names (routes/page:nearby-names)])
        (filter (lambda (need) (member (brouter:need-name need) names)) (routes/model:neighbour-needs)))))

(commands:define-command (download)
  "Downloads what the route needs, once, after the question on the page."
  (%planning 'routes:download)
  (unless (or (routes/page:ask-download?) (routes/page:ask-nearby?)) (error 'routes:download "Nothing needs downloading"))
  (unless (routes/page:downloading?)
    (let ([needs (%asked-needs)])
      (routes/page:set-downloading! 0)
      (%redraw)
      (call-as-owner %self
        (lambda ()
          ;; No dynamic-wind, whose exit a task's every pause would run.
          (set! %download
            (spawn-task
              (lambda (restore)
                (guard (c [(not (or (cancelled? c) (warning-only? c)))
                           (ask:message (format "The download failed: ~a"
                                          (if (message-condition? c) (condition-message c) c)))])
                  ;; One at a time, to show which is being downloaded.
                  (for-each (lambda (need i)
                              (routes/page:set-downloading! i)
                              (%redraw)
                              (brouter:fetch! (list need)))
                    needs (iota (length needs)))
                  (routes/model:downloaded! needs))
                (routes/page:set-downloading! #f)
                (%redraw))))
          (spawn-task
            (lambda (restore)
              (let watch ()
                (timers:sleep 0.5)
                (when (routes/page:downloading?)
                  (%redraw)
                  (watch))))))))))

(commands:define-command (cancel-download)
  "Stops the download for the route; what has arrived of a map area is dropped."
  (unless (routes/page:downloading?) (error 'routes:cancel-download "Nothing is being downloaded"))
  (brouter:stop-fetch!)
  (cancel-task %download)
  (routes/page:set-downloading! #f)
  (%redraw)
  (ask:message "Download cancelled"))

(commands:define-command (not-now)
  "Stops asking for the map areas beside the route until Tuna restarts."
  (%planning 'routes:not-now)
  (routes/page:decline-nearby!)
  (%redraw))

(commands:define-command (straight-only)
  "Draws the route with straight lines instead of downloading what ways need."
  (%planning 'routes:straight-only)
  (routes/model:set-sport! 'hand))

;;; The search field

;; An empty route's map may show a whole country, where a route's first place
;; in view would still not be found. Paths are drawn from zoom 11.
(define (%show-arrival! at first?)
  (let* ([m (routes/page:the-map)] [view (map:camera m)])
    (if (and first? (or (not view) (< (vector-ref view 2) 11)))
        (map:set-camera! m (car at) (cdr at) 13)
        (map:pan-to! m at))))

(define (%add! at name insert?)
  (routes/page:stop-find!)
  (let ([first? (null? (%points))])
    (if insert?
        (routes/model:insert-point! at name)
        (routes/model:add-point! at name))
    (%show-arrival! at first?)))

(commands:define-command (find)
  "Takes a place, an address or coordinates to search for."
  (%planning 'routes:find)
  (routes/page:start-find!))

(commands:define-command (find-cancel)
  "Leaves the search field."
  (%on-page 'routes:find-cancel)
  (routes/page:stop-find!))

(define (%add-chosen! insert?)
  (let ([found (routes/page:chosen)])
    (unless found (error 'routes:find "Search first"))
    ;; Coordinates name nothing, as routes/model:plan! has them.
    (%add! (%get found 'position)
      (and (not (equal? (%get found 'kind) "coordinates")) (routes/model:found (%get found 'name)))
      insert?)))

(commands:define-command (find-confirm)
  "Searches for what the field holds, or adds the place chosen among those found at the end."
  (%planning 'routes:find-confirm)
  (let ([text (routes/page:field-text)])
    (cond
      [(pair? (routes/page:found)) (%add-chosen! #f)]
      [(string=? text "") (routes/page:stop-find!)]
      [else
       (routes/page:set-found! text 'searching)
       (let ([near (routes/page:middle)])
         (call-as-owner %self
           (lambda ()
             (spawn-task
               (lambda (restore)
                 (let ([found (guard (c [(not (or (cancelled? c) (warning-only? c)))
                                         (ask:message (format "The search failed: ~a" (if (message-condition? c) (condition-message c) c)))
                                         #f])
                                (routes/model:search text near))])
                   (when (and (routes/page:finding?) (string=? text (routes/page:field-text)))
                     (routes/page:set-found! text found))))))))])))

(commands:define-command (find-add-on-way)
  "Adds the place chosen into the stretch nearest to it."
  (%planning 'routes:find-add-on-way)
  (%add-chosen! #t))

(commands:define-command (find-next)
  "Chooses the place found after."
  (%on-page 'routes:find-next)
  (routes/page:move-choice! 1))

(commands:define-command (find-previous)
  "Chooses the place found before."
  (%on-page 'routes:find-previous)
  (routes/page:move-choice! -1))

(commands:define-command (add-here)
  "Adds the place where this device is at the end of the route."
  (%planning 'routes:add-here)
  (routes/page:set-locating! #t)
  (map:ask-location! (routes/page:the-map)))

(define (%read-place question)
  (let ([places (routes/model:places)])
    (when (null? places) (error 'routes:add-saved-place "No places are saved yet"))
    (ask:choice question (map (lambda (p) (cons (car p) p)) places))))

(commands:define-command (add-saved-place [place (%read-place "Add saved place: ")])
  "Adds a saved place at the end of the route."
  (%planning 'routes:add-saved-place)
  (%add! (cdr place) (car place) #f))

(commands:define-command (save-place)
  "Asks the name to keep the selected point under, to be found by it."
  (let* ([i (%selected 'routes:save-place)] [p (list-ref (%points) i)] [position (%get p 'position)])
    (%ask-name! 'point "Save as a place" (%get p 'name)
      (lambda (name)
        (if name
            (begin (routes/model:save-place! name position)
                   (ask:message (format "Saved the place ~a" name)))
            (ask:message "A place needs a name; none was saved"))))))

(commands:define-command (delete-saved-place [place (%read-place "Forget saved place: ")])
  "Forgets a saved place."
  (routes/model:delete-place! (car place)))

;;; Points

;; A point the user turns to is brought into view; one an edit leaves selected
;; is not.
(define (%turn-to! i)
  (routes/page:select! i)
  (map:pan-to! (routes/page:the-map) (%get (list-ref (%points) i) 'position)))

(define (%move-selection! by)
  (%on-page 'routes:next-point)
  (let ([n (length (%points))] [i (routes/page:selected)])
    (when (> n 0)
      (%turn-to! (if i (max 0 (min (- n 1) (+ i by))) (if (> by 0) 0 (- n 1)))))))

(commands:define-command (next-point)
  "Selects the point after."
  (%move-selection! 1))

(commands:define-command (previous-point)
  "Selects the point before."
  (%move-selection! -1))

;; What was clicked, so that a card opens there; a key gives none.
(define (%clicked-at)
  (let ([e (keys:command-event)])
    (and (keys:event? e) (keys:event-start e))))

(define (%ask-name! for title name keep)
  (routes/form:show! (views:current) (%clicked-at) for title (or name "") #f
    (lambda (name note) (keep name))))

(define (%name! i)
  (let ([p (list-ref (%points) i)])
    (routes/form:show! (views:current) (%clicked-at) 'point (format "Point ~a" (+ i 1))
      (or (%get p 'name) "") (or (%get p 'note) "")
      (lambda (name note)
        (when (< i (length (routes/model:points)))
          (routes/model:describe-point! i name note))))))

(commands:define-command (name-point)
  "Names the selected point and writes its note."
  (%name! (%selected 'routes:name-point)))

(define (%toggle-straight! i)
  (let ([stretches (routes/page:stretches)])
    (unless (< i (length stretches)) (error 'routes:toggle-straight "No stretch follows the last point"))
    (routes/model:set-straight! i (not (eq? (%get (list-ref stretches i) 'kind) 'straight)))))

(commands:define-command (toggle-straight)
  "Makes the stretch after the selected point straight, or follow ways again; downloads nothing when the page asks to."
  (if (routes/page:ask-download?)
      (commands:run straight-only)
      (%toggle-straight! (%selected 'routes:toggle-straight))))

(define (%move-point! i by)
  (let ([j (+ i by)])
    (when (< -1 j (length (%points)))
      (routes/model:reorder-point! i j)
      (routes/page:select! j))))

(commands:define-command (move-point-earlier)
  "Moves the selected point earlier in the route."
  (%move-point! (%selected 'routes:move-point-earlier) -1))

(commands:define-command (move-point-later)
  "Moves the selected point later in the route."
  (%move-point! (%selected 'routes:move-point-later) 1))

(define (%delete! i)
  (routes/model:delete-point! i)
  (let ([n (- (length (%points)) 1)])
    (routes/page:select! (and (routes/page:selected) (> n 0) (min i (- n 1))))))

(commands:define-command (delete-point)
  "Deletes the marked points, or else the selected one; their neighbours are joined."
  (%planning 'routes:delete-point)
  (let* ([marked (routes/page:marked-points)]
         ;; A loop's return goes with its start and counts for nothing.
         [count (let ([points (%points)]) (- (length points) (if (routes/screen:loop? points) 1 0)))])
    (cond
      [(null? marked) (%delete! (%selected 'routes:delete-point))]
      [(or (exists (lambda (i) (not (memv i marked))) (iota count))
           (ask:y-or-n? (format "Delete all ~a? " (%points-text count))))
       (routes/model:delete-points! marked)
       (routes/page:select! #f)])))

(commands:define-command (mark-point)
  "Marks the selected point, to delete several at once, and selects the next."
  (routes/page:toggle-mark! (%selected 'routes:mark-point))
  (%move-selection! 1))

(define (%start-here! i)
  (unless (routes/screen:loop? (%points)) (error 'routes:start-here "Only a loop can start elsewhere"))
  (routes/model:set-start! i)
  (routes/page:select! 0))

(commands:define-command (start-here)
  "Starts the loop at the selected point."
  (%start-here! (%selected 'routes:start-here)))

;; A point no way reaches is joined both ways, in one gesture.
(define (%go-straight! i)
  (let ([n (length (routes/page:stretches))])
    (routes/model:set-straight! (filter (lambda (k) (< -1 k n)) (list (- i 1) i)) #t)))

(define (%far-point who)
  (%planning who)
  (let ([points (%points)] [i (routes/page:selected)])
    (cond
      [(and i (%get (list-ref points i) 'far)) i]
      [(exists (lambda (k) (and (%get (list-ref points k) 'far) k)) (iota (length points)))]
      [else (error who "No point is far from a way")])))

(commands:define-command (snap-point)
  "Moves a point that no way reaches to the nearest way."
  (routes/model:snap-point! (%far-point 'routes:snap-point)))

(commands:define-command (go-straight)
  "Joins a point that no way reaches with straight lines."
  (%go-straight! (%far-point 'routes:go-straight)))

(define (%far-points)
  (let ([points (%points)])
    (filter (lambda (i) (%get (list-ref points i) 'far)) (iota (length points)))))

(commands:define-command (snap-points)
  "Moves every point that no way reaches to the nearest way."
  (%planning 'routes:snap-points)
  (routes/model:snap-points!))

;; Both stretches beside each such point, in one gesture.
(commands:define-command (straight-points)
  "Joins every point that no way reaches with straight lines."
  (%planning 'routes:straight-points)
  (let ([n (length (routes/page:stretches))] [far (%far-points)])
    (routes/model:set-straight!
      (filter (lambda (k) (or (memv k far) (memv (+ k 1) far))) (iota n))
      #t)))

(commands:define-command (delete-far-points)
  "Deletes every point that no way reaches, asking first when there are several."
  (%planning 'routes:delete-far-points)
  (let ([far (%far-points)])
    (when (or (null? (cdr far)) (ask:y-or-n? (format "Delete the ~a off any way? " (%points-text (length far)))))
      (routes/model:delete-points! far)
      (routes/page:select! #f))))

(commands:define-command (next-colouring)
  "Colours the line, the profile and the lengths the next way."
  (%on-page 'routes:next-colouring)
  (routes/page:next-colouring!))

(commands:define-command (next-kind)
  "Brings out the next kind in the lengths, and after the last none."
  (%on-page 'routes:next-kind)
  (routes/page:next-kind!))

(commands:define-command (next-warning)
  "Shows on the map what the next warning is about."
  (%on-page 'routes:next-warning)
  (let ([places (routes/page:next-warning!)])
    (cond [(not places) (ask:message "Nothing to look out for")]
          [(pair? places) (map:fit-places! (routes/page:the-map) places)])))

(commands:define-command (toggle-line)
  "Hides the line on the map, or shows it again."
  (%on-page 'routes:toggle-line)
  (routes/page:toggle-line!))

(commands:define-command (retry)
  "Works out again every stretch that failed."
  (%planning 'routes:retry)
  (routes/model:retry!))

;;; What would replace the route being planned

(define (%may-replace-draft?)
  (or (not (routes/model:draft-changed?))
      (let ([summary (routes/model:summary)])
        (case (ask:multiple-choice
                (format "~a, ~a, is not saved.  " (%get summary 'title) (%points-text (length (%get summary 'points))))
                (list (ask:option "s" "save it" 'save) (ask:option "g" "go on without saving" 'go)
                      (ask:option "c" "cancel" 'cancel)))
          [(save) (if (%get summary 'id) (routes/model:save!) (routes/model:save-as! (%read-name "Save as"))) #t]
          [(go) #t]
          [else #f]))))

;;; Saved routes, from the page

(commands:define-command (save)
  "Saves the route over the one it was opened or saved as; asks the name of one not saved yet."
  (%planning 'routes:save)
  (let ([summary (routes/model:summary)])
    (if (or (%get summary 'id) (null? (%get summary 'points)))
        (begin (routes/model:save!) (ask:message "Saved"))
        (%ask-route-name! "Save the route" routes/model:save-as! "Saved ~a" (%get summary 'title)))))

(define (%read-name question)
  (let ([title (%get (routes/model:summary) 'title)])
    (ask:line (format "~a (default ~a): " question title) title)))

(define (%ask-route-name! title keep done current)
  (%ask-name! 'route title current
    (lambda (name)
      (let ([name (or name current)])
        (keep name)
        (ask:message (format done name))))))

(commands:define-command (save-as)
  "Asks a name and saves the route as a new one."
  (%planning 'routes:save-as)
  (%ask-route-name! "Save a copy" routes/model:save-as! "Saved ~a"
    (routes/model:copy-name (%get (routes/model:summary) 'title))))

(commands:define-command (rename)
  "Asks the route's name, that of the saved route looked at where one is."
  (%on-page 'routes:rename)
  (let ([id (routes/page:viewing)])
    (if id
        (%ask-route-name! "Rename the route" (lambda (name) (routes/model:rename! id name)) "Renamed to ~a"
          (%get (routes/page:summary) 'title))
        (%ask-route-name! "Rename the route" routes/model:set-name! "Renamed to ~a" (%get (routes/model:summary) 'title)))))

(define (%gpx-path title)
  (let* ([name (string-append (list->string (map (lambda (c) (if (char=? c #\/) #\- c)) (string->list title))) ".gpx")]
         [path (files:expanded-path (ask:new-file-name (format "Export ~a as GPX to: " title) (files:directory) name))])
    (cond
      [(file-directory? path)
       (string-append path (if (char=? #\/ (string-ref path (- (string-length path) 1))) "" "/") name)]
      [(string=? "" (path-extension path)) (string-append path ".gpx")]
      [else path])))

(define (%export! id title)
  (let ([path (%gpx-path title)])
    (if (and (not (commands:prefix-argument)) (files:kind path)
             (not (ask:y-or-n? (format "File ~a exists; overwrite? " (files:abbreviated-path path)))))
        (ask:message "Not exported")
        (begin
          (routes/model:export-gpx! path id)
          (ask:message (format "Wrote ~a" path))))))

(commands:define-command (export-gpx)
  "Writes the route on the page to a GPX file."
  (%on-page 'routes:export-gpx)
  (if (null? (routes/page:stretches))
      (ask:message "Nothing to export")
      (%export! (routes/page:viewing) (%get (routes/page:summary) 'title))))

(define (%import-path)
  (files:expanded-path (ask:file-name "Import GPX: ")))

(commands:define-command (import-gpx [path (%import-path)])
  "Makes a GPX file the route being planned, and shows it, asking first about a route not saved."
  (when (%may-replace-draft?)
    (routes/model:import-gpx! path)
    (%show-page! #f)
    (routes/page:refit!)))

(commands:define-command (change)
  "Starts changing the saved route looked at, asking first about a route not saved."
  (%on-page 'routes:change)
  (let ([id (routes/page:viewing)])
    (unless id (error 'routes:change "This is the route being planned"))
    (when (%may-replace-draft?)
      (routes/model:open! id)
      (routes/page:show! #f))))

(commands:define-command (copy)
  "Copies the saved route looked at, and shows the copy."
  (%on-page 'routes:copy)
  (let ([id (routes/page:viewing)])
    (unless id (error 'routes:copy "This is the route being planned"))
    (routes/page:show! (routes/model:copy! id))))

(commands:define-command (delete-route)
  "Deletes the saved route looked at, once the user agrees, and goes to the list, where u takes it back."
  (%on-page 'routes:delete-route)
  (let ([id (routes/page:viewing)])
    (unless id (error 'routes:delete-route "This is the route being planned"))
    (when (ask:y-or-n? (format "Delete ~a? " (%get (routes/page:summary) 'title)))
      (routes/model:delete! id)
      (routes/list:note-deleted! (list id))
      (commands:run show)
      (ask:message "Deleted; u takes it back"))))

(commands:define-command (activate)
  "Downloads what the page asks to, or fits the map to the selected point."
  (%on-page 'routes:activate)
  (cond
    [(or (routes/page:ask-download?) (routes/page:ask-nearby?)) (commands:run download)]
    [(routes/page:selected)
     => (lambda (i) (map:fit-places! (routes/page:the-map) (list (%get (list-ref (%points) i) 'position))))]))

(commands:define-command (refresh)
  "Works out the page again. It follows every change by itself."
  (routes/page:redraw!))

(commands:define-command (quit-selection)
  "Drops the selected point or the choices, else quits as C-g does."
  (%on-page 'routes:quit-selection)
  (cond
    [(routes/page:choosing?) (routes/page:choose! #f)]
    [(routes/page:selected) (routes/page:select! #f)]
    [else (commands:run keys:keyboard-quit)]))

;;; Menus at the pointer

;; What a menu at a point, KIND point with its INDEX, or at a place of the
;; map, KIND place, is about. FROM is the stretch the place is on, and
;; HEIGHT the ground's there, #f until it is looked up. NAME is the one the
;; map shows at the place.
(define-record-type %about
  (sealed #t)
  (fields kind index position name from height))

(define (%about-point)
  (let ([about (transient:scope)])
    (and about (eq? (%about-kind about) 'point)
         (< (%about-index about) (length (%points)))
         (%about-index about))))

(define (%height-text about)
  (let ([height (%about-height about)])
    (and height (format "~a ~a" (routes/screen:height-number height) (activities/text:height-unit)))))

(define (%menu-title)
  (let ([about (transient:scope)])
    (cond
      [(%about-point) => (lambda (i) (or (cadr (list-ref (routes/screen:point-rows (%points) (routes/page:stretches)) i))
                                          (format "Point ~a" (+ i 1))))]
      [(%about-name about)]
      [else (let ([at (%about-position about)])
              (format "~,4f, ~,4f" (inexact (cdr at)) (inexact (car at))))])))

(define (%along i)
  (cond
    [(= i 0) (if (%get (car (%points)) 'end) "Destination" "Start")]
    [(for-all (lambda (s) (eq? (%get s 'state) 'done)) (list-head (routes/page:stretches) i))
     (format "~a from the start" (routes/screen:length-text (%get (list-ref (%points) i) 'at)))]
    [else #f]))

(define (%menu-subtitle)
  (let* ([about (transient:scope)]
         [along (let ([i (%about-point)]) (and i (%along i)))]
         [height (%height-text about)])
    (cond [(and along height) (string-append along ", " height)]
          [else (or along height "")])))

(define (%show-menu-at! posn menu scope)
  (let ([show (lambda () (transient:show! menu scope))])
    (if posn (transient:call-at posn show) (show))))

;; The height may need a terrain tile, so the menu shows before it is known.
(define (%show-about! posn menu about)
  (%show-menu-at! posn menu about)
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (let ([height (or (and (eq? (%about-kind about) 'point)
                                 (routes/screen:point-height (routes/model:profile) (%about-index about)))
                            (routes/model:height (%about-position about)))])
            (when (and height (eq? (transient:scope) about))
              (transient:show! menu (make-%about (%about-kind about) (%about-index about) (%about-position about)
                                      (%about-name about) (%about-from about) height)))))))))

(define (%point-menu! i posn)
  (%show-about! posn point-menu (make-%about 'point i (%get (list-ref (%points) i) 'position) #f #f #f)))

;; The map's view when the menu about a place opened.
(define %menu-camera #f)

(define (%menu-place)
  (let ([about (transient:scope)])
    (and (%about? about) (eq? (%about-kind about) 'place) (%about-position about))))

(define (%place-menu! place name from posn)
  (set! %menu-camera (map:camera (routes/page:the-map)))
  (%show-about! posn (if (null? (%points)) empty-menu ground-menu) (make-%about 'place #f place name from #f)))

(define (%point-chosen! i posn)
  (%turn-to! i)
  (unless (routes/page:viewing) (%point-menu! i posn)))

(define (%place who)
  (%planning who)
  (let ([about (transient:scope)])
    (unless (and about (eq? (%about-kind about) 'place)) (error who "Press the map first"))
    about))

(commands:define-command (add-to-route)
  "Adds the place pressed to the route: into the stretch it is on, or else at the end, which in a loop is before the return."
  (let ([about (%place 'routes:add-to-route)])
    (if (%about-from about)
        (routes/model:insert-point! (%about-position about) (routes/model:found (%about-name about)) (%about-from about))
        (routes/model:add-point! (%about-position about) (routes/model:found (%about-name about))))))

(commands:define-command (add-on-way)
  "Adds the place pressed into the stretch nearest to it."
  (let ([about (%place 'routes:add-on-way)])
    (routes/model:insert-point! (%about-position about) (routes/model:found (%about-name about)))))

(commands:define-command (add-start)
  "Makes the place pressed the start of the route."
  (let ([about (%place 'routes:add-start)])
    (routes/model:add-start! (%about-position about) (routes/model:found (%about-name about)))))

(commands:define-command (add-end)
  "Makes the place pressed the end of the route."
  (let ([about (%place 'routes:add-end)])
    (if (null? (%points))
        (routes/model:add-end! (%about-position about) (routes/model:found (%about-name about)))
        (routes/model:add-point! (%about-position about) (routes/model:found (%about-name about))))))

(commands:define-command (point-menu-here)
  "Shows what can be done with the selected point."
  (%point-menu! (%selected 'routes:point-menu-here) #f))

(commands:define-command (toggle-one-click)
  "Has a press on the map add a point at once, or ask what to do with the place."
  (%on-page 'routes:toggle-one-click)
  (routes/page:toggle-one-click!))

;;; Clicks on the page

(define (%split text)
  (let loop ([i 0])
    (cond
      [(= i (string-length text)) (values text "")]
      [(char=? #\: (string-ref text i)) (values (substring text 0 i) (substring text (+ i 1) (string-length text)))]
      [else (loop (+ i 1))])))

(define (%clicked event)
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [part (views:posn-part posn)])
    (values view part)))

(define (%press-part! part posn)
  (let-values ([(name rest) (%split part)])
    (let ([number (lambda () (string->number rest))] [symbol (lambda () (string->symbol rest))])
      (cond
        [(string=? name "find") (commands:run find)]
        [(string=? name "found")
         (let ([found (routes/page:found)])
           (when (and (pair? found) (< (number) (length found)))
             (let ([f (list-ref found (number))])
               (%add! (%get f 'position) (routes/model:found (%get f 'name)) #f))))]
        [(string=? name "add-end") (%add-chosen! #f)]
        [(string=? name "add-way") (%add-chosen! #t)]
        [(string=? name "locate-add") (commands:run add-here)]
        [(string=? name "places") (commands:run add-saved-place)]
        [(string=? name "point") (%point-chosen! (number) posn)]
        [(string=? name "name") (routes/page:select! (number)) (%name! (number))]
        [(string=? name "straight") (%toggle-straight! (number))]
        [(string=? name "snap-all") (commands:run snap-points)]
        [(string=? name "straight-all") (commands:run straight-points)]
        [(string=? name "delete-far") (commands:run delete-far-points)]
        [(string=? name "retry") (commands:run retry)]
        [(string=? name "avoid") (%set-preference! 'avoid (cons (symbol) (remq (symbol) (%get (%preferences) 'avoid))))]
        [(string=? name "harder") (%set-preference! 'trail (+ 1 (%get (%preferences) 'trail)))]
        [(string=? name "warning") (routes/page:toggle-warning! (symbol))]
        [(string=? name "fit")
         (let-values ([(at length-text) (%split rest)])
           (let ([places (routes/page:part-places (string->number at) (string->number length-text))])
             (when (pair? places) (map:fit-places! (routes/page:the-map) places))))]
        [(string=? name "colour") (routes/page:set-colour! (symbol))]
        [(string=? name "out") (routes/page:bring-out! (number))]
        [(string=? name "choices") (commands:run choices)]
        [(string=? name "sport") (routes/model:set-sport! (symbol))]
        [(string=? name "way") (%set-preference! 'way (symbol))]
        [(string=? name "surface") (%set-preference! 'surface (symbol))]
        [(string=? name "trail") (%set-preference! 'trail (number))]
        [(string=? name "signed") (commands:run toggle-signed)]
        [(string=? name "avoid-pref") (%toggle-avoid! (symbol))]
        [(string=? name "faster") (commands:run faster)]
        [(string=? name "slower") (commands:run slower)]
        [(string=? name "save") (commands:run save)]
        [(string=? name "change") (commands:run change)]
        [(string=? name "list") (commands:run show)]
        [(string=? name "saved-more") (%show-menu-at! posn saved-menu #f)]
        [(string=? name "download") (commands:run download)]
        [(string=? name "cancel-download") (commands:run cancel-download)]
        [(string=? name "straight-only") (commands:run straight-only)]
        [(string=? name "not-now") (commands:run not-now)]
        [(string=? name "undo") (commands:run undo)]
        [(string=? name "redo") (commands:run redo)]
        [(string=? name "reverse") (commands:run reverse)]
        [(string=? name "close") (commands:run close-loop)]
        [(string=? name "back") (commands:run out-and-back)]
        [(string=? name "one-click") (commands:run toggle-one-click)]
        [(string=? name "more") (%show-menu-at! posn more-menu 'clear)]
        [(string=? name "more-all") (%show-menu-at! posn more-menu 'all)]))))

(commands:define-command (press [event (keys:command-event)])
  "Does what the button or row clicked on the page of a route is for."
  (let-values ([(view part) (%clicked event)])
    (when (and view part)
      (routes/form:dismiss!)
      (layout:select! view)
      (views:with-view view
        ;; A click leaves the field, unless it is one on what the field found.
        (let-values ([(name rest) (%split part)])
          (unless (member name '("find" "found" "add-end" "add-way"))
            (routes/page:stop-find!)))
        (%press-part! part (keys:event-start event))))))

;; A right press, which a button under it must not take for a click.
(commands:define-command (press-row [event (keys:command-event)])
  "Opens the menu of the point whose row was pressed with the right button."
  (let-values ([(view part) (%clicked event)])
    (when (and view part)
      (let-values ([(name rest) (%split part)])
        (when (string=? name "point")
          (layout:select! view)
          (views:with-view view
            (routes/page:stop-find!)
            (%point-chosen! (string->number rest) (keys:event-start event))))))))

;;; The list

(define (%on-list who)
  (let* ([view (views:current)] [b (and view (views:buffer view))])
    (unless (and b (eq? b (routes/list:buffer))) (error who "Not in the list of routes"))
    view))

(define (%entry who)
  (or (routes/list:entry-at (%on-list who)) (error who "No route here")))

(define (%saved-entry who)
  (let ([id (%entry who)])
    (unless (fixnum? id) (error who "This is the route being planned"))
    id))

(define (%chosen-ids who)
  (%on-list who)
  (if (pair? (routes/list:marked)) (routes/list:marked) (list (%saved-entry who))))

(define (%open-entry! id)
  (%show-page! (if (eq? id 'draft) #f id)))

(commands:define-command (list-open)
  "Shows the route at point: a saved one as it was saved, or the route being planned."
  (%open-entry! (%entry 'routes:list-open)))

(commands:define-command (list-plan)
  "Plans a new route, asking first about a route not saved; one undo brings back the route planned before."
  (when (%may-replace-draft?)
    (when (pair? (routes/model:points)) (routes/model:clear!))
    (%show-page! #f)))

(commands:define-command (list-rename [name (ask:line "Rename to: " (routes/list:name-of (%saved-entry 'routes:list-rename)))])
  "Renames the saved route at point."
  (routes/model:rename! (%saved-entry 'routes:list-rename) name)
  (routes/list:refresh!))

(commands:define-command (list-copy)
  "Copies the saved route at point."
  (routes/model:copy! (%saved-entry 'routes:list-copy))
  (routes/list:refresh!))

(commands:define-command (list-mark)
  "Marks the route at point, or unmarks it, and goes to the next."
  (routes/list:toggle-mark! (%saved-entry 'routes:list-mark))
  (commands:run editing:next-logical-line))

(commands:define-command (list-delete)
  "Deletes the marked routes, or the one at point, once the user agrees; u takes them back."
  (let ([ids (%chosen-ids 'routes:list-delete)])
    (when (ask:y-or-n? (if (null? (cdr ids))
                           (format "Delete ~a? " (routes/list:name-of (car ids)))
                           (format "Delete these ~a routes? " (length ids))))
      (for-each routes/model:delete! ids)
      (routes/list:note-deleted! ids)
      (routes/list:clear-marks!)
      (routes/list:refresh!)
      (ask:message (if (null? (cdr ids)) "Deleted; u takes it back" (format "Deleted ~a; u takes them back" (length ids)))))))

(define (%read-deleted)
  (let ([deleted (routes/model:deleted)])
    (when (null? deleted) (error 'routes:list-take-back "No route was deleted"))
    (ask:choice "Take back: " (map (lambda (e) (cons (%get e 'name) (%get e 'id))) deleted))))

(commands:define-command (list-take-back)
  "Takes back what was last deleted, or a deleted route chosen by name."
  (%on-list 'routes:list-take-back)
  (let ([ids (or (routes/list:take-deleted!) (list (%read-deleted)))])
    (for-each routes/model:restore! ids)
    (routes/list:refresh!)))

(commands:define-command (list-export)
  "Writes the route at point to a GPX file."
  (let* ([id (%entry 'routes:list-export)] [id (and (fixnum? id) id)])
    (%export! id (or (and id (routes/list:name-of id)) (%get (routes/model:summary) 'title)))))

(commands:define-command (list-filter)
  "Takes text to filter the routes by name or sport."
  (%on-list 'routes:list-filter)
  (routes/list:start-filter!))

(commands:define-command (list-filter-done)
  "Keeps the filter as typed."
  (%on-list 'routes:list-filter-done)
  (routes/list:end-filter! #f))

(commands:define-command (list-filter-cancel)
  "Empties the filter."
  (%on-list 'routes:list-filter-cancel)
  (routes/list:end-filter! #t))

(commands:define-command (list-sort [column (%read-label "Sort by: " routes/list:columns)])
  "Sorts the list by a column, or the other way when it is already."
  (%on-list 'routes:list-sort)
  (routes/list:sort-by! column))

(commands:define-command (press-list [event (keys:command-event)])
  "Does what the button or heading clicked in the list of routes is for."
  (let-values ([(view part) (%clicked event)])
    (when (and view part)
      (layout:select! view)
      (views:with-view view
        (let-values ([(name rest) (%split part)])
          (cond
            [(string=? name "plan") (commands:run list-plan)]
            [(string=? name "import") (commands:run import-gpx)]
            [(string=? name "filter") (commands:run list-filter)]
            [(string=? name "key")
             (commands:run (keys:lookup-in (list routes/list:keymap) (car (list-ref routes/list:hints (string->number rest)))))]
            [(string=? name "sort") (routes/list:sort-by! (string->symbol rest))]))))))

(commands:define-command (row-menu [event (keys:command-event)])
  "Shows what is done with the route clicked in the list of routes."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [at (views:posn-point posn)])
    (when (and view at)
      (layout:select! view)
      (views:set-point! view at)
      (views:with-view view (%show-menu-at! posn list-menu #f)))))

(commands:define-command (open-row [event (keys:command-event)])
  "Shows the route clicked in the list of routes, or what is done with it."
  (let* ([posn (keys:event-start event)] [view (views:posn-view posn)] [at (views:posn-point posn)])
    (when (and view at)
      (layout:select! view)
      (views:set-point! view at)
      (views:with-view view
        (if (equal? (views:posn-part posn) "more")
            (commands:run show-list-menu)
            (let ([id (routes/list:entry-at view)])
              (when id (%open-entry! id))))))))

;;; Menus

(transient:define-menu menu "What the page of a route shows, and what is done on it.")
(transient:define-menu list-menu "What is done in the list of routes.")
(transient:define-menu point-menu "What is done with a point."
  (title %menu-title) (subtitle %menu-subtitle))
(transient:define-menu empty-menu "What a place of the map starts a route with."
  (title %menu-title) (subtitle %menu-subtitle))
(transient:define-menu ground-menu "What a place of the map adds to the route."
  (title %menu-title) (subtitle %menu-subtitle))
(transient:define-menu more-menu "What is done with the whole route.")
(transient:define-menu saved-menu "What is done with a saved route looked at.")

(commands:define-command (show-menu)
  "Shows the menu of everything the page of a route can do."
  (%on-page 'routes:show-menu)
  (transient:show! menu))

(commands:define-command (show-list-menu)
  "Shows the menu of everything the list of routes can do."
  (%on-list 'routes:show-list-menu)
  (transient:show! list-menu))

;;; Modes while something takes keys

(modes:define-minor-mode looks-at-saved? "Whether the page of a route shows a saved one as it was saved."
  (state () (let ([b (buffers:current)]) (and b (routes/page:page? b) (routes/page:viewing) #t)))
  (depth -5)
  (keymap routes/page:view-keymap))

(modes:define-minor-mode takes-search? "Whether the search field of a route's page takes text."
  (state () (and (routes/page:finding?) (routes/page:page? (buffers:current))))
  (depth -10)
  (keymap routes/page:find-keymap))

(modes:define-minor-mode takes-routes-filter? "Whether the filter of the list of routes takes text."
  (state () (and (routes/list:finding?) (eq? (buffers:current) (routes/list:buffer))))
  (depth -10)
  (keymap routes/list:filter-keymap))

;;; Keys and hooks

(define (%bind-click! keymap command)
  (for-each (lambda (key) (keys:bind! keymap key command)) '("<mouse-1>" "<double-mouse-1>"))
  (for-each (lambda (key) (keys:bind! keymap key keys:ignore)) '("<down-mouse-1>" "<double-down-mouse-1>" "<drag-mouse-1>")))

(define (%bind! keymap bindings)
  (for-each (lambda (b) (keys:bind! keymap (car b) (cdr b))) bindings))

(define (%pressed m . ignored)
  (and (eq? m (routes/page:the-map)) (not (routes/page:viewing))))

(define (%leave-map!)
  (routes/form:dismiss!)
  (let ([b (routes/page:buffer)])
    (when b (for-each (lambda (view) (views:set-point! view 0)) (views:showing b)))))

(define (%adds-at-once? modifiers)
  (or (memq 'shift modifiers) (memq 'alt modifiers) (routes/page:one-click?)))

(define (%ground-pressed m place modifiers posn name)
  (when (%pressed m)
    (routes/page:stop-find!)
    (%leave-map!)
    (if (%adds-at-once? modifiers)
        (routes/model:add-point! place (routes/model:found name) (and (memq 'shift modifiers) #t))
        (%place-menu! place name #f posn))))

(define (%line-pressed m from to place modifiers posn)
  (when (%pressed m)
    (routes/page:stop-find!)
    (%leave-map!)
    (if (%adds-at-once? modifiers)
        (routes/model:insert-point! place #f from)
        (%place-menu! place #f from posn))))

(define (%point-pressed m key posn)
  (when (eq? m (routes/page:the-map))
    (%leave-map!)
    (%point-chosen! key posn)))

(define (%menu-asked m what place posn name)
  (when (eq? m (routes/page:the-map))
    (case (car what)
      [(point) (%point-pressed m (cadr what) posn)]
      [(line) (when (%pressed m)
                (routes/page:stop-find!)
                (%place-menu! place #f (cadr what) posn))]
      [else (when (%pressed m)
              (routes/page:stop-find!)
              (%place-menu! place name #f posn))])))

;; A drag is no command, so a menu open over the map, which may be about the
;; point moved, would stay.
(define (%point-dragged m key place)
  (when (%pressed m)
    (commands:run transient:quit)
    (routes/model:move-point! key place)
    (routes/page:select! key)))

(define (%line-dragged m from to place)
  (when (%pressed m)
    (commands:run transient:quit)
    (routes/model:insert-point! place #f from)))

(define (%located m place accuracy)
  (when (and (eq? m (routes/page:the-map)) (routes/page:locating?))
    (routes/page:set-locating! #f)
    (when (and place (%pressed m))
      (let ([first? (null? (%points))])
        (routes/model:add-point! place)
        (%show-arrival! place first?)))))

(define (%reordered client item)
  (let ([from (cond [(assoc "from" item) => cdr] [else #f])] [to (cond [(assoc "to" item) => cdr] [else #f])])
    (when (and (routes/page:buffer) (not (routes/page:viewing)))
      (let ([n (length (%points))])
        ;; A page may drop a row of a route that has since changed.
        (when (and (fixnum? from) (fixnum? to) (< -1 from n) (< -1 to n) (not (= from to)))
          ;; A menu, open in another browser, may be about a point this moves.
          (commands:run transient:quit)
          (routes/model:reorder-point! from to)
          (routes/page:select! to))))))

;; A row lifted is no command, so a menu open over the list would stay.
(define (%lifted client item)
  (commands:run transient:quit))

(define (%switched m)
  (when (eq? m (routes/page:the-map)) (routes/page:map-switched!)))

(define (%changed what)
  ;; A saved route looked at can be deleted from another browser, and then
  ;; there is nothing of it to draw.
  (let ([id (routes/page:viewing)])
    (if (and id (not (exists (lambda (e) (eqv? (%get e 'id) id)) (routes/model:saved))))
        (routes/page:show! #f)
        (%redraw)))
  (when (routes/list:buffer) (routes/list:refresh!)))

(define (%units-changed)
  (%redraw)
  (when (routes/list:buffer) (routes/list:refresh!)))

(define (%revert-by-refresh)
  (options:set-local! buffers:revert-function refresh views:cursor-visible #f))

(define (%on-line?)
  (let ([about (transient:scope)])
    (and about (%about-from about) #t)))

(define (%add-label)
  (cond [(%on-line?) "Add here"]
        [(routes/screen:loop? (%points)) "Add before the return"]
        [else "Add to the end"]))

(define (%may-add-on-way?)
  (and (>= (length (%points)) 2) (not (%on-line?))))

(define (%whole-route?) (eq? (transient:scope) 'all))

;; A menu closes with no hook, so the map's mark of its place follows it here.
(define %marked #f)

;; A menu about a place stands at that place on the screen.
(define (%map-moved m)
  (when (and (eq? m (routes/page:the-map)) (%menu-place) (not (equal? (map:camera m) %menu-camera)))
    (commands:run transient:quit)))

;; A raise here would skip the advice inside, which draws every client.
(define %filtered "")

(define (%batch-ended ended)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (report c)])
    (when (routes/list:finding?)
      (let ([text (routes/list:filter-text)])
        (unless (string=? text %filtered)
          (set! %filtered text)
          (routes/list:retype!))))
    (let ([place (%menu-place)])
      (unless (equal? place %marked)
        (set! %marked place)
        (routes/page:mark-place! place))))
  (ended))

(transient:add! menu "Route"
  (transient:command "C-x C-s" "Save" save)
  (transient:command "C-x C-w" "Save as" save-as)
  (transient:command "R" "Name it" rename)
  (transient:command "x" "Export GPX" export-gpx)
  (transient:command "i" "Import GPX" import-gpx)
  (transient:command "e" "Change the saved route" change)
  (transient:shown-if (lambda () (routes/page:viewing)) (transient:command "c" "Copy" copy))
  (transient:shown-if (lambda () (routes/page:viewing)) (transient:dangerous (transient:command "D" "Delete the route" delete-route))))
(transient:add! menu "Shape"
  (transient:command "/" "Find a place" find)
  (transient:staying-command "A" "Add with one click" toggle-one-click)
  (transient:command "G" "Add this device's place" add-here)
  (transient:command "P" "Add a saved place" add-saved-place)
  (transient:command "S" "Save the selected point as a place" save-place)
  (transient:command "X" "Forget a saved place" delete-saved-place)
  (transient:command "r" "Reverse" reverse)
  (transient:command "l" "Close the loop" close-loop)
  (transient:shown-if %one-way? (transient:command "b" "Out and back" out-and-back))
  (transient:staying-command "L" "Hide the line" toggle-line)
  (transient:command "T" "Try again" retry)
  (transient:staying-command "C-/" "Undo" undo)
  (transient:staying-command "C-?" "Redo" redo))
(transient:add! menu "Point"
  (transient:staying-command "<down>" "Next" next-point)
  (transient:staying-command "<up>" "Previous" previous-point)
  (transient:command "n" "Name and note" name-point)
  (transient:command "s" "Straight to the next" toggle-straight)
  (transient:staying-command "M-<up>" "Earlier" move-point-earlier)
  (transient:staying-command "M-<down>" "Later" move-point-later)
  (transient:staying-command "m" "Mark" mark-point)
  (transient:command "d" "Delete" delete-point)
  (transient:command "B" "Start the loop here" start-here)
  (transient:command "N" "Move to the way" snap-point)
  (transient:command "a" "Go straight there" go-straight))
(transient:add! menu "Look"
  (transient:staying-command "C" "Next colouring" next-colouring)
  (transient:staying-command "K" "Next kind" next-kind)
  (transient:staying-command "W" "Next warning" next-warning))
(transient:add! menu "Choices"
  (transient:command "o" "Show them" choices)
  (transient:command "O" "Sport" set-sport)
  (transient:staying-command "w" "Shortest" toggle-shortest)
  (transient:command "u" "Surface" set-surface)
  (transient:command "t" "Hardest trail" set-trail-grade)
  (transient:staying-command "g" "Signed routes" toggle-signed)
  (transient:staying-command "M" "Avoid main roads" avoid-main-roads)
  (transient:staying-command "H" "Avoid hills" avoid-hills)
  (transient:staying-command "E" "Avoid steps" avoid-steps)
  (transient:staying-command "F" "Avoid ferries" avoid-ferries)
  (transient:staying-command ">" "Faster" faster)
  (transient:staying-command "<" "Slower" slower))
;; Alone and last, so no row beside it is pressed for it.
(transient:add! menu "Start over"
  (transient:command "C-c C-k" "Clear the route" clear))

(transient:add! list-menu "Routes"
  (transient:command "+" "Plan a route" list-plan)
  (transient:command "i" "Import GPX" import-gpx)
  (transient:command "/" "Filter" list-filter)
  (transient:command "o" "Sort by" list-sort))
(transient:add! list-menu "Route at point"
  (transient:command "RET" "Open" list-open)
  (transient:command "r" "Rename" list-rename)
  (transient:command "c" "Copy" list-copy)
  (transient:staying-command "m" "Mark" list-mark)
  (transient:command "d" "Delete" list-delete)
  (transient:command "u" "Take back" list-take-back)
  (transient:command "x" "Export GPX" list-export))

(advice-add! batch-ended %batch-ended)
;; A restored view keeps its buffer's name alone, and shows nothing until
;; there is a buffer of that name.
(advice-add! plugins:configuration-loaded
  (lambda (next)
    (next)
    (call-as-owner %self
      (lambda () (spawn-task (lambda (restore) (restore routes/page:reopen!)))))))
(hooks:add! routes/page:mode-hook %revert-by-refresh)
(hooks:add! routes/model:changed %changed)
(hooks:add! activities/text:units-changed %units-changed)
(transient:add! point-menu #f
  (transient:with-icon 'edit (transient:command "n" "Name and note" name-point))
  (transient:shown-if (lambda () (let ([i (%about-point)] [points (%points)])
                                   (and i (< 0 i (- (length points) 1)) (routes/screen:loop? points))))
    (transient:with-icon 'play-circle (transient:command "B" "Start here" start-here)))
  (transient:shown-if (lambda () (let ([i (%about-point)]) (and i (< i (length (routes/page:stretches))))))
    (transient:with-icon 'arrow-right
      (transient:command "s"
        (lambda () (let ([i (%about-point)])
                     (if (eq? (%get (list-ref (routes/page:stretches) i) 'kind) 'straight)
                         "Follow ways to the next point"
                         "Straight to the next point")))
        toggle-straight)))
  (transient:shown-if (lambda () (let ([i (%about-point)]) (and i (let ([far (%get (list-ref (%points) i) 'far)]) (and far (< far +inf.0))))))
    (transient:with-icon 'location (transient:command "N" "Move to the nearest way" snap-point)))
  (transient:shown-if (lambda () (let ([i (%about-point)]) (and i (%get (list-ref (%points) i) 'far))))
    (transient:with-icon 'arrow-right (transient:command "a" "Go straight there" go-straight)))
  (transient:with-icon 'star-empty (transient:command "S" "Save as a place" save-place))
  (transient:dangerous
    (transient:with-icon 'trash
      (transient:command "d"
        (lambda () (let ([marked (length (routes/page:marked-points))])
                     (if (= marked 0) "Delete" (format "Delete the ~a marked" (%points-text marked)))))
        delete-point))))

(transient:add! empty-menu #f
  (transient:with-icon 'play-circle (transient:command "RET" "Start here" add-start))
  (transient:with-icon 'flag (transient:command "e" "End here" add-end)))

(transient:add! ground-menu #f
  (transient:with-icon 'add (transient:command "RET" %add-label add-to-route))
  (transient:shown-if %may-add-on-way? (transient:with-icon 'arrow-right (transient:command "w" "Add on the way" add-on-way)))
  (transient:with-icon 'play-circle (transient:command "s" "New start" add-start)))

(transient:add! more-menu #f
  (transient:shown-if %whole-route? (transient:unkeyed "Reverse" reverse))
  (transient:shown-if %whole-route? (transient:unkeyed "Close the loop" close-loop))
  (transient:shown-if (lambda () (and (%whole-route?) (%one-way?))) (transient:unkeyed "Out and back" out-and-back))
  (transient:unkeyed "Open a route…" show)
  (transient:unkeyed "Rename…" rename)
  (transient:unkeyed "Save a copy…" save-as)
  (transient:unkeyed "Import GPX…" import-gpx)
  (transient:dangerous (transient:unkeyed "Clear the route…" clear)))

(transient:add! saved-menu #f
  (transient:unkeyed "Copy" copy)
  (transient:unkeyed "Rename…" rename)
  (transient:dangerous (transient:unkeyed "Delete the route…" delete-route)))

(hooks:add! map:menu-asked %menu-asked)
(tables:set! web:input-handlers "routes-reorder" %reordered)
(tables:set! web:input-handlers "routes-lift" %lifted)
(hooks:add! map:ground-pressed %ground-pressed)
(hooks:add! map:moved %map-moved)
(hooks:add! map:line-pressed %line-pressed)
(hooks:add! map:point-pressed %point-pressed)
(hooks:add! map:point-dragged %point-dragged)
(hooks:add! map:line-dragged %line-dragged)
(hooks:add! map:located %located)
(hooks:add! map:switched %switched)

(%bind-click! routes/page:click-keymap press)
(keys:bind! routes/page:click-keymap "<down-mouse-3>" keys:ignore)
(keys:bind! routes/page:click-keymap "<mouse-3>" press-row)
(%bind-click! routes/list:click-keymap press-list)
(%bind-click! routes/list:row-keymap open-row)
(keys:bind! routes/list:row-keymap "<down-mouse-3>" keys:ignore)
(keys:bind! routes/list:row-keymap "<mouse-3>" row-menu)

(%bind! routes/page:keymap
  (list (cons "RET" activate) (cons "C-x C-s" save) (cons "C-x C-w" save-as) (cons "R" rename) (cons "x" export-gpx)
        (cons "i" import-gpx) (cons "e" change) (cons "/" find) (cons "G" add-here) (cons "P" add-saved-place)
        (cons "S" save-place) (cons "X" delete-saved-place) (cons "r" reverse) (cons "l" close-loop) (cons "b" out-and-back) (cons "C-c C-k" clear)
        (cons "C-/" undo) (cons "C-_" undo) (cons "C-?" redo) (cons "<down>" next-point) (cons "<up>" previous-point)
        (cons "n" name-point) (cons "s" toggle-straight) (cons "M-<up>" move-point-earlier)
        (cons "M-<down>" move-point-later) (cons "d" delete-point) (cons "o" choices) (cons "?" show-menu)
        (cons "A" toggle-one-click) (cons "<contextmenu>" point-menu-here) (cons "S-<f10>" point-menu-here)
        (cons "m" mark-point) (cons "B" start-here) (cons "N" snap-point) (cons "a" go-straight) (cons "T" retry)
        (cons "C" next-colouring) (cons "K" next-kind) (cons "W" next-warning) (cons "L" toggle-line)))
(for-each (lambda (pair) (keys:remap! routes/page:keymap (car pair) (cdr pair)))
  (list (cons keys:keyboard-quit quit-selection) (cons editing:next-line next-point) (cons editing:previous-line previous-point)
        (cons map:toggle-layer close-loop)))
;; The map's keys work with point anywhere on the page.
(%bind! routes/page:keymap
  (list (cons "+" map:zoom-in) (cons "-" map:zoom-out) (cons "0" map:fit) (cons "v" map:switch-ground)
        (cons "h" map:toggle-shading) (cons "c" map:toggle-contours) (cons "." map:locate)))
(%bind! routes/page:view-keymap (list (cons "c" copy) (cons "e" change) (cons "D" delete-route)))
(keys:remap! routes/page:view-keymap map:toggle-contours copy)

(%bind! routes/page:find-keymap
  (list (cons "<printing-char>" editing:self-insert) (cons "SPC" editing:self-insert) (cons "DEL" editing:delete-backward-char)
        (cons "RET" find-confirm) (cons "M-RET" find-add-on-way) (cons "<down>" find-next) (cons "<up>" find-previous)
        (cons "TAB" keys:ignore) (cons "<home>" editing:move-beginning-of-line) (cons "<end>" editing:move-end-of-line)))
;; modes:special gives editing:self-insert's keys to keys:undefined, so it
;; is remapped to itself while the field takes text.
(keys:remap! routes/page:find-keymap editing:self-insert editing:self-insert)
(for-each (lambda (pair) (keys:remap! routes/page:find-keymap (car pair) (cdr pair)))
  (list (cons keys:keyboard-quit find-cancel) (cons editing:next-line find-next) (cons editing:previous-line find-previous)))

(%bind! routes/list:keymap
  (list (cons "RET" list-open) (cons "+" list-plan) (cons "i" import-gpx) (cons "r" list-rename) (cons "c" list-copy)
        (cons "m" list-mark) (cons "d" list-delete) (cons "u" list-take-back) (cons "x" list-export) (cons "/" list-filter)
        (cons "o" list-sort) (cons "n" editing:next-logical-line) (cons "p" editing:previous-logical-line)
        (cons "?" show-list-menu)))
(keys:remap! routes/list:keymap editing:next-line editing:next-logical-line)
(keys:remap! routes/list:keymap editing:previous-line editing:previous-logical-line)

(%bind! routes/list:filter-keymap
  (list (cons "<printing-char>" editing:self-insert) (cons "SPC" editing:self-insert) (cons "DEL" editing:delete-backward-char)
        (cons "RET" list-filter-done) (cons "TAB" keys:ignore) (cons "<home>" editing:move-beginning-of-line)
        (cons "<end>" editing:move-end-of-line)))
(keys:remap! routes/list:filter-keymap editing:self-insert editing:self-insert)
(for-each (lambda (pair) (keys:remap! routes/list:filter-keymap (car pair) (cdr pair)))
  (list (cons keys:keyboard-quit list-filter-cancel) (cons editing:next-line list-filter-done)
        (cons editing:previous-line list-filter-done)))

(for-each (lambda (command) (tables:set! commands:command-modes command (list routes/page:mode)))
  (list undo redo reverse close-loop out-and-back clear choices set-sport toggle-shortest set-surface set-trail-grade
        toggle-signed avoid-main-roads avoid-hills avoid-steps avoid-ferries faster slower download cancel-download not-now straight-only find
        snap-points straight-points delete-far-points find-cancel find-confirm find-add-on-way find-next find-previous add-here add-saved-place save-place next-point
        previous-point name-point toggle-straight move-point-earlier move-point-later delete-point mark-point start-here snap-point go-straight
        next-colouring next-kind next-warning toggle-line retry save save-as
        rename export-gpx change copy delete-route activate refresh quit-selection show-menu point-menu-here toggle-one-click))
(for-each (lambda (command) (tables:set! commands:command-modes command (list routes/list:mode)))
  (list list-open list-rename list-copy list-mark list-delete list-take-back list-export list-filter list-filter-done
        list-filter-cancel list-sort show-list-menu))
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list press press-row press-list open-row row-menu add-to-route add-on-way add-start add-end))
(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list plan show import-gpx list-plan delete-saved-place))
