#!tuna
(plugin (routes page))
(import (routes model) (routes screen) (routes coordinates) (activities text) (buffers) (document) (views) (modes) (tables) (hooks) (options)
        (saved) (web) (haml) (json) (icons) (map) (brouter))

(tables:define-table keymap "Keys on the page of a route.")
(tables:define-table view-keymap "Keys on a saved route opened to be looked at.")
(tables:define-table find-keymap "Keys while the search field takes text, before those of the page.")
(tables:define-table click-keymap "Clicks on the buttons and rows of a route's page, whose part names what was clicked.")
(hooks:define-hook mode-hook "Called in the page of a route as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Route") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define (%one-of choices) (lambda (v) (and (memq v choices) #t)))

(saved:define-saved chosen-colour 'slope (%one-of '(slope surface way grade)))
(saved:define-saved chosen-ground 'streets (lambda (v) (or (symbol? v) (not v))))
(saved:define-saved chosen-terrain '(shading contours) (lambda (v) (and (list? v) (for-all symbol? v))))
(saved:define-saved chosen-one-click #f boolean?)
;; The map's view as a page last told it, which an empty route opens at.
(saved:define-saved last-camera #f
  (lambda (v) (or (not v) (and (vector? v) (= (vector-length v) 3) (for-all real? (vector->list v))))))
;; The page's buffer name and the saved route it shows, or #f with no page.
(saved:define-saved open-page #f
  (lambda (v) (or (not v) (and (pair? v) (string? (car v)) (or (not (cdr v)) (fixnum? (cdr v)))))))

;; One page shows the route being planned, or a saved one as it was saved.
(define %buffer #f)
(define %map #f)
(define %viewing #f)
(define %selected #f)
(define %selected-at #f) ; its position, which it keeps as its index moves
(define %out #f)
(define %marked-points '())
(define %line-hidden? #f)
(define %warning -1)
(define %open-warnings '()) ; kinds whose places are listed
(define %choosing? #f)
(define %finding? #f)
(define %found #f)
(define %found-text "")
(define %chosen 0)
(define %downloading #f) ; (needs . index of the one being downloaded)
(define %locating? #f)
(define %declined '())

;; What the last working out came to, which the draws read.
(define %summary #f)
(define %stretches '())
(define %lines '())
(define %picture #f)
(define %changed-at #f)
(define %unsaved? #t)
(define %data #f)
(define %data-source #f)
(define %old-data-source #f)
(define %gpx #f)
(define %gpx-source #f)
(define %positions '())
(define %version 0)
(define %refit? #f)

(define (%get alist key) (cdr (assq key alist)))

(define (buffer) "Returns the buffer of the route's page, or #f." (and %buffer (buffers:live? %buffer) %buffer))

(define (page? v) "Returns whether V is the buffer of the route's page." (and (buffer) (eq? v %buffer)))

(define (the-map) "Returns the map of the page, or #f." (and (buffer) %map))

(define (viewing) "Returns the id of the saved route looked at, or #f while the route being planned is shown." %viewing)
(define (selected) "Returns the index of the point selected, or #f." %selected)
(define (summary) "Returns what the page last worked out of its route, as routes/model:summary does, or #f." %summary)
(define (stretches) "Returns the stretches of the page's route, as routes/model:stretches does." %stretches)
(define (choosing?) "Returns whether the choices are open." %choosing?)
(define (finding?) "Returns whether the search field takes text." %finding?)
(define (locating?) "Returns whether the device's place, once found, is added as a point." %locating?)
(define (one-click?) "Returns whether a press on the map adds a point at once." (chosen-one-click))
(define (toggle-one-click!)
  "Has a press on the map add a point at once, or ask what to do with the place."
  (saved:set! chosen-one-click (not (chosen-one-click))))
(define (downloading?) "Returns whether what the route needs is being downloaded." (and %downloading #t))

(define (ask-download?)
  "Returns whether the page asks to download what its route cannot be worked out without."
  (and (not %viewing) %summary (exists (lambda (s) (eq? (%get s 'reason) 'missing)) %stretches)
       (pair? (%get %summary 'needs))))

(define (%offered)
  (remp (lambda (need) (member (%get need 'name) %declined)) (%get %summary 'nearby)))

(define (ask-nearby?)
  "Returns whether the page offers the map areas beside its route, which is drawn without them."
  (and (not %viewing) %summary (not (ask-download?)) (or (and %downloading #t) (pair? (%offered)))))

(define (%asked)
  (if (ask-download?) (%get %summary 'needs) (%offered)))

(define (nearby-names)
  "Returns the names of the map areas beside the route that the page offers."
  (map (lambda (need) (%get need 'name)) (%offered)))

(define (decline-nearby!)
  "Stops offering the map areas beside the route that the page offers now, until Tuna restarts."
  (set! %declined (append (nearby-names) %declined)))

(define (colour) "Returns what the line is coloured by: slope, surface, way or grade."
  (if (and %summary (not (assq (chosen-colour) (routes/screen:colours-of (%get %summary 'sport))))) 'slope (chosen-colour)))

;;; The search field

(define (%body-node)
  (document:token (buffers:document %buffer) 1))

(define (%child key)
  (let* ([body (%body-node)] [found #f])
    (document:for-each-child body (+ (document:node-start body) 1) (- (document:node-end body) 1)
      (lambda (child at) (when (and (document:node? child) (eq? key (document:node-attribute child 'key #f))) (set! found child))))
    found))

;; The field's text is the line of its place, without the line break.
(define (%field-range)
  (let ([holder (and (buffer) (%child 'find))])
    (and holder (cons (+ (document:node-start holder) 1) (- (document:node-end holder) 2)))))

(define (field-text)
  "Returns the text of the search field."
  (let ([range (%field-range)])
    (if range (buffers:text-between (buffers:document %buffer) (car range) (cdr range)) "")))

(define (found)
  "Returns the places the search found for the field's text, searching while it asks, or #f."
  (cond [(and %found (string=? %found-text (field-text))) %found]
        ;; Coordinates need no search, and are shown as they are typed.
        [(parse-coordinates (field-text)) (routes/model:search (field-text))]
        [else #f]))

(define (chosen)
  "Returns the place chosen among those found, or #f."
  (let ([list (found)]) (and (pair? list) (list-ref list (min %chosen (- (length list) 1))))))

;;; Drawing

(define (%mark part) (views:keymap-mark click-keymap part))

(define (%percent share) (format "~a%" (/ (exact (round (* 100 share))) 100.0)))

(define (%button class part title . content)
  (haml (:button ([class class] [type "button"] [tabindex "-1"] [title title] [data-tuna-at (%mark part)]) content)))

(define (%toggle part title pressed . content)
  (haml (:button ([class "routes-quiet"] [type "button"] [tabindex "-1"] [title title]
                  [aria-pressed (if pressed "true" "false")] [data-tuna-at (%mark part)]) content)))

;; The page's text is its search field, which a browser edits natively, and a
;; tap anywhere else would be taken for a place in it.
(define %not-text "false")

(define (%key key) (haml (:kbd key)))

(define (%icon name text) (icons:icon name text))

(define (%icon-button class part name text title)
  (haml (:button ([class (string-append class " routes-icon-only")] [type "button"] [tabindex "-1"] [title title]
                  [aria-label (car (%split-title title))] [contenteditable "false"] [data-tuna-at (%mark part)])
          (%icon name text))))

(define (%split-title title)
  (let loop ([i 0])
    (cond [(>= (+ i 1) (string-length title)) (list title)]
          [(string=? "  " (substring title i (+ i 2))) (list (substring title 0 i))]
          [else (loop (+ i 1))])))

(define %month-names
  '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))

(define (%date-text seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~a ~a ~a" (date-day d) (vector-ref %month-names (- (date-month d) 1)) (date-year d))))

;; The head of a narrow view has room for the icon alone.
(define (%draw-export-label)
  (list (haml (:span.routes-export-text "Export GPX"))
        (haml (:span.routes-export-icon (%icon 'desktop-download "⤓")))))

(define (%draw-export)
  (if %gpx-source
      (haml (:a.routes-button.routes-export ([href %gpx-source] [download (string-append (%get %summary 'title) ".gpx")]
                                             [title "Download the route as GPX  x writes it to a file"] [aria-label "Export GPX"])
              (%draw-export-label) (%key "x")))
      (haml (:button.routes-button.routes-export ([type "button"] [tabindex "-1"] [disabled] [title "There is no whole line to export yet"]
                                                  [aria-label "Export GPX"])
              (%draw-export-label)))))

(define (%draw-head)
  (haml (:header.routes-head ([contenteditable %not-text])
          (:h1 ([title (%get %summary 'title)]) (%get %summary 'title))
          (:p.routes-muted
            (cond [(and %viewing %changed-at) (string-append "Saved on " (%date-text %changed-at))]
                  [(not (%get %summary 'id)) "Draft, kept as you go"]
                  [%unsaved? "Changed since you saved it"]
                  [else "Saved"]))
          (:div.routes-acts ([data-viewing (and %viewing "true")])
            (if %viewing
                (list (%icon-button "routes-quiet" "list" 'arrow-left "‹" "All routes")
                      (%button "routes-button" "change" "Change it  e" "Change it" (%key "e"))
                      (%draw-export)
                      (%icon-button "routes-quiet" "saved-more" 'ellipsis "…" "Copy, rename or delete"))
                (list (%button "routes-button routes-main" "save" "Save  C-x C-s" "Save" (%key "C-x C-s"))
                      (%draw-export)))))))

(define (%draw-how)
  (let ([sport (%get %summary 'sport)])
    (haml (:section.routes-how ([contenteditable %not-text])
            (:div.routes-line
              (:b (routes/screen:sport-label sport))
              (:span.routes-muted (routes/screen:preference-summary sport (%get %summary 'preferences)))
              (unless %viewing
                (%button "routes-quiet routes-change" "choices" "Choose the sport and the ways  o" "Change" (%key "o"))))))))

(define (%choice part pressed text . mark)
  (haml (:button ([type "button"] [tabindex "-1"] [aria-pressed (if pressed "true" "false")] [data-tuna-at (%mark part)])
          (when (and pressed (pair? mark)) (%icon 'check "✓"))
          text)))

(define (%segment . buttons) (haml (:span.routes-seg ([role "group"]) buttons)))

(define (%draw-choices)
  (let* ([sport (%get %summary 'sport)] [preferences (%get %summary 'preferences)]
         [avoid (%get preferences 'avoid)])
    (haml (:section.routes-form ([contenteditable %not-text])
            (:h2 "Sport")
            (%segment (map (lambda (s) (%choice (format "sport:~a" (car s)) (eq? (car s) sport) (cdr s))) routes/screen:sport-labels))
            (:h2 "Way")
            (%segment (%choice "way:best" (eq? (%get preferences 'way) 'best) "Best")
                      (%choice "way:shortest" (eq? (%get preferences 'way) 'shortest) "Shortest"))
            (when (memq sport '(hiking running))
              (list (haml (:h2 "Hardest trail"))
                    (%segment (map (lambda (n) (%choice (format "trail:~a" n) (= n (%get preferences 'trail)) (format "T~a" n)))
                                '(1 2 3 4 5 6)))))
            (unless (eq? sport 'hiking)
              (list (haml (:h2 "Surface"))
                    (%segment (map (lambda (s) (%choice (format "surface:~a" (car s)) (eq? (car s) (%get preferences 'surface)) (cdr s)))
                                '((any . "Any") (paved . "Paved") (unpaved . "Unpaved"))))))
            (:h2 "Prefer")
            (%segment (%choice "signed" (%get preferences 'signed) "Signed routes" 'mark))
            (:h2 "Avoid")
            (%segment (map (lambda (a) (%choice (format "avoid-pref:~a" (car a)) (and (memq (car a) avoid) #t) (cdr a) 'mark))
                        routes/screen:avoid-labels))
            (:h2 "Speed on the flat")
            (:span.routes-speed
              (%button "routes-button" "slower" "Slower" "−")
              (:span.routes-field-box (routes/screen:speed-text (routes/model:speed sport)))
              (%button "routes-button" "faster" "Faster" "+")
              (:span.routes-muted (format "kept for ~a" (string-downcase (routes/screen:sport-label sport)))))
            (:p.routes-muted "Each choice draws the route again; one undo takes it back.")
            (%button "routes-button" "choices" "Close the choices  o" "Done" (%key "o"))))))

(define (%draw-results)
  (let ([found (found)] [from (let ([points (%get %summary 'points)]) (and (pair? points) (%get (car (last-pair points)) 'position)))])
    (cond
      [(not found)
       ;; The public search service takes only occasional searches, so none
       ;; is made while the text is typed, which the page has to say.
       (if %finding? (haml (:p.routes-muted "RET searches.")) '())]
      [(eq? found 'searching) (haml (:p.routes-muted ([role "status"]) "Searching…"))]
      [(null? found) (haml (:p.routes-muted "Nothing found."))]
      [else
       (list
         (haml (:ul.routes-found
                 (map (lambda (f i)
                        (haml (:li ([aria-current (and (= i %chosen) "true")] [data-tuna-at (%mark (format "found:~a" i))])
                                (:span.routes-name (%get f 'name))
                                (:span.routes-muted.routes-end
                                  (if from (routes/screen:length-text (brouter:distance from (%get f 'position))) ""))
                                (:span.routes-muted.routes-detail
                                  (let ([kind (routes/screen:kind-text (%get f 'kind))] [where (%get f 'detail)])
                                    (cond [(string=? kind "") where]
                                          [(string=? where "") kind]
                                          [else (string-append kind " · " where)]))))))
                   found (iota (length found)))))
         (haml (:div.routes-acts
                 (%button "routes-button" "add-end" "Add at the end  RET" "Add at the end" (%key "RET"))
                 (%button "routes-button" "add-way" "Add on the way  M-RET" "Add on the way" (%key "M-RET")))))])))

(define (%draw-mark look current? style)
  (haml (:span.map-pin.routes-mark ([data-look (symbol->string look)] [data-current (and current? "true")] [style style]))))

(define (%draw-point-row row i)
  (let-values ([(number name facts look) (apply values row)])
    (let* ([points (%get %summary 'points)]
           [return? (and (routes/screen:loop? points) (= i (- (length points) 1)))])
      (haml (:li.routes-point ([aria-current (and (eqv? i %selected) "true")] [data-marked (and (memv i %marked-points) "true")]
                               [data-straight (and (< i (length %stretches)) (eq? (%get (list-ref %stretches i) 'kind) 'straight) "true")]
                               [title (and (< i (length %stretches)) (eq? (%get (list-ref %stretches i) 'kind) 'straight)
                                           "Straight to the next point")]
                               [data-fixed (and return? "true")] [data-finger-holds (and (not %viewing) "true")]
                               ;; What the map outlines the pin by, and a loop's return has no pin.
                               [data-map-point (number->string (if return? 0 i))] [data-tuna-at (%mark (format "point:~a" i))])
              (%draw-mark look #f #f)
              (:span.routes-name (if name name (haml (:span.routes-muted (format "Point ~a" number)))))
              (:span.routes-row-tools
                (unless %viewing
                  (%icon-button "routes-quiet routes-edit" (format "name:~a" i) 'edit "✎" "Name and note  n"))
                (unless (or %viewing return?)
                  (:span.routes-grip ([data-finger-drags] [title "Drag to another place  M-<up>, M-<down>"])
                    (%icon 'gripper "⠿"))))
              (:span.routes-end ([class (if (eq? look 'failed) "routes-bad" "routes-muted")]) facts))))))

;; The box is drawn around the field's line, which the views draw, so an empty
;; field has a place the caret can go.
(define (%draw-field view find-node)
  (let ([range (%field-range)])
    (haml (:div.routes-field-box.routes-search ([data-editing (and %finding? "true")]
                                                [data-empty (and range (= (car range) (cdr range))
                                                                 "Place or lat, lon, then RET")]
                                                [data-tuna-at (and (not %finding?) (%mark "find"))])
            (%icon 'search "/")
            (:div.routes-typed (views:draw-children view find-node))))))

(define (%draw-points view find-node)
  (let ([rows (routes/screen:point-rows (%get %summary 'points) %stretches)])
    (haml (:section.routes-points
            (:div.routes-points-head ([contenteditable %not-text])
              (:h2 "Points")
              (unless %viewing
                (%toggle "one-click" "Add a point at once where the map is pressed, as Alt does  A" (chosen-one-click)
                  (haml (:span.routes-switch ([aria-hidden "true"])))
                  "Add with one click")))
            (when find-node
              (:div.routes-find
                (:div.routes-find-line
                  (%draw-field view find-node)
                  (%icon-button "routes-quiet" "locate-add" 'location "◎" "Add the place where this device is  G")
                  (%icon-button "routes-quiet" "places" 'star-full "★" "Add a saved place  P"))
                (:div ([contenteditable %not-text]) (%draw-results))))
            (if (null? rows)
                (haml (:p.routes-muted ([contenteditable %not-text])
                        (if %viewing "No points." "Press the map, or search for a place.")))
                (haml (:ol ([contenteditable %not-text] [data-draggable (and (not %viewing) "true")])
                        (map %draw-point-row rows (iota (length rows))))))))))

(define (%draw-note note)
  (case (car note)
    [(far)
     (let-values ([(tag count near?) (apply values note)])
       (haml (:li.routes-bad
               (:span.routes-first-line (%icon 'error "!"))
               (:div (:b (if (= count 1) "1 point is off any way." (format "~a points are off any way." count)))
                 (unless near? " No way is near.")
                 (unless %viewing
                   (:div.routes-row-acts
                     (when near?
                       (%button "routes-button" "snap-all" "Move to the nearest way"
                         (if (= count 1) "Move it to the nearest way" "Move all to the nearest way")))
                     (%button "routes-button" "straight-all" "Join with straight lines" "Go straight")
                     (%button "routes-button" "delete-far" "Delete, and one undo brings back"
                       (if (= count 1) "Delete it" "Delete all"))))))))]
    [(failed)
     (let-values ([(tag i message) (apply values note)])
       (haml (:li.routes-bad
               (:span.routes-first-line (%icon 'error "!"))
               (:div (:b (format "No way from point ~a to ~a." (+ i 1) (+ i 2))) " " message
                 (unless %viewing
                   (:div.routes-row-acts
                     (%button "routes-button" (format "straight:~a" i) "Join them with a straight line" "Go straight there")
                     (%button "routes-button" "retry" "Work it out again" "Try again")))))))]
    [else
     (let-values ([(tag kind places) (apply values note)])
       (%draw-warning kind places))]))

(define (%fit-mark place)
  (%mark (format "fit:~a:~a" (%get place 'at) (%get place 'length))))

;; The choice that a warning of KIND leaves out every place of, or #f.
(define (%avoidable kind)
  (case kind [(steps) "steps"] [(ferry) "ferries"] [else #f]))

(define (%draw-warning kind places)
  (let ([one (and (null? (cdr places)) (car places))]
        [open? (memq kind %open-warnings)]
        [avoid (and (not %viewing) (%avoidable kind))])
    (haml (:li.routes-warning ([data-beside (and avoid "true")])
            (:span.routes-first-line (%icon 'warning "!"))
            (if one
                (haml (:div ([data-tuna-at (%fit-mark one)] [title "Show it on the map"])
                        (routes/screen:warning-text kind places) ", "
                        (:span.routes-muted (routes/screen:at-text (%get one 'at)))))
                (haml (:div
                        (:button.routes-open ([type "button"] [tabindex "-1"] [aria-expanded (if open? "true" "false")]
                                              [title (if open? "Hide the places" "List the places")]
                                              [data-tuna-at (%mark (format "warning:~a" kind))])
                          (:span (routes/screen:warning-text kind places))
                          (:span.routes-first-line
                            (if open? (%icon 'chevron-down "▾") (%icon 'chevron-right "▸")))))))
            (when avoid
              (:span.routes-first-line
                (%button "routes-quiet" (format "avoid:~a" avoid) "Choose ways without them" "Avoid")))
            (when (and (not one) open?)
              (:ul (map (lambda (place)
                          (haml (:li ([data-tuna-at (%fit-mark place)] [title "Show it on the map"])
                                  (routes/screen:at-text (%get place 'at))
                                  (:span.routes-end.routes-muted (routes/screen:place-size kind place)))))
                     places)))
            ;; Only a trail limit under the hardest makes a long way round.
            (when (and (not %viewing) (eq? kind 'detour))
              (:div.routes-row-acts
                (%button "routes-button" "harder"
                  (format "Take trails up to T~a" (+ 1 (%get (%get %summary 'preferences) 'trail)))
                  "Allow harder trails")))))))

(define (%draw-notes)
  (let ([found (routes/screen:notes %summary %stretches)])
    (if (null? found)
        '()
        (haml (:section.routes-notes ([contenteditable %not-text]) (:h2 "Look out for") (:ul (map %draw-note found)))))))

(define (%unknown? name) (member name '("Unknown" "Not graded")))

(define (%draw-lengths)
  (let* ([by (colour)] [rows (routes/screen:length-rows by %summary)])
    (if (null? rows)
        '()
        (haml (:section.routes-lengths ([contenteditable %not-text])
                (:div.routes-seg.routes-tabs ([role "group"] [aria-label "Colours"])
                  (map (lambda (c)
                         (haml (:button ([type "button"] [tabindex "-1"] [aria-pressed (if (eq? (car c) by) "true" "false")]
                                         [data-tuna-at (%mark (format "colour:~a" (car c)))])
                                 (cdr c))))
                    (routes/screen:colours-of (%get %summary 'sport))))
                (:div.routes-share
                  (map (lambda (row)
                         (let-values ([(name words hue m text share) (apply values row)])
                           (haml (:i ([data-hue (symbol->string hue)] [data-unknown (and (%unknown? name) "true")]
                                      [style (format "--routes-share:~a" (/ (exact (round (* 10 m))) 10.0))])))))
                    rows))
                (:ul
                  (map (lambda (row i)
                         (let-values ([(name words hue m text share) (apply values row)])
                           (haml (:li ([aria-current (and (equal? %out name) "true")] [data-tuna-at (%mark (format "out:~a" i))])
                                   (:i ([data-hue (symbol->string hue)] [data-unknown (and (%unknown? name) "true")]))
                                   (:span name (when words (:span.routes-muted " " words)))
                                   (:span.routes-end text)
                                   (:span.routes-end.routes-muted share)))))
                    rows (iota (length rows))))
                ;; The kinds count straight lines by their slope, so what is
                ;; no way is said apart.
                (let ([straight (fold-left (lambda (sum s)
                                             (if (and (eq? (%get s 'kind) 'straight) (eq? (%get s 'state) 'done))
                                                 (+ sum (%get s 'length))
                                                 sum))
                                  0.0 %stretches)])
                  (when (> straight 0)
                    (haml (:p.routes-straight (:i) (:span "Straight lines")
                            (:span.routes-end (routes/screen:length-text straight)))))))))))

(define (%figure name value unit . more)
  (haml (:div (:dd value (when unit (:small unit)))
          (:dt name (when (pair? more) (car more))))))

(define (%draw-figures)
  (let* ([s %summary] [waiting (%get s 'waiting)] [failed (%get s 'failed)]
         ;; A route none of whose stretches has a way is 0 long, which says
         ;; more than dashes.
         [none? (and (not %picture) (or (> waiting 0) (= failed 0)))]
         [more (if (and (> waiting 0) (not none?)) " …" "")]
         ;; An ellipsis reads as loading, which only a route being worked out is.
         [missing (if (> waiting 0) "…" (haml (:span.routes-muted "–")))]
         [value (lambda (text) (if none? missing (string-append text more)))]
         [height (lambda (name) (let ([h (%get s name)]) (if h (value (routes/screen:height-number h)) missing)))])
    (list
      (haml (:dl.routes-figures
              (%figure "Distance" (value (routes/screen:distance-number (%get s 'distance))) (activities/text:length-unit))
              (%figure "Time " (value (routes/screen:clock (%get s 'time))) #f
                (haml (:button.routes-quiet ([type "button"] [tabindex "-1"] [title "Set the speed"] [data-tuna-at (%mark "choices")])
                        "at " (routes/screen:speed-text (routes/model:speed (%get s 'sport))))))
              (%figure "Climb" (height 'climb) (activities/text:height-unit))
              (%figure "Descent" (height 'descent) (activities/text:height-unit))
              (%figure "Highest" (height 'highest) (activities/text:height-unit))
              (%figure "Lowest" (height 'lowest) (activities/text:height-unit))))
      ;; The row is there with nothing to say, so that a message neither
      ;; covers the figures nor moves the map when it comes.
      (cond
        [(and (> waiting 0) (not none?))
         (haml (:p.routes-busy.routes-muted ([role "status"]) (format "Working out ~a stretch~a" waiting (if (= waiting 1) "" "es"))))]
        [(and (> failed 0) (not (ask-download?)))
         (haml (:p.routes-busy.routes-bad ([role "status"])
                 (format "~a stretch~a no way and ~a not counted" failed (if (= failed 1) " has" "es have")
                   (if (= failed 1) "is" "are"))))]
        [else (haml (:p.routes-busy ([role "status"])))]))))

(define (%draw-profile)
  (let ([p %picture])
    (if (not p)
        (haml (:div.routes-plot.routes-empty.routes-muted
                (if (and (> (%get %summary 'failed) 0) (= (%get %summary 'waiting) 0) (not (ask-download?)))
                    "No way between these points yet."
                    "The profile comes with the first way.")))
        (list
          (haml (:div.routes-plot
                  (:svg ([viewBox "0 0 1000 100"] [preserveAspectRatio "none"] [aria-hidden "true"])
                    (map (lambda (area)
                           (let ([kind (car area)])
                             (haml (:path ([data-hue (symbol->string (routes/screen:hue-of (routes/screen:picture-colour p) kind))]
                                           [data-unknown (and (%unknown? kind) "true")]
                                           [data-off (and %out (not (equal? %out kind)) "true")]
                                           [d (cdr area)])))))
                      (routes/screen:picture-areas p))
                    (:path.routes-grid ([d (apply string-append
                                              (map (lambda (l) (format "M0 ~,1fH1000" (inexact (cdr l)))) (routes/screen:picture-levels p)))]))
                    (:path.routes-ridge ([d (routes/screen:picture-ridge p)])))
                  (map (lambda (gap)
                         (let-values ([(state at width) (apply values gap)])
                           (haml (:span.routes-gap ([data-state state]
                                                    [style (format "--routes-at:~a;--routes-width:~a" (%percent at) (%percent width))])))))
                    (routes/screen:picture-gaps p))
                  (map (lambda (stop)
                         (let-values ([(i look x y) (apply values stop)])
                           (%draw-mark look (eqv? i %selected)
                             (format "--routes-at:~a;--routes-y:~a" (%percent x) (%percent y)))))
                    (routes/screen:picture-stops p))
                  (map (lambda (l top?)
                         (haml (:span.routes-level ([style (format "--routes-at:~a" (%percent (cdr l)))])
                                 (car l) (when top? (string-append " " (activities/text:height-unit))))))
                    (routes/screen:picture-levels p) (%last-only (routes/screen:picture-levels p)))
                  (:span.routes-cursor)
                  (:span.routes-tip (:b) (:span))))
          (haml (:div.routes-axis
                  (map (lambda (tick i)
                         (let-values ([(text at odd?) (apply values tick)])
                           (haml (:span ([class (and odd? "routes-odd")] [style (format "--routes-at:~a" (%percent at))])
                                   text
                                   ;; A narrow view drops the odd figures, so
                                   ;; there the second says the unit.
                                   (when (< i 2)
                                     (:small ([class (if (= i 0) "routes-wide-unit" "routes-narrow-unit")])
                                       " " (activities/text:length-unit)))))))
                    (routes/screen:picture-ticks p) (iota (length (routes/screen:picture-ticks p))))))))))

(define (%last-only items)
  (map (lambda (i) (= i (- (length items) 1))) (iota (length items))))

(define (%draw-ask)
  (if (not (or (ask-download?) (ask-nearby?)))
      '()
      (let*-values ([(needs) (if %downloading (car %downloading) (%asked))]
                    [(title rows button) (routes/screen:download-question needs %region)])
        (haml (:div.routes-ask ([contenteditable %not-text])
                (:h2 (cond [(ask-download?) title]
                           [(null? (cdr needs)) "A map area next to the route"]
                           [else "Map areas next to the route"]))
                (:p (if (ask-download?)
                        "They stay on this computer. After that, routes in this area need no network."
                        "The route is drawn, but ways just over the edge of its map area may be missed without the area next to it."))
                (:table
                  (:tbody
                    (map (lambda (row need i)
                           (let-values ([(what server size) (apply values row)])
                             (haml (:tr (:td what (:br) (:span.routes-muted server))
                                     (:td (%need-state need i size))))))
                      rows needs (iota (length needs)))))
                (:div.routes-acts
                  (if %downloading
                      (%button "routes-button" "cancel-download" "Stop downloading" "Cancel")
                      (list (%button "routes-button" "download" (string-append button "  RET") button (%key "RET"))
                            (if (ask-download?)
                                (%button "routes-button" "straight-only" "Draw this route with straight lines  s" "Only straight lines"
                                  (%key "s"))
                                (%button "routes-button" "not-now" "Ask again after a restart" "Not now"))))))))))

(define (%need-state need i size)
  (cond [(or (not %downloading) (> i (cdr %downloading))) size]
        [(< i (cdr %downloading)) "Done"]
        [else
         (let ([bytes (brouter:area-bytes-fetched)] [total (%get need 'size)])
           (list (routes/screen:download-progress need bytes)
             (if (and (eq? (%get need 'kind) 'area) total (> bytes 0))
                 (haml (:progress ([max total] [value bytes])))
                 '())))]))

(define (%tool part text title) (%button "routes-quiet" part title text))

(define (%draw-tools)
  (if %viewing
      '()
      (haml (:div.map-controls
              (:div.routes-group
                (%icon-button "routes-quiet" "undo" 'discard "↶" "Undo  C-/")
                (%icon-button "routes-quiet" "redo" 'redo "↷" "Redo  C-?"))
              (:div.routes-group.routes-wide
                (%tool "reverse" "Reverse" "Reverse the route  r")
                (%tool "close" "Close the loop" "Close the loop  l")
                (if (and %summary (routes/screen:loop? (%get %summary 'points)))
                    (haml (:button.routes-quiet ([type "button"] [tabindex "-1"] [disabled] [title "The route already returns to its start"])
                            "Out and back"))
                    (%tool "back" "Out and back" "Out and back  b")))
              (:div.routes-group
                (%icon-button "routes-quiet routes-wide" "more" 'ellipsis "…" "More")
                (%icon-button "routes-quiet routes-narrow" "more-all" 'ellipsis "…" "More"))))))

;; The browser reads the rows in the order of the text, so what holds the
;; search field is drawn before the map, which the style sheet places.
(define (%draw-body node view)
  (let ([map-node (%child 'map)] [find-node (%child 'find)])
    (haml (:tuna-routes ([id (format "routes-~a" (views:id view))] ["src" %data-source]
                         ["map" (map:element-id %map view)] ["found" (and %finding? (pair? (found)) (field-text))])
            (:article.routes-plan ([data-asking (and (ask-download?) "true")])
              (if %summary
                  (list
                    (haml (:aside.routes-side
                            (%draw-head)
                            (if %choosing? (%draw-choices) (%draw-how))
                            (%draw-points view (and (not %viewing) find-node))
                            (%draw-notes)
                            (%draw-lengths)))
                    (haml (:div.routes-foot ([contenteditable %not-text]) (%draw-figures) (%draw-profile)))
                    (%draw-ask))
                  (haml (:aside.routes-side ([contenteditable %not-text]) (:p "Working it out…"))))
              (:div.routes-map.map-place ([contenteditable %not-text])
                (views:draw-children view map-node)
                (%draw-tools)))))))

(define (%draw-root node view) (views:draw-children view node))

(define (%refuse node edit) #f)

;; A line break would hide what is before it.
(define (%field-edit? node edit)
  (and %finding?
       (let ([inserted (buffers:piece-document (buffers:edit-inserted edit))] [start (buffers:edit-start edit)])
         (and (= 1 (document:line inserted (document:length inserted)))
              (> start (document:node-start node))
              (<= (+ start (buffers:piece-length (buffers:edit-removed edit))) (- (document:node-end node) 2))))))

(buffers:define-kind %root (content nodes) (consent %refuse) (draw %draw-root))
(buffers:define-kind %body (content nodes) (whole) (consent %refuse) (draw %draw-body))
(buffers:define-kind %find-place (isolating) (consent %field-edit?))
(buffers:define-kind %map-place (consent %refuse))

;;; Working out what the page shows

(define (%publish-data! data)
  (unless (equal? data %data)
    ;; The page may still be fetching the one just superseded.
    (when %old-data-source (web:withdraw! %old-data-source))
    (set! %old-data-source %data-source)
    (set! %data data)
    (set! %data-source (and data (web:publish! (json->bytevector data) "application/json" #f)))))

(define (%publish-gpx! text title)
  (unless (equal? text %gpx)
    (when %gpx-source (web:withdraw! %gpx-source))
    (set! %gpx text)
    (set! %gpx-source (and text (web:publish! (string->utf8 text) "application/gpx+xml" (string-append title ".gpx"))))))

;; The points with a mark: a loop's return has none.
(define (%marked points)
  (iota (- (length points) (if (routes/screen:loop? points) 1 0))))

(define (%pins points)
  (let ([loop? (routes/screen:loop? points)])
    (map (lambda (i)
           (let ([p (list-ref points i)])
             (let-values ([(mark tail) (routes/screen:point-mark points %stretches i)])
               (map:pin (car (%get p 'position)) (cdr (%get p 'position)) (format "Point ~a" (+ i 1)) i (%get p 'name)
                 (if (and loop? (= i 0) (not (%get p 'far))) 'both (routes/screen:point-look points i))
                 mark))))
      (%marked points))))

(define (%tails points)
  (filter values
    (map (lambda (i)
           (let-values ([(mark tail) (routes/screen:point-mark points %stretches i)])
             (and tail (map:stretch i #f 'tail (list mark tail)))))
      (%marked points))))

(define (%show-on-map! line points)
  (map:set-kinds! %map (routes/screen:hues (routes/screen:line-colour line)))
  (map:set-stretches! %map
    (if %line-hidden?
        '()
        ;; The tails go last: the page's pointer counts the places of the
        ;; lines before them.
        (append (map (lambda (l)
                       (let-values ([(from to kind places samples) (apply values l)])
                         ((if (eq? (%get (list-ref %stretches from) 'kind) 'straight) map:dashed-stretch map:stretch)
                           from to kind places)))
                  %lines)
          (%tails points))))
  (map:set-points! %map (%pins points))
  (map:bring-out! %map %out)
  (map:select-point! %map %selected)
  (map:set-gestures! %map (if %viewing '(scroll) '(press drag scroll menu)))
  (buffers:with-buffer %buffer (options:set-local! map:units (activities/text:units))))

(define (%datums)
  (let ([text (field-text)])
    (list
      (%body (list (cons 'key 'body) (cons 'version %version))
        (%find-place '((key . find)) text "\n")
        (%map-place '((key . map)) (map:atom %map) "\n")))))

;; Point stays on the field's line, also where the field is not drawn: on the
;; map's line the browser cannot name the caret, and what is typed next is
;; refused.
(define (%rest-point!)
  (let ([at (car (%field-range))])
    (for-each (lambda (view) (views:set-point! view at)) (views:showing %buffer))))

(define (%write!)
  (set! %version (+ %version 1))
  (let ([datums (%datums)])
    (buffers:with-read-only-inhibited %buffer
      (buffers:with-silent-edits %buffer
        (buffers:reconcile! %buffer (document:token (buffers:document %buffer) 0) datums))))
  (unless %finding? (%rest-point!)))

(define (%rename! title)
  (let ([name (format "*Route: ~a*" title)])
    (unless (string=? name (buffers:name %buffer))
      (buffers:rename! %buffer name))))

(define (%keep-open!)
  (let ([now (and (buffer) (cons (buffers:name %buffer) %viewing))])
    (unless (equal? now (open-page))
      (saved:set! open-page now))))

(define (%places-kept)
  "Returns the positions of the saved places, or else of the newest saved route's points, or #f with neither."
  (let* ([places (map cdr (routes/model:places))]
         [routes (if (null? places) (routes/model:saved) '())]
         [at (if (null? routes)
                 places
                 (map (lambda (p) (%get p 'position)) (routes/model:points (%get (car routes) 'id))))])
    (and (pair? at) at)))

(define (middle)
  "Returns the (longitude . latitude) in the middle of the map, or #f where it shows too much to say where."
  (let ([c (map:camera %map)])
    (and c (> (vector-ref c 2) 2) (cons (vector-ref c 0) (vector-ref c 1)))))

(define (%keep-view!)
  (let ([c (or (map:camera %map) (last-camera))])
    (when c (map:set-camera! %map (vector-ref c 0) (vector-ref c 1) (vector-ref c 2)))))

;; An empty route has nothing for the map to fit.
(define (%open-empty!)
  (cond
    [(last-camera) => (lambda (c) (map:set-camera! %map (vector-ref c 0) (vector-ref c 1) (vector-ref c 2)))]
    [(%places-kept) => (lambda (places) (map:fit-places! %map places))]
    ;; Not a fit, which would take the map to the first point added to it.
    [else (map:set-camera! %map 0 0 0)]))

;; An insert or a delete before the selected point moves its index. A loop's
;; start and return share a position, so the nearest to the old index is it.
(define (%selection positions)
  (let ([there (filter (lambda (i) (equal? (list-ref positions i) %selected-at)) (iota (length positions)))])
    (cond
      [(pair? there)
       (fold-left (lambda (best i) (if (< (abs (- i %selected)) (abs (- best %selected))) i best)) (car there) (cdr there))]
      [(< %selected (length positions)) %selected]
      [else #f])))

(define (%update!)
  (let* ([id %viewing]
         [summary (routes/model:summary id)]
         [stretches (routes/model:stretches id)]
         [profile (routes/model:profile id)]
         [gpx (routes/model:gpx id)]
         [changed-at (and id (let ([entry (find (lambda (e) (eqv? (%get e 'id) id)) (routes/model:saved))])
                               (and entry (%get entry 'changed))))]
         [unsaved? (and (not id) (routes/model:draft-changed?))])
    ;; Reading the route can pause, and what was read before a change does
    ;; not go with what was read after it.
    (when (and (buffer) (eqv? id %viewing) (not %stale?))
      (let* ([points (%get summary 'points)]
             [positions (map (lambda (p) (%get p 'position)) points)]
             [by (if (assq (chosen-colour) (routes/screen:colours-of (%get summary 'sport))) (chosen-colour) 'slope)]
             [line (routes/screen:make-route-line by profile points stretches)]
             [lines (routes/screen:map-lines line points)])
        (set! %summary summary)
        (set! %stretches stretches)
        (when (and (pair? positions) (or (ask-download?) (ask-nearby?))) (%name-region! (car positions)))
        (set! %changed-at changed-at)
        (set! %unsaved? unsaved?)
        (set! %lines lines)
        (set! %picture (routes/screen:profile-picture line points))
        (when %selected (set! %selected (%selection positions)))
        (set! %selected-at (and %selected (list-ref positions %selected)))
        (%publish-data! (and %picture (routes/screen:cursor-data line lines)))
        (%publish-gpx! (and (pair? stretches) gpx) (%get summary 'title))
        (%show-on-map! line points)
        (cond
          [%refit?
           (set! %refit? #f)
           (if (pair? positions) (map:refit! %map) (%open-empty!))]
          ;; A page opened later on a fitted map with nothing to fit would show
          ;; the world.
          [(and (null? positions) (pair? %positions)) (%keep-view!)])
        ;; A mark is a point's index, which a change to the points moves.
        (unless (equal? positions %positions) (set! %marked-points '()))
        (set! %positions positions)
        (%rename! (%get summary 'title))
        (%keep-open!)
        (%write!)))))

(define %drawer #f)
(define %stale? #f)

;; The name of where the map areas asked about are, and the position it was
;; looked up for.
(define %region #f)
(define %region-at #f)

(define (%name-region! at)
  (unless (equal? at %region-at)
    (set! %region-at at)
    (set! %region #f)
    (spawn-task
      (lambda (restore)
        ;; A question that cannot name the region still asks.
        (let ([name (guard (c [(not (or (cancelled? c) (warning-only? c))) #f]) (routes/model:region at))])
          (restore (lambda ()
                     (set! %region name)
                     (redraw!))))))))

(define (redraw!)
  "Works out what the page shows again, after the caller. Changes that come while it works are worked out together."
  (set! %stale? #t)
  (unless (and %drawer (not (eq? (task-state %drawer) 'done)))
    (set! %drawer
      (spawn-task
        (lambda (restore)
          (let loop ()
            (when (and %stale? (buffer))
              (set! %stale? #f)
              (%update!)
              (loop))))))))

(define (refit!)
  "Fits the map to the route at the next working out."
  (set! %refit? #t)
  (redraw!))

(define (make! . name)
  "Returns the buffer of the route's page, made if there is none, under NAME when one is given."
  (or (buffer)
      (let ([b (buffers:make (if (pair? name) (car name) "*Route*")
                 (%root '() (%body '((key . body) (version . 0)))))])
        (set! %buffer b)
        (set! %map (map:make b))
        (map:set-follows! %map #f)
        (map:set-buttons! %map '(ground shading contours zoom fit locate))
        (map:set-line-details! %map '(arrows distances))
        (map:set-ground! %map (chosen-ground))
        (map:set-terrain! %map (chosen-terrain))
        (set! %positions '())
        (set! %summary #f)
        (set! %finding? #f)
        (buffers:set-silent! b #t)
        (modes:set-major-mode mode b)
        (%write!)
        (buffers:set-read-only! b #t)
        b)))

(define (show! id)
  "Shows on the page the route being planned, or for an ID the saved route, as it was saved."
  (unless (eqv? id %viewing) (stop-find!))
  (set! %viewing id)
  (routes/model:heighten! id)
  (set! %selected #f)
  (set! %out #f)
  (set! %marked-points '())
  (set! %line-hidden? #f)
  (set! %warning -1)
  (set! %open-warnings '())
  (set! %choosing? #f)
  (set! %summary #f)
  (set! %positions '())
  (when %map (map:set-stretches! %map '()) (map:set-points! %map '()))
  (refit!))

(define (reopen!)
  "Makes again, without showing it, the page there was when Tuna last ran, under the name its views kept."
  (let ([kept (open-page)])
    (when (and kept (not (buffer)))
      (make! (car kept))
      (show! (and (exists (lambda (e) (eqv? (%get e 'id) (cdr kept))) (routes/model:saved)) (cdr kept))))))

(define (mark-place! place)
  "Marks PLACE on the map, or nothing with #f."
  (when %map (map:set-marker! %map place)))

(define (select! i)
  "Selects the point I, or with #f none."
  (set! %selected i)
  (set! %selected-at (and i (let ([points (routes/model:points %viewing)])
                              (and (< i (length points)) (%get (list-ref points i) 'position)))))
  (when %map (map:select-point! %map i)))

(define (choose! open?)
  "Opens the choices, or closes them."
  (set! %choosing? open?))

(define (bring-out! row)
  "Brings out the stretches of the kind in ROW of the lengths, or of none when it is the one brought out."
  (let* ([rows (routes/screen:length-rows (colour) %summary)]
         [kind (and (< row (length rows)) (car (list-ref rows row)))])
    (set! %out (and kind (not (equal? kind %out)) kind)))
  (when %map (map:bring-out! %map %out)))

(define (set-colour! by)
  "Colours the line, the profile and the lengths by BY: slope, surface, way or grade."
  (saved:set! chosen-colour by)
  (set! %out #f)
  (redraw!))

(define (next-colouring!)
  "Colours by the next of the ways the sport's line can be coloured."
  (let* ([ways (map car (routes/screen:colours-of (%get %summary 'sport)))]
         [rest (memq (colour) ways)])
    (set-colour! (if (and rest (pair? (cdr rest))) (cadr rest) (car ways)))))

(define (next-kind!)
  "Brings out the next kind in the lengths, and after the last none."
  (let* ([names (map car (routes/screen:length-rows (colour) %summary))]
         [rest (and %out (member %out names))])
    (bring-out! (cond [(not %out) 0]
                      [rest (- (length names) (length (cdr rest)))]
                      [else (length names)]))))

(define (toggle-warning! kind)
  "Lists the places of the warnings of KIND, or hides them."
  (set! %open-warnings (if (memq kind %open-warnings) (remq kind %open-warnings) (cons kind %open-warnings))))

(define (next-warning!)
  "Returns the places of the route where the next warning is, in the order listed, or #f with none."
  (let ([found (apply append
                 (map (lambda (note) (if (eq? (car note) 'warning) (caddr note) '()))
                   (routes/screen:notes %summary %stretches)))])
    (and (pair? found)
         (begin
           (set! %warning (mod (+ %warning 1) (length found)))
           (let ([place (list-ref found %warning)])
             (part-places (%get place 'at) (%get place 'length)))))))

(define (marked-points)
  "Returns the indices of the marked points."
  %marked-points)

(define (toggle-mark! i)
  "Marks the point I, or unmarks it."
  (set! %marked-points (if (memv i %marked-points) (remv i %marked-points) (cons i %marked-points))))

(define (toggle-line!)
  "Hides the line on the map, or shows it again."
  (set! %line-hidden? (not %line-hidden?))
  (redraw!))

(define (map-switched!)
  "Keeps the ground and terrain the map's buttons chose."
  (when %map
    (saved:set! chosen-ground (map:ground %map))
    (saved:set! chosen-terrain (map:terrain %map))))

(define (set-downloading! i)
  "Shows the need I of those asked about as being downloaded, or with #f that none is."
  ;; What was asked about is kept, since one downloaded is needed no longer.
  (set! %downloading (and i (cons (if %downloading (car %downloading) (%asked)) i))))

(define (set-locating! on?)
  (set! %locating? on?))

(define (start-find!)
  "Takes text in the search field."
  (let ([b (buffer)])
    (when (and b (not %viewing) (%field-range))
      (set! %finding? #t)
      (buffers:set-read-only! b #f)
      (buffers:with-buffer b (options:set-local! views:cursor-visible #t))
      (let ([end (cdr (%field-range))])
        (for-each (lambda (view) (views:set-point! view end)) (views:showing b))))))

(define (stop-find!)
  "Clears the search field and stops taking text in it."
  (let ([b (buffer)])
    (when (and b %finding?)
      (let ([range (%field-range)])
        (when range
          (buffers:with-read-only-inhibited b
            (buffers:splice! b (car range) (cdr range) (document:from-utf8 (string->utf8 "")))))))
    (set! %finding? #f)
    (set! %found #f)
    (set! %chosen 0)
    (when b
      (buffers:set-read-only! b #t)
      (buffers:with-buffer b (options:set-local! views:cursor-visible #f))
      (%rest-point!))))

(define (set-found! text found)
  "Shows FOUND, the places found for TEXT, or searching."
  (set! %found found)
  (set! %found-text text)
  (set! %chosen 0))

(define (move-choice! by)
  "Moves the choice among the places found by BY."
  (let ([list (found)])
    (when (pair? list) (set! %chosen (mod (+ %chosen by) (length list))))))

(define (part-places at length)
  "Returns the places of the route from the distance AT for LENGTH metres, as routes/model:profile has them."
  (let* ([profile (routes/model:profile %viewing)]
         [distance (%get profile 'distance)] [longitude (%get profile 'longitude)] [latitude (%get profile 'latitude)])
    (filter values
      (map (lambda (i)
             (and (<= at (vector-ref distance i) (+ at length))
                  (cons (vector-ref longitude i) (vector-ref latitude i))))
        (iota (vector-length distance))))))

(define (%killed b)
  (when (eq? b %buffer)
    (%publish-data! #f)
    (%publish-gpx! #f "")
    (set! %buffer #f)
    (set! %map #f)
    (set! %viewing #f)
    (set! %finding? #f)
    (saved:set! open-page #f)))

(hooks:add! buffers:killed %killed)
(tables:set! web:stylesheets 'routes "page.css")
(tables:set! web:scripts 'routes "page.js")

(hooks:add! map:moved
  (lambda (m)
    (when (and (buffer) (eq? m %map))
      (let ([camera (map:camera m)])
        ;; A map with nothing to fit shows the whole world, which is no place
        ;; to come back to.
        (when (> (vector-ref camera 2) 2)
          (saved:set! last-camera camera))))))