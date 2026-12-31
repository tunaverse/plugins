#!tuna
(plugin (activities page))
(import (activities store) (activities text)
        (except (drop-prefix (activities reading) activities/reading:) %scope lap)
        (activities on-thread) (ui graph)
        (map) (buffers) (document) (views) (modes) (ui) (icons) (keys) (hooks) (commands) (options) (tables) (web) (haml))

(define %self (current-owner))

(tables:define-table keymap "Keys on the page of an activity.")

(tables:define-table notes-keymap "Keys while the notes of an activity take text, before those of its page.")

(tables:define-table click-keymap "Clicks on the page of an activity, whose part names what was clicked.")

(hooks:define-hook mode-hook "Called in the page of an activity as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Activity") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define-record-type %page
  (sealed #t)
  (fields (mutable activity) (mutable recordings) (mutable preferred) (mutable reading) (mutable map) (mutable source)
          (mutable units-changes) (mutable axis) (mutable tint) (mutable lap) (mutable at) (mutable writing?)))

(define %pages (make-weak-eq-hashtable))

;; A reading is worked out on a thread of its own, so the units may change
;; before it ends, even back to what they were: a page keeps how many
;; changes there had been when its reading began, not the units.
(define %units-changes 0)

(define (page? v) "Returns whether V is a buffer that shows an activity." (and (buffers:buffer? v) (eq-hashtable-contains? %pages v)))

(define (%page-of who b) (or (eq-hashtable-ref %pages b #f) (assertion-violation who "not the page of an activity" b)))

(define (activity b) "Returns the activity that the buffer B shows." (%page-activity (%page-of 'activities/page:activity b)))

(define (%all) (filter (lambda (b) (eq-hashtable-contains? %pages b)) (buffers:all)))

(define (buffer id) (find (lambda (b) (eqv? id (activities/store:activity-id (activity b)))) (%all)))

(define (%buffer-name a)
  (format "*~a, ~a*" (activities/text:title a) (activities/text:short-date (activities/store:activity-local-start a))))

(define-record-type %number (sealed #t) (fields text unit name))

(define %joules-a-kilocalorie 4184)

(define %long-pause 30)

(define (%figures a reading)
  (let* ([sport (activities/store:activity-sport a)] [figure (lambda (name) (activities/store:figure a name))]
         [positive (lambda (name) (positive (figure name)))]
         [moving (or (figure 'moving-time) 0)] [elapsed (or (figure 'elapsed-time) moving)] [paused? (> (- elapsed moving) %long-pause)]
         [height (lambda (v name) (and v (>= v 1) (make-%number (activities/text:height-text v) (activities/text:height-unit) name)))]
         [pauses (length (reading-pauses reading))]
         [strokes? (eq? 'strokes (%cadence-kind sport))] [power? (and (by-power? sport (figure 'average-power)) #t)])
    (values
      (list
        (cons 'distance
          (let ([d (positive 'distance)])
            (and d (if (activities/text:in-metres? sport)
                       (make-%number (activities/text:count d) "m" "Distance")
                       (make-%number (activities/text:length-text d) (activities/text:length-unit) "Distance")))))
        (cons 'time (make-%number (activities/text:clock moving) "" (if paused? "Moving" "Time")))
        (cons 'speed
          (let ([v (positive 'average-speed)])
            (and v (make-%number (activities/text:rate-text sport v) (activities/text:rate-unit sport) (activities/text:rate-name sport)))))
        (cons 'climb (height (figure 'climb) "Climb"))
        (cons 'heart-rate (let ([v (positive 'average-heart-rate)]) (and v (make-%number (activities/text:count v) "bpm" "Heart rate"))))
        (cons 'power (let ([v (positive 'average-power)]) (and v (make-%number (activities/text:count v) "W" "Power"))))
        (cons 'weighted-power
          (let ([v (and power? (positive 'weighted-power))]) (and v (make-%number (activities/text:count v) "W" "Weighted power"))))
        (cons 'cadence
          (let ([v (and strokes? (positive 'average-cadence))])
            (and v (make-%number (activities/text:cadence-text sport v) (activities/text:cadence-unit sport) "Stroke rate"))))
        (cons 'highest
          (let ([high (figure 'highest)] [low (figure 'lowest)])
            (and high low (> high low) (make-%number (activities/text:height-text high) (activities/text:height-unit) "Highest"))))
        (cons 'elapsed
          (and paused?
               (make-%number (activities/text:clock elapsed)
                 (if (> pauses 0) (format "with ~a ~a" pauses (if (= pauses 1) "pause" "pauses")) "") "Elapsed")))
        (cons 'descent (height (figure 'descent) "Descent"))
        (cons 'energy (let ([v (positive 'energy)]) (and v (make-%number (activities/text:count (/ v %joules-a-kilocalorie)) "kcal" "Energy")))))
      (cond
        [(eq? sport 'hiking) '(distance climb time highest heart-rate)]
        [(eq? sport 'walking) '(distance time climb heart-rate)]
        [strokes? '(distance time speed cadence power heart-rate)]
        [power? '(time power weighted-power distance speed heart-rate)]
        [else '(distance time speed climb heart-rate)]))))

(define (%cadence-kind sport)
  (let ([kind (tables:ref activities/store:sports sport)]) (and kind (activities/store:sport-kind-cadence kind))))

(define %most-first 5)

(define (%take n items) (if (> (length items) n) (list-head items n) items))

;; The figures a sport is judged by stand large; of the rest, one that a
;; graph shows is left to the graph.
(define (%chosen-figures a reading)
  (let-values ([(figures order) (%figures a reading)])
    (let* ([there (filter cdr figures)] [first (%take %most-first (filter (lambda (name) (assq name there)) order))]
           [drawn (map graph-series (reading-graphs reading))]
           [graph (lambda (name) (if (eq? name 'climb) 'altitude name))])
      (values (map (lambda (name) (cdr (assq name there))) first)
        (map cdr (remp (lambda (f) (or (memq (car f) first) (eq? (car f) 'highest) (memq (graph (car f)) drawn))) there))))))

;; The page's text is its notes, which a browser edits natively, and a tap
;; anywhere else would be taken for a place in them.
(define %not-text "false")

(define (%mark part) (views:keymap-mark click-keymap part))

(define (%percent share) (let ([hundredths (exact (round (* 10000 share)))]) (format "~a%" (/ hundredths 100.0))))

(define (%unit unit) (if (string=? unit "") '() (haml (:small unit))))

(define (%draw-figure f)
  (haml (:div (:dt (%number-name f)) (:dd (%number-text f) (%unit (%number-unit f))))))

;; In the order a recording's series are told in, those of no order after.
(define %told-series '(latitude altitude heart-rate distance speed cadence power))

(define (%series-words series)
  (let ([named (filter (lambda (name) (not (memq name '(time longitude stretch)))) series)])
    (map (lambda (name) (if (eq? name 'latitude) "position" (%spaced (symbol->string name))))
      (append (filter (lambda (name) (memq name named)) %told-series)
        (remp (lambda (name) (memq name %told-series)) named)))))

;; A borrowed speed goes with its distance.
(define (%lent-words r)
  (let ([lent (activities/store:recording-lent r)])
    (%series-words (if (memq 'distance lent) (remq 'speed lent) lent))))

(define (%listed words)
  (cond
    [(null? words) ""]
    [(null? (cdr words)) (car words)]
    [(null? (cddr words)) (string-append (car words) " and " (cadr words))]
    [else (string-append (car words) ", " (%listed (cdr words)))]))

(define (%source-of r)
  (or (activities/store:recording-device r) (activities/store:recording-file r)))

(define (recording-label r recordings)
  "Returns what recording R is told by among RECORDINGS: its source, with its file where another has the same."
  (let ([source (%source-of r)])
    (if (and (activities/store:recording-device r)
             (< 1 (length (filter (lambda (other) (string=? source (%source-of other))) recordings))))
        (format "~a (~a)" source (activities/store:recording-file r))
        source)))

(define (%labels lenders recordings)
  (%listed (map (lambda (r) (recording-label r recordings)) lenders)))

;; What is borrowed, those lending the same series told together.
(define (%borrowings recordings)
  (let loop ([rest (filter (lambda (r) (pair? (%lent-words r))) recordings)])
    (if (null? rest)
        '()
        (let ([words (%lent-words (car rest))])
          (let-values ([(same others) (partition (lambda (r) (equal? words (%lent-words r))) rest)])
            (cons (format "~a from ~a" (%listed words) (%labels same recordings))
              (loop others)))))))

(define (%draw-made recordings)
  (let ([borrowed (%borrowings recordings)])
    (haml (:p.activities-made
            (icons:icon 'files "") " " (format "From ~a recordings" (length recordings))
            (if (null? borrowed)
                ""
                (fold-left (lambda (all one) (string-append all "; " one)) (string-append ": " (car borrowed)) (cdr borrowed)))
            "."))))

(define (%draw-head a recordings)
  (haml (:header.activities-head ([contenteditable %not-text])
          (:h1 (activities/text:title a))
          (:p (:span.activities-kind (activities/text:sport-name (activities/store:activity-sport a)))
              (:span (activities/text:date-and-time (activities/store:activity-local-start a))))
          (when (pair? (cdr recordings)) (%draw-made recordings)))))

(define (%laps-name reading)
  (cond
    [(not (reading-split? reading)) "Laps"]
    [(eq? (activities/text:units) 'imperial) "Miles"]
    [else "Kilometres"]))

(define (%along-axis lap axis) (if (eq? axis 'time) (lap-by-time lap) (lap-by-distance lap)))

;; A difference too small to read is not drawn as a large one.
(define %least-difference 1/20)

;; Bars from under the slowest to the fastest, so that laps nearly alike
;; still differ. A lap of a few seconds is no measure of the slowest.
(define (%bar-share laps below)
  (let* ([values (map lap-judged laps)] [long (map lap-judged (filter (lambda (lap) (> (- (lap-to lap) (lap-from lap)) 20)) laps))]
         [high (fold-left max 0 values)] [low (fold-left min high (if (null? long) values long))] [foot (max 0 (- low (* below (max (- high low) (* %least-difference high)))))])
    (lambda (lap) (if (> high foot) (max 0 (min 1 (/ (- (lap-judged lap) foot) (- high foot)))) 1))))

(define (%draw-strip reading axis)
  (let* ([laps (reading-laps reading)] [tall (%bar-share laps 0.6)])
    (haml (:div.activities-strip
            (:div.activities-margin (:span (%laps-name reading)))
            (:div.activities-plot.activities-laps-plot
              (map (lambda (lap i)
                     (let ([along (%along-axis lap axis)])
                       (haml (:i ([data-lap i] [class (and (>= i 9) "activities-two-digits")] [data-tuna-at (%mark (format "lap:~a" i))]
                                  [style (format "--activities-number:~a;--activities-from:~a;--activities-wide:~a;--activities-tall:~a" i
                                           (%percent (car along)) (%percent (- (cdr along) (car along))) (%percent (max 0.08 (tall lap))))])
                               (:span (+ i 1))))))
                laps (iota (length laps))))))))

(define %stops '(0 25 50 75 100))

(define (%path class fill stroke d) (haml (:path ([class class] [fill fill] [stroke stroke] [d d]))))

(define (%draw-breaks pauses axis)
  (map (lambda (p)
         (let-values ([(long from to at) (apply values p)])
           (cond
             [(eq? axis 'time)
              (haml (:rect.activities-break ([x (format "~,1f" (* 1.0 from ui/graph:graph-width))] [width (format "~,1f" (* 1.0 (- to from) ui/graph:graph-width))] [y "0"] [height ui/graph:graph-height])))]
             [(>= long 60) (haml (:path.activities-pause ([d (format "M~,1f 0V~a" (* 1.0 at ui/graph:graph-width) ui/graph:graph-height)])))]
             [else '()])))
    pauses))

;; Both sets of a graph's upright lines are drawn, and the width of the
;; view shows one.
(define (%draw-grid ticks)
  (map (lambda (marks class)
         (haml (:path ([class (string-append "activities-grid " class)]
                       [d (apply string-append (map (lambda (tick) (format "M~a 0V~a" (exact (round (* ui/graph:graph-width (car tick)))) ui/graph:graph-height)) marks))]))))
    ticks '("activities-many" "activities-few")))

(define (%lenders series recordings)
  (filter (lambda (r) (memq series (activities/store:recording-lent r))) recordings))

(define (%sources lenders)
  (%listed (fold-left (lambda (out r)
                        (let ([source (%source-of r)])
                          (if (member source out) out (append out (list source)))))
             '() lenders)))

(define (%draw-graph g reading recordings axis tint name)
  (let* ([series (symbol->string (graph-series g))] [tinted? (eq? tint (graph-series g))] [id (string-append name "-" series)]
         [paint (string-append "url(#" id ")")] [paths (cdr (assq axis (graph-paths g)))])
    (haml (:section.activities-graph ([data-series series] [data-tinted tinted?] [class (and (< (graph-size g) 0.8) "activities-low")]
                                      [style (format "--activities-size:~a;--activities-shown:var(--activities-~a-text);--activities-down:var(--activities-~a-down)"
                                               (graph-size g) series series)])
            (:div.activities-margin
              (:h2 (:span (graph-name g))
                   (when (pair? (reading-track reading))
                     (:button.activities-tint ([type "button"] [tabindex "-1"] [aria-pressed (if tinted? "true" "false")]
                                               [title (string-append "Colour the track by " (string-downcase (graph-name g)))]
                                               [data-tuna-at (%mark (string-append "tint:" series))])
                       (icons:icon 'map "◫"))))
              (:p.activities-value (:b.activities-resting (graph-rest g)) (:b.activities-at-cursor) (:small (graph-unit g)))
              (when (graph-most g) (:p.activities-rest (graph-most g)))
              (let ([lenders (%lenders (graph-series g) recordings)])
                (when (pair? lenders)
                  (haml (:p.activities-lent ([title (string-append "The main recording has none: from " (%labels lenders recordings))])
                          "from " (%sources lenders))))))
            (:div.activities-plot
              (:svg ([viewBox (format "0 0 ~a ~a" ui/graph:graph-width ui/graph:graph-height)] [preserveAspectRatio "none"] [aria-hidden "true"])
                (:defs
                  (:linearGradient ([id id] [x1 "0"] [x2 "0"] [y1 "0"] [y2 ui/graph:graph-height] [gradientUnits "userSpaceOnUse"])
                    (map (lambda (o) (haml (:stop ([offset (format "~a%" o)] [class (format "activities-stop-~a" o)])))) %stops)))
                (%draw-breaks (reading-pauses reading) axis)
                (%path "activities-area" paint #f (cdr paths))
                (%draw-grid (cdr (assq axis (reading-ticks reading))))
                (:path.activities-grid ([d (apply string-append (map (lambda (l) (format "M0 ~aH~a" (exact (round (* ui/graph:graph-height (car l)))) ui/graph:graph-width)) (graph-levels g)))]))
                (%path "activities-line" #f paint (car paths)))
              (:i.activities-dot))
            (:div.activities-levels
              (map (lambda (l) (haml (:span ([style (string-append "--activities-at:" (%percent (car l)))]) (cdr l)))) (graph-levels g)))))))

(define (%draw-axis a reading axis)
  (let ([choice (lambda (its name)
                  (haml (:button ([type "button"] [tabindex "-1"] [aria-pressed (if (eq? its axis) "true" "false")]
                                  [data-tuna-at (%mark (format "along:~a" its))]) name)))]
        [sport (activities/store:activity-sport a)])
    (haml (:div.activities-axis
            (:div.activities-margin
              (when (cdr (assq 'distance (graph-paths (car (reading-graphs reading)))))
                (:span.activities-choice ([role "group"] [aria-label "Along"]) (choice 'distance "Distance") (choice 'time "Time"))))
            (:div.activities-plot
              (map (lambda (span)
                     (haml (:i.activities-lost ([title "No position here"] [style (format "--activities-from:~a;--activities-wide:~a" (%percent (car span)) (%percent (- (cdr span) (car span))))]))))
                (or (cdr (assq axis (reading-lost reading))) '()))
              (map (lambda (marks class)
                     (map (lambda (tick) (haml (:span ([class class] [style (string-append "--activities-at:" (%percent (car tick)))]) (cdr tick)))) marks))
                (cdr (assq axis (reading-ticks reading))) '("activities-many" "activities-few"))
              (:b.activities-place))
            (:span.activities-axis-unit
              (cond [(eq? axis 'time) ""] [(activities/text:in-metres? sport) "m"] [else (activities/text:length-unit)]))))))

(define (%draw-graphs a reading recordings axis tint name)
  (haml (:div.activities-graphs ([contenteditable %not-text])
          (when (and (pair? (reading-laps reading)) (%along-axis (car (reading-laps reading)) axis))
              (%draw-strip reading axis))
          (:div.activities-stack
            (map (lambda (g) (%draw-graph g reading recordings axis tint name)) (reading-graphs reading))
            (when (eq? axis 'time)
                (map (lambda (p)
                       (let-values ([(long from to at) (apply values p)])
                         (haml (:span.activities-break-text ([title "Paused"] [style (format "--activities-share:~,4f;--activities-wide:~,4f" (* 1.0 from) (* 1.0 (- to from)))])
                                 (:span (activities/text:clock long))))))
                  (reading-pauses reading)))
            (:i.activities-cursor))
          (%draw-axis a reading axis))))

(define (%with-unit text unit) (if unit (list text (haml (:small " " unit))) text))

(define (%cell text unit) (haml (:td (when text (%with-unit text unit)))))

(define (%extra-cell when-left-out text unit) (haml (:td ([data-extra when-left-out]) (when text (%with-unit text unit)))))

(define (%draw-laps a reading lap)
  (let* ([laps (reading-laps reading)] [sport (activities/store:activity-sport a)] [power? (reading-judged-by-power? reading)] [split? (reading-split? reading)]
         [get (lambda (lap name) (positive (figure-in (lap-figures lap) name)))] [has? (lambda (name) (exists (lambda (lap) (get lap name)) laps))]
         [climb? (has? 'climb)] [heart? (has? 'average-heart-rate)] [cadence? (has? 'average-cadence)] [watts? (and (not power?) (has? 'average-power))]
         [distance? (has? 'distance)] [speed? (has? 'average-speed)] [share (%bar-share laps 0.5)]
         [text (lambda (v text-of) (and v (text-of v)))]
         [rate (lambda (v) (activities/text:rate-text sport v))] [unit (activities/text:rate-unit sport)] [metres? (activities/text:in-metres? sport)])
    (haml (:section.activities-laps ([contenteditable %not-text])
            (:h2 (%laps-name reading))
            (:table
              (:thead
                (:tr
                  (:th ([scope "col"]) (cond [(not split?) "Lap"] [(eq? (activities/text:units) 'imperial) "Mile"] [else "Kilometre"]))
                  (when distance? (:th ([scope "col"]) "Distance"))
                  (:th ([scope "col"]) "Time")
                  (when (or power? speed?) (:th.activities-judged ([scope "col"]) (:div (:span (if power? "Power" (activities/text:rate-name sport))))))
                  (when climb? (:th ([scope "col"] [data-extra "seldom"]) "Climb"))
                  (when heart? (:th ([scope "col"]) "Heart"))
                  (when cadence? (:th ([scope "col"] [data-extra "often"]) (if (eq? 'strokes (%cadence-kind sport)) "Strokes" "Cadence")))
                  (when watts? (:th ([scope "col"] [data-extra "often"]) "Power"))
                  (when power? (:th ([scope "col"]) (activities/text:rate-name sport)))))
              (:tbody
                (map
                  (lambda (l i)
                    (haml (:tr ([data-lap i] [aria-current (and (eqv? i lap) "true")] [data-tuna-at (%mark (format "lap:~a" i))]
                                [style (format "--activities-number:~a" i)])
                            (%cell (number->string (+ i 1)) #f)
                            (when distance?
                                (%cell (text (get l 'distance) (if metres? activities/text:count activities/text:length-text)) (if metres? "m" (activities/text:length-unit))))
                            (%cell (activities/text:clock (or (get l 'moving-time) (get l 'elapsed-time) 0)) #f)
                            (when (or power? speed?)
                              (:td.activities-judged ([style (format "--activities-share:~,3f" (* 1.0 (max 0.03 (share l))))])
                                (:div
                                  (:span (if power?
                                             (list (or (text (get l 'average-power) activities/text:count) "–") (haml (:small " W")))
                                             (list (or (text (get l 'average-speed) rate) "–") (haml (:small " " unit)))))
                                  (:i))))
                            (when climb? (%extra-cell "seldom" (text (get l 'climb) activities/text:height-text) (activities/text:height-unit)))
                            (when heart? (%cell (text (get l 'average-heart-rate) activities/text:count) #f))
                            (when cadence? (%extra-cell "often" (text (get l 'average-cadence) (lambda (v) (activities/text:cadence-text sport v))) #f))
                            (when watts? (%extra-cell "often" (text (get l 'average-power) activities/text:count) "W"))
                            (when power? (%cell (text (get l 'average-speed) rate) unit)))))
                  laps (iota (length laps)))))))))

(define (%size-text n)
  (cond [(< n 1000) (format "~a bytes" n)] [(< n 1000000) (format "~a kB" (exact (round (/ n 1000))))] [else (format "~,1f MB" (/ n 1000000.0))]))

(define (%held-text reading)
  (let ([step (reading-step reading)] [names (%series-words (reading-series reading))])
    (format "~a ~a~a: ~a" (activities/text:count (reading-count reading)) (if (= 1 (reading-count reading)) "sample" "samples")
      (cond [(not step) ""] [(<= step 1.5) ", one a second"] [else (format ", one every ~a s" (exact (round step)))])
      (if (null? names) "times alone" (fold-left (lambda (all name) (string-append all ", " name)) (car names) (cdr names))))))

(define (%spaced name) (list->string (map (lambda (c) (if (char=? c #\-) #\space c)) (string->list name))))

(define (%virtual? a) (eq? 'virtual-cycling (activities/store:activity-sport a)))

(define (%position-text a reading)
  (let ([share (reading-positions reading)])
    (cond
      [(= share 0) "none"]
      [(%virtual? a) "on a virtual course, so the map draws no ground"]
      [(>= share 99/100) "throughout"]
      [else (format "for ~a% of the samples" (exact (round (* 100 share))))])))

(define (%line name . content) (haml (:div (:dt name) (:dd content))))

;; What holds of the activity as a whole, as its page shows it.
(define (%draw-facts a reading)
  (list
    (%line "Position" (%position-text a reading))
    (if (activities/store:figure a 'climb)
        (%line "Climb" (if (reading-climb-computed? reading) "worked out from the elevation, since the file tells none" "as the file tells it"))
        '())
    (%line "Zone" (if (activities/store:activity-zone a) "from the file" "not in the file, so this computer’s"))))

(define (%button part title key . label)
  (haml (:button.activities-button ([type "button"] [tabindex "-1"] [title (string-append title "  " key)] [data-tuna-at (%mark part)])
          label " " (:kbd key))))

(define (%draw-source a reading)
  (let ([format-name (activities/store:activity-format a)] [size (reading-size reading)])
    (haml (:section.activities-source ([contenteditable %not-text])
            (:h2 "Source")
            (:dl
              (%line "File" (haml (:span.activities-file ([title (activities/store:activity-file a)]) (string-append (%short-hash a 12) "….") format-name))
                " " (string-upcase format-name) ", " (if size (string-append (%size-text size) ", kept as it came") "whose kept copy is gone"))
              (%line "Written by" (or (activities/store:activity-device a) "not told by the file"))
              (if (> (reading-count reading) 0) (%line "Holds" (%held-text reading)) (%line "Holds" "no samples"))
              (%draw-facts a reading))
            (:p.activities-buttons-row (%button "join" "Join a workout to this one" "j" "Join a workout…"))))))

(define (%short-hash a n) (substring (activities/store:activity-hash a) 0 n))

(define (%recording-figures a r)
  (let* ([sport (activities/store:activity-sport a)] [figure (lambda (name) (positive (activities/store:recording-figure r name)))]
         [with (lambda (name text) (let ([v (figure name)]) (if v (text v) #f)))])
    (filter values
      (list
        (with 'distance (lambda (d) (if (activities/text:in-metres? sport)
                                        (string-append (activities/text:count d) " m")
                                        (activities/text:distance d))))
        (with 'moving-time (lambda (v) (string-append (activities/text:clock v) " moving")))
        (with 'average-heart-rate (lambda (v) (string-append (activities/text:count v) " bpm")))
        (with 'average-power (lambda (v) (string-append (activities/text:count v) " W")))
        (with 'climb (lambda (v) (string-append (activities/text:height-text v) " " (activities/text:height-unit) " climbed")))))))

(define (%dotted texts)
  (if (null? texts)
      ""
      (fold-left (lambda (all one) (string-append all " · " one)) (car texts) (cdr texts))))

(define (%draw-recording a r recordings)
  (let ([id (activities/store:recording-id r)] [main? (activities/store:recording-main? r)]
        [series (activities/store:recording-series r)] [lent (%lent-words r)] [start (activities/store:recording-local-start r)]
        [elapsed (or (activities/store:recording-figure r 'elapsed-time) 0)])
    (haml (:li ([data-main (and main? "true")])
            (:p.activities-recording-head (:b (recording-label r recordings)) (when main? (haml (:span.activities-main-tag "Main"))))
            (:p (:span.activities-file (activities/store:recording-file r)) ", " (string-upcase (activities/store:recording-format r)))
            (:p (format "~a, ~a long" (activities/text:date-and-time start) (activities/text:clock elapsed)))
            (let ([figures (%recording-figures a r)]) (when (pair? figures) (haml (:p (%dotted figures)))))
            (:p (if (null? series) "A summary, with no samples" (string-append "Holds " (%listed (%series-words series)))))
            (when (pair? lent) (haml (:p "Lends " (%listed lent))))
            (:p.activities-buttons-row
              (when (not main?) (%button (format "main:~a" id) "Judge the workout by this recording" "m" "Make main"))
              (%button (format "split:~a" id) "Make this recording a workout of its own" "u" "Split off"))))))

(define (%draw-recordings a reading recordings preferred)
  (haml (:section.activities-recordings ([contenteditable %not-text])
          (:h2 "Recordings")
          (:ol (map (lambda (r) (%draw-recording a r recordings)) recordings))
          (when (pair? preferred) (haml (:p.activities-preferred "Preferred sources: " (%listed preferred) ".")))
          (:p.activities-buttons-row
            (%button "join" "Join a workout to this one" "j" "Join a workout…")
            (%button "sources" "Choose which source is preferred" "S" "Order sources…"))
          (:dl (%draw-facts a reading)))))

;; What a recording's source says of it, such as a service's own figures.
(define (%draw-given recordings)
  (let ([said (filter (lambda (r)
                        (let ([given (activities/store:recording-given r)])
                          (and given (or (cdr (assq 'description given)) (pair? (cdr (assq 'figures given)))))))
                recordings)])
    (map (lambda (r)
           (let* ([given (activities/store:recording-given r)] [description (cdr (assq 'description given))]
                  [figures (cdr (assq 'figures given))])
             (haml (:section.activities-given ([contenteditable %not-text])
                     (:h2 "From " (cdr (assq 'giver given))
                       (when (pair? (cdr said)) (haml (:small " · " (recording-label r recordings)))))
                     (when description (haml (:p.activities-given-text description)))
                     (when (pair? figures) (haml (:dl (map (lambda (f) (%line (car f) (cdr f))) figures))))))))
      said)))

(define (%draw-notes node view)
  (let* ([p (%page-of 'activities/page (views:buffer view))] [writing? (%page-writing? p)])
    (haml (:section.activities-notes ([data-writing (and writing? "true")])
            (:h2 ([contenteditable %not-text]) "Notes")
            (cond
              [writing?
               (list
                 (haml (:div.activities-note-text (views:draw-children view node)))
                 (haml (:p.activities-note-keys ([contenteditable %not-text]) (ui:key "C-c C-c" "Keep" "Keep the notes  C-c C-c") (ui:key "C-c C-k" "Cancel" "Put back the notes from before  C-c C-k"))))]
              [(activities/store:activity-notes (%page-activity p))
               (haml (:div.activities-note-text ([data-tuna-at (%mark "notes")] [title "Edit the notes  N"]) (views:draw-children view node)))]
              [else (haml (:p.activities-none ([contenteditable %not-text]) (:button ([type "button"] [tabindex "-1"] [data-tuna-at (%mark "notes")]) (:kbd "N") " writes a note.")))])))))

(ui:define-action closer (title "Closer") (icon 'add "+") (command map:zoom-in))
(ui:define-action farther (title "Farther") (icon 'remove "−") (command map:zoom-out))
(ui:define-action whole-track (title "The whole track") (icon 'screen-full "□") (command map:fit))

(define map-actions (list closer farther whole-track))

(define (%draw-body node view)
  (let* ([b (views:buffer view)] [p (%page-of 'activities/page b)] [a (%page-activity p)] [reading (%page-reading p)] [axis (%page-axis p)] [m (%page-map p)]
         [recordings (%page-recordings p)] [one? (null? (cdr recordings))]
         [name (string-append "activity-" (number->string (views:id view)))] [laps (reading-laps reading)])
    (let-values ([(first rest) (%chosen-figures a reading)] [(notes place) (%parts b)])
      (let ([about (list (if (pair? laps) (%draw-laps a reading (%page-lap p)) '())
                         (%draw-given recordings)
                         (views:draw-children view notes)
                         (if one? (%draw-source a reading) (%draw-recordings a reading recordings (%page-preferred p))))])
        (haml (:tuna-activity ([id name] ["src" (%page-source p)] ["axis" (symbol->string axis)] ["lap" (%page-lap p)] ["at" (%page-at p)]
                               ["tint" (let ([tint (%page-tint p)]) (and tint (symbol->string tint)))] ["map" (and m (map:element-id m view))])
                (:article.activities-page ([data-sport (symbol->string (activities/store:activity-sport a))] [data-mapped (and m "true")]
                                           [data-powered (and (reading-judged-by-power? reading) "true")])
                  (:div.activities-main
                    (%draw-head a recordings)
                    (:dl.activities-figures ([contenteditable %not-text]) (map %draw-figure first))
                    (when (pair? rest) (haml (:dl.activities-facts ([contenteditable %not-text]) (map %draw-figure rest))))
                    (when (pair? (reading-graphs reading)) (%draw-graphs a reading recordings axis (%page-tint p) name))
                    (when m about))
                  (if m
                      (haml (:div.activities-map ([contenteditable %not-text]) (views:draw-children view place) (:div.activities-map-controls (ui:draw-actions view map-actions))))
                      (haml (:div.activities-side about))))))))))

(define (%draw-root node view) (views:draw-children view node))

(define (%refuse node edit) #f)

(define (%notes-edit? node edit) #t)

(buffers:define-kind %root (content nodes) (consent %refuse) (draw %draw-root))
(buffers:define-kind %body (content nodes) (whole) (consent %refuse) (draw %draw-body))
(buffers:define-kind %place (content nodes) (consent %refuse))
(buffers:define-kind %notes-place (content nodes) (consent %refuse))
(buffers:define-kind %notes (isolating) (consent %notes-edit?) (draw %draw-notes))

;; The parts are in the order they are drawn in, which views takes the text
;; for.
(define (%parts b)
  (let* ([doc (buffers:document b)] [notes (document:token doc 2)]) (values notes (document:token doc (document:node-end notes)))))

(define (%notes-range b)
  (let-values ([(notes place) (%parts b)])
    (let ([field (document:token (buffers:document b) (+ (document:node-start notes) 1))])
      (cons (+ (document:node-start field) 1) (- (document:node-end field) 2)))))

(define (%notes-text b) (let ([range (%notes-range b)]) (buffers:text-between (buffers:document b) (car range) (cdr range))))

(define (%write-notes! b text)
  (let ([range (%notes-range b)])
    (unless (string=? text (%notes-text b))
      (buffers:with-silent-edits b
        (buffers:splice! b (car range) (cdr range) (document:from-utf8 (string->utf8 text)))))))

(define (%drop-source! p) (when (%page-source p) (web:withdraw! (%page-source p)) (%page-source-set! p #f)))

(define (%use-reading! b p reading tracks units-changes)
  (%drop-source! p)
  (%page-reading-set! p reading)
  (%page-units-changes-set! p units-changes)
  (when (reading-data reading) (%page-source-set! p (web:publish! (reading-data reading) "application/json" #f)))
  (unless (exists (lambda (g) (eq? (%page-tint p) (graph-series g))) (reading-graphs reading)) (%page-tint-set! p #f))
  (when (and (%page-lap p) (>= (%page-lap p) (length (reading-laps reading)))) (%page-lap-set! p #f))
  (when (and (%page-at p) (>= (%page-at p) (reading-drawn reading))) (%page-at-set! p #f))
  (unless (%by-distance? reading) (%page-axis-set! p 'time))
  (let ([m (%page-map p)])
    (cond
      [(pair? tracks)
       (let ([m (or m (map:make b))])
         (map:set-tracks! m tracks)
         (map:refit! m)
         (map:set-points! m (reading-marks reading))
         (buffers:with-buffer b (options:set-local! map:units (activities/text:units)))
         (map:set-ground! m (and (not (%virtual? (%page-activity p))) 'streets))
         (unless (%page-map p)
           (%page-map-set! p m)
           (%place-map! b (list (map:atom m)))))]
      [m
       (%page-map-set! p #f)
       (%place-map! b '())])))

(define (%place-map! b atoms)
  (let-values ([(notes place) (%parts b)])
    (buffers:splice! b (+ (document:node-start place) 1) (- (document:node-end place) 1) (apply document:from-datum atoms))))

(define (%by-distance? reading) (and (pair? (reading-graphs reading)) (cdr (assq 'distance (graph-paths (car (reading-graphs reading)))))))

(define (%read-activity a)
  (let ([series (activities/store:samples a)] [laps (activities/store:laps a)] [units-changes %units-changes])
    (activities/on-thread:call
      (lambda ()
        (let ([reading (work-out a series laps)])
          (values reading (if (pair? (reading-track reading)) (list (map:track (reading-track reading))) '()) units-changes))))))

(define (%set-local-options)
  (options:set-local! views:cursor-visible #f views:hand-scroll-moves-point #f views:position-description #f
    ;; The buttons that end the writing stand under the notes.
    views:scroll-margin 4))

(define (%read-recordings a)
  (values (activities/store:recordings a) (activities/store:source-order)))

(define (open! a)
  "Returns the buffer that shows A, made if there is none, once its samples are read. Pauses, and what the user types meanwhile waits."
  (unless (activities/store:activity? a) (assertion-violation 'activities/page:open! "not an activity" a))
  (or (buffer (activities/store:activity-id a))
      (let-values ([(reading tracks units-changes recordings preferred)
                    (web:holding-input 'activities
                      (lambda ()
                        (let*-values ([(reading tracks units-changes) (%read-activity a)]
                                      [(recordings preferred) (%read-recordings a)])
                          (values reading tracks units-changes recordings preferred))))])
        (or (buffer (activities/store:activity-id a))
            (call-as-owner %self
              (lambda ()
                (let ([b (buffers:make (buffers:free-name (%buffer-name a))
                           (%root '() (%body '() (%notes-place '() (%notes '() (or (activities/store:activity-notes a) "") "\n")) (%place '()))))]
                      [p (make-%page a recordings preferred reading #f #f #f 'distance #f #f #f #f)])
                  (eq-hashtable-set! %pages b p)
                  (buffers:set-silent! b #t)
                  (modes:set-major-mode mode b)
                  (%use-reading! b p reading tracks units-changes)
                  (buffers:set-read-only! b #t)
                  ;; A change of units while the first reading was worked
                  ;; out found no page to follow it.
                  (unless (= units-changes %units-changes) (%follow-soon!))
                  b)))))))

(define (%follow! b)
  (let* ([p (eq-hashtable-ref %pages b #f)] [before (%page-activity p)] [a (activities/store:activity (activities/store:activity-id before))])
    (cond
      [(not (buffers:live? b)) (void)]
      [(not a) (buffers:kill! b)]
      [else
       (let ([same? (and (eqv? (%page-units-changes p) %units-changes) (%same-figures? before a))])
         (let*-values ([(recordings preferred) (%read-recordings a)]
                       [(reading tracks units-changes) (if same? (values #f #f #f) (%read-activity a))])
           (when (buffers:live? b)
             (%page-activity-set! p a)
             (%page-recordings-set! p recordings)
             (%page-preferred-set! p preferred)
             (when reading (%use-reading! b p reading tracks units-changes))
             (unless (%page-writing? p) (%write-notes! b (or (activities/store:activity-notes a) "")))
             (unless (string=? (%buffer-name before) (%buffer-name a)) (buffers:rename! b (buffers:free-name (%buffer-name a)))))))])))

(define (refresh! b)
  "Reads the activity of B again and draws its page anew. Pauses."
  (%page-units-changes-set! (%page-of 'activities/page:refresh! b) #f)
  (%follow! b))

(define (%same-figures? a b)
  (and (eq? (activities/store:activity-sport a) (activities/store:activity-sport b))
       (string=? (activities/store:activity-samples-key a) (activities/store:activity-samples-key b))
       (for-all (lambda (name) (eqv? (activities/store:figure a name) (activities/store:figure b name))) (map car (tables:entries activities/store:figure-kinds)))))

(define %follower #f)
(define %again? #f)

;; An import changes the activities many times a second, and a page
;; follows the last change.
(define (%follow-soon!)
  (set! %again? #t)
  (unless (or (null? (%all)) (and %follower (not (eq? (task-state %follower) 'done))))
    (set! %follower
      (spawn-task
        (lambda (restore)
          (let loop ()
            (when %again?
              (set! %again? #f)
              (for-each (lambda (b) (when (page? b) (%follow! b))) (%all))
              (loop))))))))

(define (%units-changed)
  (set! %units-changes (+ %units-changes 1))
  (%follow-soon!))

(define (%killed b)
  (let ([p (eq-hashtable-ref %pages b #f)])
    (when p
      (%drop-source! p)
      (eq-hashtable-delete! %pages b))))

(define (axis b) (%page-axis (%page-of 'activities/page:axis b)))

(define (by-distance? b) "Returns whether the graphs of B can run over distance." (and (%by-distance? (%page-reading (%page-of 'activities/page:by-distance? b))) #t))

(define (set-axis! b axis)
  (unless (memq axis '(distance time)) (assertion-violation 'activities/page:set-axis! "neither distance nor time" axis))
  (let ([p (%page-of 'activities/page:set-axis! b)])
    (when (or (eq? axis 'time) (by-distance? b)) (%page-axis-set! p axis))))

(define (graphs b)
  "Returns the series B has graphs of, each a pair of its symbol and its name."
  (map (lambda (g) (cons (graph-series g) (graph-name g))) (reading-graphs (%page-reading (%page-of 'activities/page:graphs b)))))

(define (mapped? b) (and (%page-map (%page-of 'activities/page:mapped? b)) #t))

(define (tint b) "Returns the series that colours the track of B, or #f." (%page-tint (%page-of 'activities/page:tint b)))

(define (set-tint! b series)
  (let ([p (%page-of 'activities/page:set-tint! b)])
    (unless (or (not series) (assq series (graphs b))) (assertion-violation 'activities/page:set-tint! "not a series of the page's" series))
    (%page-tint-set! p series)))

(define (lap b) "Returns the number of the lap chosen in B, from 0, or #f." (%page-lap (%page-of 'activities/page:lap b)))

(define (lap-count b) (length (reading-laps (%page-reading (%page-of 'activities/page:lap-count b)))))

(define (choose-lap! b n)
  (unless (or (not n) (and (fixnum? n) (< -1 n (lap-count b)))) (assertion-violation 'activities/page:choose-lap! "not a lap of the page's" n))
  (%page-lap-set! (%page-of 'activities/page:choose-lap! b) n))

(define (move-cursor! b share)
  "Moves the cursor of B's graphs by SHARE of the whole, from its start or its end when there is none."
  (let* ([p (%page-of 'activities/page:move-cursor! b)] [last (- (reading-drawn (%page-reading p)) 1)])
    (when (>= last 0)
      (%page-at-set! p
        (max 0 (min last (+ (or (%page-at p) (if (> share 0) 0 last)) (let ([step (exact (round (* share last)))]) (if (= step 0) (if (> share 0) 1 -1) step)))))))))

(define (clear-choices! b)
  "Takes away the cursor and the chosen lap of B."
  (let ([p (%page-of 'activities/page:clear-choices! b)])
    (%page-at-set! p #f)
    (%page-lap-set! p #f)))

(define (look-alike! b other)
  "Gives B the axis of OTHER's graphs and the colour of its track, for one shown in its place."
  (let ([p (%page-of 'activities/page:look-alike! b)] [its (%page-of 'activities/page:look-alike! other)])
    (set-axis! b (%page-axis its))
    (when (assq (%page-tint its) (graphs b)) (%page-tint-set! p (%page-tint its)))))

(define (writing? b) (and (page? b) (%page-writing? (eq-hashtable-ref %pages b #f))))

(modes:define-minor-mode writes-notes? "Whether the notes of an activity take text."
  (state () (let ([b (buffers:current)]) (and b (writing? b))))
  (depth -10)
  (keymap notes-keymap))

(define (start-notes! b view)
  "Has the notes of B take text, with point at their end in VIEW."
  (let ([p (%page-of 'activities/page:start-notes! b)])
    (%page-writing?-set! p #t)
    (buffers:set-read-only! b #f)
    (buffers:set-silent! b #f)
    (buffers:with-buffer b (options:set-local! views:cursor-visible #t))
    (views:set-point! view (cdr (%notes-range b)))))

(define (%end-notes! b)
  (%page-writing?-set! (%page-of 'activities/page:end-notes! b) #f)
  (buffers:set-silent! b #t)
  (buffers:set-modified! b #f)
  (buffers:set-read-only! b #t)
  (buffers:with-buffer b (options:set-local! views:cursor-visible #f)))

(define (%trimmed text)
  (let ([n (string-length text)])
    (let loop ([end n])
      (cond [(= end 0) #f] [(char-whitespace? (string-ref text (- end 1))) (loop (- end 1))] [else (substring text 0 end)]))))

(define (keep-notes! b)
  "Keeps the notes as written in B. Pauses, and what the user types meanwhile waits."
  (let* ([p (%page-of 'activities/page:keep-notes! b)] [text (%trimmed (%notes-text b))] [a (%page-activity p)]
         [kept (web:holding-input 'activities
                 (lambda () (activities/store:set-notes! a text) (activities/store:activity (activities/store:activity-id a))))])
    (when (buffers:live? b)
      (when kept (%page-activity-set! p kept))
      (%end-notes! b)
      (%write-notes! b (or text "")))))

(define (cancel-notes! b)
  "Puts back the notes from before writing in B."
  (%end-notes! b)
  (%write-notes! b (or (activities/store:activity-notes (activity b)) "")))

(hooks:add! mode-hook %set-local-options)
(tables:set! web:stylesheets 'activities-page "page.css")
(tables:set! web:scripts 'activities-page "page.js")
(hooks:add! activities/store:changed (lambda (ids) (%follow-soon!)))
(hooks:add! activities/text:units-changed %units-changed)
(hooks:add! buffers:killed %killed)
(for-each (lambda (key command) (keys:bind! keymap key command)) '("+" "=" "-" "0") (list map:zoom-in map:zoom-in map:zoom-out map:fit))

(for-each (lambda (command) (tables:set! commands:command-modes command (list mode)))
  (list map:fit map:zoom-in map:zoom-out))
