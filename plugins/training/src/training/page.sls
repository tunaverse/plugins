#!tuna
(plugin (training page))
(import (training screen) (activities text) (buffers) (document) (views) (modes) (tables) (hooks) (ui) (saved) (web) (haml) (json))

(define %name "*Training*")

(tables:define-table keymap "Keys on the page of training.")
(tables:define-table week-keymap "Clicks on a week of training.")
(tables:define-table workout-keymap "Clicks on a workout on the page of training.")
(tables:define-table click-keymap "Clicks on the buttons of the page of training, whose part names what was clicked.")
(hooks:define-hook mode-hook "Called in the page of training as its mode is set.")

(modes:define-major-mode mode (parent modes:special) (lighter "Training") (keymap keymap) (hook mode-hook) (plugin-only #t))

(saved:define-saved chosen-range #f (lambda (v) (or (not v) (and (assq v training/screen:ranges) #t))))

(define %first-weeks 26)
(define %weeks-step 52)

(define-record-type %page
  (sealed #t)
  (fields (mutable screen) (mutable open) (mutable limit) (mutable asking?) (mutable effort) (mutable at)
          (mutable data) (mutable source) (mutable version)))

(define %pages (make-weak-eq-hashtable))

(define (page? v) "Returns whether V is the buffer of the page of training." (and (buffers:buffer? v) (eq-hashtable-contains? %pages v)))

(define (%page-of who b) (or (eq-hashtable-ref %pages b #f) (assertion-violation who "not the page of training" b)))

(define (buffer) "Returns the buffer *Training*, or #f." (find page? (buffers:all)))

(define (range)
  "Returns the chart's range: the one last chosen, else the one the page opens on."
  (or (chosen-range) (training/screen:opening-range)))

(define (set-range! b range)
  (saved:set! chosen-range range)
  (%page-at-set! (%page-of 'training/page:set-range! b) #f)
  (redraw!))

;; ---- drawing

(define %not-text "false")

(define (%mark part) (views:keymap-mark click-keymap part))

(define (%percent share) (format "~a%" (/ (exact (round (* 10000 share))) 100.0)))

(define (%with-key title key) (string-append title "  " key))

(define (%button class part title . content)
  (haml (:button ([class class] [type "button"] [tabindex "-1"] [title title] [data-tuna-at (%mark part)]) content)))

(define (%sport-mark sport) (symbol->string sport))

(define (%draw-head s)
  (haml (:header.training-head
          (:h1 "Training")
          (cond
            [(training/screen:screen-empty? s) (haml (:p "Nothing imported yet."))]
            [(training/screen:screen-stale? s)
             (haml (:p "No workouts since " (training/screen:screen-newest-text s) ". "
                     (%button "training-link" "import" (%with-key "Import workouts" "I") "Import newer ones")))]
            [else (haml (:p (training/screen:screen-today-text s)))]))))

(define (%draw-pending s)
  (let ([n (training/screen:screen-pending s)])
    (if (> n 0)
        (haml (:p.training-pending ([role "status"])
                (format "Reading ~a ~a; loads and fitness are not complete yet." (activities/text:count n) (if (= n 1) "workout" "workouts"))))
        '())))

(define (%draw-empty)
  (haml (:section.training-empty
          (:p "Workouts are read from the files of a watch or a bike computer, or of a service that exports them.")
          (:p (%button "training-choice-button" "import" (%with-key "Import a folder of files" "I") "Import a folder " (haml (:kbd "I")))
              " "
              (%button "training-choice-button" "import-file" (%with-key "Import a file" "i") "Import a file " (haml (:kbd "i")))))))

(define (%draw-figures s)
  (haml (:dl.training-figures
          (map (lambda (figure)
                 (let-values ([(name value unit note) (apply values figure)])
                   (haml (:div (:dt name)
                           (:dd.training-figure value (when unit (:small unit)))
                           (:dd.training-note note)))))
            (training/screen:screen-figures s)))))

(define (%draw-grid levels)
  (haml (:path.training-grid ([d (apply string-append (map (lambda (l) (format "M0 ~aH1000" (exact (round (* 400 (car l)))))) levels))]))))

(define (%draw-levels levels)
  (haml (:div.training-levels
          (map (lambda (l) (haml (:span ([style (string-append "--training-at:" (%percent (car l)))]) (cdr l)))) levels))))

(define (%draw-value name text)
  (haml (:p.training-value (:b.training-resting text) (:b.training-pointed ([data-value name])))))

(define (%fitness-svg c)
  (haml (:svg ([viewBox "0 0 1000 400"] [preserveAspectRatio "none"] [aria-hidden "true"])
          (%draw-grid (training/screen:chart-fitness-levels c))
          (:path.training-fitness-area ([d (cdr (training/screen:chart-fitness c))]))
          (:path.training-fatigue-line ([d (training/screen:chart-fatigue c)]))
          (:path.training-fitness-line ([d (car (training/screen:chart-fitness c))])))))

(define (%form-svg c)
  (haml (:svg ([viewBox "0 0 1000 400"] [preserveAspectRatio "none"] [aria-hidden "true"])
          (%draw-grid (training/screen:chart-form-levels c))
          (:path.training-form-area ([d (cdr (training/screen:chart-form c))]))
          (:path.training-form-line ([d (car (training/screen:chart-form c))]))
          (:path.training-zero ([d (format "M0 ~aH1000" (training/screen:chart-form-zero c))])))))

(define (%load-svg c)
  (haml (:svg ([viewBox "0 0 1000 400"] [preserveAspectRatio "none"] [aria-hidden "true"])
          (%draw-grid (training/screen:chart-load-levels c))
          (map (lambda (entry) (haml (:path.training-load ([data-sport (%sport-mark (car entry))] [d (cdr entry)]))))
            (training/screen:chart-load c)))))

(define (%draw-panel class margin svg levels)
  (haml (:div.training-graph ([class class])
          (:div.training-margin margin)
          (:div.training-plot svg (:i.training-cursor))
          (%draw-levels levels))))

(define (%draw-chart s)
  (let ([c (training/screen:screen-chart s)] [range (training/screen:screen-range s)])
    (haml (:section.training-chart
            (:div.training-bar-head
              (:h2 "Fitness and load")
              (:div.training-choice ([role "group"] [aria-label "Range"])
                (map (lambda (r)
                       (let-values ([(key name days) (apply values r)])
                         (haml (:button ([type "button"] [tabindex "-1"] [aria-pressed (if (eq? key range) "true" "false")]
                                         [title (%with-key (string-append "Show " (string-downcase name)) "r, R")]
                                         [data-tuna-at (%mark (format "range:~a" key))])
                                 name))))
                  training/screen:ranges)))
            (:div.training-graphs
              (%draw-panel "training-fitness"
                (list (haml (:h2.training-fitness-name "Fitness"))
                      (%draw-value "fit" (training/screen:chart-fitness-now c))
                      (haml (:h2.training-fatigue-name "Fatigue"))
                      (%draw-value "fat" (training/screen:chart-fatigue-now c)))
                (%fitness-svg c)
                (training/screen:chart-fitness-levels c))
              (%draw-panel "training-form"
                (list (haml (:h2.training-form-name "Form")) (%draw-value "frm" (training/screen:chart-form-now c)))
                (%form-svg c)
                (training/screen:chart-form-levels c))
              (%draw-panel "training-loads"
                (list (haml (:h2 "Load"))
                      (%draw-value "load" (training/screen:chart-load-now c))
                      (haml (:p.training-note (if (training/screen:chart-weekly-load? c) "each week" "each day"))))
                (%load-svg c)
                (training/screen:chart-load-levels c))
              (:div.training-axis
                (:div.training-margin)
                (:div.training-plot
                  (map (lambda (tick)
                         (let-values ([(x text year? crowded?) (apply values tick)])
                           (haml (:span ([class (cond [crowded? "training-narrow"] [year? "training-year"] [else #f])]
                                         [style (string-append "--training-at:" (%percent x))])
                                   text))))
                    (training/screen:chart-months c))
                  (:b.training-place))
                (:div)))))))

(define (%draw-choice part title content . current?)
  (haml (:button ([class "training-choice-button"] [type "button"] [tabindex "-1"] [title title]
                  [aria-pressed (and (pair? current?) (if (car current?) "true" "false"))] [data-tuna-at (%mark part)])
          content)))

(define (%draw-efforts id given)
  (haml (:span.training-effort ([role "group"] [aria-label "Effort"])
          (map (lambda (n)
                 (%draw-choice (format "effort:~a:~a" id n)
                   (%with-key (format "Effort ~a" n) (if (= n 10) "0" (number->string n)))
                   (number->string n) (eqv? n given)))
            '(1 2 3 4 5 6 7 8 9 10))
          (when given (%draw-choice (format "effort:~a:0" id) (%with-key "Take the effort back" "DEL") "None"))
          (:span.training-muted "1 very easy, 10 all out"))))

(define (%load-cell load without)
  (haml (:td
          (cond
            [(equal? load "none") (haml (:span.training-muted "none"))]
            [else load])
          (when without
            (:span.training-muted ([title (format "~a without a load" without)]) "*")))))

(define (%cells row first)
  (list first
        (let ([time (cdr (assq 'time row))]) (haml (:td (if time time (haml (:span.training-muted "rest"))))))
        (haml (:td (cdr (assq 'distance row))))
        (haml (:td.training-narrow (cdr (assq 'climb row))))
        (%load-cell (cdr (assq 'load row)) (cdr (assq 'without row)))))

(define (%row node) (document:node-attribute node 'row))

(define (%value row name) (cdr (assq name row)))

(define (%draw-week node view)
  (let* ([row (%row node)] [open? (%value row 'open)] [now? (%value row 'now)])
    (views:draw-element view node "tr"
      (list (cons "class" (string-append "training-week" (if now? " training-now" "") (if open? " training-open" "")))
            (cons "title" (%with-key (if open? "Close the week" "Open the week") "RET")))
      (lambda ()
        (append
          (%cells row
            (haml (:td (:span.training-muted (if open? "▾ " "▸ ")) (%value row 'label)
                    (:span.training-muted.training-narrow (%value row 'span)))))
          (list (haml (:td.training-bar
                        (:div
                          (map (lambda (part)
                                 (let-values ([(sport share title) (apply values part)])
                                   (haml (:i ([data-sport (%sport-mark sport)] [title title]
                                              [style (string-append "--training-share:" (%percent share))])))))
                            (%value row 'bar))
                          (let ([usual (%value row 'usual)])
                            (when usual
                              (:u ([title "Mean of the four weeks before"] [style (string-append "--training-share:" (%percent usual))])))))))))))))

(define (%draw-note-row view node text)
  (views:draw-element view node "tr" '(("class" . "training-said"))
    (lambda () (list (haml (:td ([colspan "6"]) text))))))

(define (%draw-usual node view) (%draw-note-row view node (%value (%row node) 'text)))

(define (%draw-gap node view) (%draw-note-row view node (%value (%row node) 'text)))

(define (%draw-sport node view)
  (let ([row (%row node)])
    (views:draw-element view node "tr" '(("class" . "training-sport-row"))
      (lambda ()
        (append
          (%cells row
            (haml (:td (:span.training-sport ([data-sport (%sport-mark (%value row 'sport))]) (%value row 'name))
                    " " (:span.training-muted (format "×~a" (%value row 'count))))))
          (list (haml (:td))))))))

(define (%draw-workout node view)
  (let* ([row (%row node)] [id (%value row 'id)] [how (%value row 'how)] [replaced? (%value row 'replaced)]
         [asking? (eqv? id (%page-effort (%page-of 'training/page (views:buffer view))))])
    (views:draw-element view node "tr"
      (list (cons "class" (string-append "training-workout" (if replaced? " training-replaced" "") (if (or asking? (not how)) " training-asks" "") (if asking? " training-asking" "")))
            (cons "title" (%with-key "Open the workout" "RET")))
      (lambda ()
        (list
          (haml (:td (:span.training-day (%value row 'date)) (:span.training-name (%value row 'name))))
          (haml (:td (%value row 'time)))
          (haml (:td (%value row 'distance)))
          (haml (:td.training-narrow (%value row 'climb)))
          (haml (:td (if (equal? (%value row 'load) "–") (haml (:span.training-muted "–")) (%value row 'load))))
          (haml (:td.training-how
                  (cond
                    [asking? (%draw-efforts id (%value row 'effort))]
                    [how how]
                    [else (%draw-choice (format "ask:~a" id) (%with-key "Give an effort" "e")
                            (list "Give " (haml (:span.training-narrow "an ")) "effort"))]))))))))

(define (%draw-ask node view)
  (let ([row (%row node)])
    (views:draw-element view node "tr" (list (cons "class" "training-ask"))
      (lambda ()
        (list (haml (:td (%value row 'date) " " (:span.training-name (%value row 'name)) (:br)
                      (%draw-efforts (%value row 'id) (%value row 'effort)))))))))

(define (%draw-weeks view weeks)
  (haml (:table.training-table.training-weeks-table
          (:thead
            (:tr (:th ([scope "col"]) "Week") (:th ([scope "col"]) "Time") (:th ([scope "col"]) (activities/text:length-unit))
                 (:th.training-narrow ([scope "col"]) (format "Climb, ~a" (activities/text:height-unit))) (:th ([scope "col"]) "Load")
                 (:th ([scope "col"] [aria-label "Load by sport"]))))
          (:tbody (views:draw-children view weeks)))))

(define (%draw-thresholds s)
  (haml (:section.training-thresholds
          (:div.training-bar-head
            (:h2 "Thresholds")
            (%draw-choice "threshold" (%with-key "Set a threshold" "t") (list "Set a threshold " (haml (:kbd "t")))))
          (:p.training-muted "The hardest you can hold for about an hour. Loads are measured against them: an hour at threshold is 100.")
          (map (lambda (suggestion i)
                 (haml (:div.training-suggestion
                         (:span (car suggestion))
                         (%draw-choice (format "use:~a" i) (%with-key "Set what is suggested" "u") (list "Set it… " (haml (:kbd "u")))))))
            (training/screen:screen-suggestions s) (iota (length (training/screen:screen-suggestions s))))
          (if (null? (training/screen:screen-thresholds s))
              (haml (:p "No thresholds yet: set one, or import workouts Tuna can estimate one from."))
              (haml (:table.training-table.training-limits
                      (:tbody
                        (map (lambda (group)
                               (list
                                 (haml (:tr.training-group (:th ([colspan "3"] [scope "colgroup"]) (car group))))
                                 (map (lambda (row)
                                        (let-values ([(name number unit note) (apply values row)])
                                          (haml (:tr (:td name) (:td number " " (:span.training-muted unit)) (:td.training-muted note)))))
                                   (cdr group))))
                          (training/screen:screen-thresholds s)))))))))

(define (%draw-made view s asking? asks-node)
  (let ([made (training/screen:screen-made s)] [without (training/screen:screen-without s)])
    (if (null? made)
        '()
        (haml (:section.training-made
                (:h2 "What loads are made from")
                (:p.training-muted "The best each workout has, over the last year.")
                (:table.training-table (:tbody (map (lambda (entry) (haml (:tr (:td (car entry)) (:td (cdr entry))))) made)))
                (when (> without 0)
                  (:p.training-more
                    (%draw-choice "asking" (%with-key (if asking? "Hide the workouts without a load" "Give efforts to the workouts without a load") "E")
                      (list (if asking? "Hide " (format "Give efforts to the ~a without " without)) (haml (:kbd "E"))))))
                (when asking? (haml (:table.training-table (:tbody (views:draw-children view asks-node))))))))))

(define (%draw-body node view)
  (let* ([b (views:buffer view)] [p (%page-of 'training/page b)] [s (%page-screen p)]
         [children (%containers b)] [weeks (car children)] [asks (cdr children)])
    (haml (:tuna-training ([id (string-append "training-" (number->string (views:id view)))] ["src" (%page-source p)] ["at" (%page-at p)])
            (:div.training-page.activities-sports
              (cond
                [(not s) (haml (:div.training-main (:p "Working it out…")))]
                [else
                 (list
                   (haml (:div.training-main
                           (%draw-head s)
                           (%draw-pending s)
                           (if (training/screen:screen-empty? s)
                               (%draw-empty)
                               (list
                                 (%draw-figures s)
                                 (%draw-chart s)
                                 (haml (:section.training-weeks
                                         (:h2 "Weeks")
                                         (%draw-weeks view weeks)
                                         (when (training/screen:screen-footnote? s)
                                           (:p.training-muted "* Not counting workouts without a load."))
                                         (when (training/screen:screen-more? s)
                                           (:p.training-more
                                             (%draw-choice "more" (%with-key "Show earlier weeks" "a")
                                               (list "Show earlier weeks " (haml (:kbd "a"))))))))))))
                   (if (training/screen:screen-empty? s)
                       '()
                       (haml (:div.training-side
                               (%draw-thresholds s)
                               (%draw-made view s (%page-asking? p) asks)))))]))))))

(define (%draw-root node view) (views:draw-children view node))

(define (%refuse node edit) #f)

(buffers:define-kind %root (content nodes) (consent %refuse) (draw %draw-root))
(buffers:define-kind %body (content nodes) (whole) (consent %refuse) (draw %draw-body))
(buffers:define-kind %weeks (content nodes) (consent %refuse))
(buffers:define-kind %asks (content nodes) (consent %refuse))
(buffers:define-kind %week (content atom) (keymap week-keymap) (draw %draw-week))
(buffers:define-kind %usual (content atom) (draw %draw-usual))
(buffers:define-kind %gap (content atom) (draw %draw-gap))
(buffers:define-kind %sport (content atom) (draw %draw-sport))
(buffers:define-kind %workout (content atom) (keymap workout-keymap) (draw %draw-workout))
(buffers:define-kind %ask (content atom) (draw %draw-ask))

(define (%row-datum row)
  (let ([attributes (list (assq 'key (cdr row)) (cons 'row (cdr row)))])
    ((case (car row)
       [(week) %week] [(usual) %usual] [(gap) %gap] [(sport) %sport] [(workout) %workout] [(ask) %ask])
     attributes)))

;; ---- its text

(define (%root-node b) (document:token (buffers:document b) 0))

(define (%containers b)
  (let* ([doc (buffers:document b)] [body (document:token doc (+ (document:node-start (%root-node b)) 1))]
         [weeks (document:token doc (+ (document:node-start body) 1))])
    (cons weeks (document:token doc (document:node-end weeks)))))

(define (selectable-rows b)
  "Returns the rows of weeks and workouts on the page B that point can be on, in the order of its text, as pairs of a position and the row."
  (let ([found '()])
    (let ([containers (%containers b)])
      (for-each
        (lambda (node)
          (document:for-each-child node (document:node-start node) (document:node-end node)
            (lambda (child at)
              (when (document:node? child)
                (let ([row (%row child)])
                  (when (memq (car (%value row 'key)) '(week workout ask))
                    (set! found (cons (cons at row) found))))))))
        (list (car containers) (cdr containers))))
    (reverse found)))

(define (row-at view)
  "Returns the row point of VIEW is on, or #f."
  (let ([found (assv (views:point view) (selectable-rows (views:buffer view)))])
    (and found (cdr found))))

(define (%row-key row) (%value row 'key))

;; A row added or taken away above moves the rows after it, so point is
;; kept by the key of its row and not by its position. A row that went
;; leaves point on the one that took its place.
(define (%places b)
  (filter values
    (map (lambda (view)
           (let ([row (row-at view)]) (and row (cons view (%row-key row)))))
      (views:showing b))))

(define (%restore-places! b places)
  (unless (null? places)
    (let ([rows (selectable-rows b)])
      (for-each
        (lambda (place)
          (let* ([view (car place)] [point (views:point view)]
                 [same (find (lambda (row) (equal? (cdr place) (%row-key (cdr row)))) rows)]
                 [row (or same (find (lambda (row) (>= (car row) point)) rows) (and (pair? rows) (car (reverse rows))))])
            (when (and row (not (= (car row) point))) (views:set-point! view (car row)))))
        places))))

(define (%publish! p data)
  (unless (and (%page-source p) (equal? data (%page-data p)))
    (when (%page-source p) (web:withdraw! (%page-source p)))
    (%page-data-set! p data)
    (%page-source-set! p (and data (web:publish! (json->bytevector data) "application/json" #f)))))

(define (%points chart) (vector-length (cdr (assoc "fit" (training/screen:chart-data chart)))))

(define (%update! b p)
  (let ([s (training/screen:compute (range) (%page-open p) (%page-limit p) (%page-asking? p))])
    (when (buffers:live? b)
      (let ([chart (training/screen:screen-chart s)] [places (%places b)])
        (%page-screen-set! p s)
        (%publish! p (and chart (training/screen:chart-data chart)))
        (%page-version-set! p (+ 1 (%page-version p)))
        (when (and (%page-at p) (or (not chart) (>= (%page-at p) (%points chart)))) (%page-at-set! p #f))
        (buffers:with-read-only-inhibited b
          (buffers:with-silent-edits b
            (buffers:reconcile! b (%root-node b)
              (list (%body (list (cons 'key 'body) (cons 'version (%page-version p)))
                      (apply %weeks '((key . weeks)) (map %row-datum (training/screen:screen-rows s)))
                      (apply %asks '((key . asks)) (map %row-datum (training/screen:screen-asks s))))))))
        (%restore-places! b places)))))

(define %drawer #f)
(define %stale? #f)

(define (redraw!)
  "Works out what the page shows again, after the caller, and writes it. Changes that come while it works are worked out together."
  (set! %stale? #t)
  (unless (and %drawer (not (eq? (task-state %drawer) 'done)))
    (set! %drawer
      (spawn-task
        (lambda (restore)
          (let loop ()
            (let ([b (buffer)])
              (when (and %stale? b)
                (set! %stale? #f)
                (%update! b (%page-of 'training/page:redraw! b))
                (loop)))))))))

(define (make!)
  "Returns the buffer *Training*, made if there is none."
  (or (buffer)
      (let ([p (make-%page #f '() %first-weeks #f #f #f #f #f 0)]
            [b (buffers:make %name
                 (%root '() (%body '((key . body) (version . 0)) (%weeks '((key . weeks))) (%asks '((key . asks))))))])
        (eq-hashtable-set! %pages b p)
        (buffers:set-silent! b #t)
        (modes:set-major-mode mode b)
        (buffers:set-read-only! b #t)
        b)))

(define (toggle-week! b start)
  "Opens the week of B that begins on the date START, or closes it."
  (let ([p (%page-of 'training/page:toggle-week! b)])
    (%page-open-set! p (if (member start (%page-open p)) (remove start (%page-open p)) (cons start (%page-open p))))
    (%page-effort-set! p #f)
    (redraw!)))

(define (show-more! b)
  "Lists earlier weeks on B."
  (let ([p (%page-of 'training/page:show-more! b)])
    (%page-limit-set! p (+ (%page-limit p) %weeks-step))
    (redraw!)))

(define (toggle-asking! b)
  "Lists on B the workouts without a load, to give them efforts, or hides them."
  (let ([p (%page-of 'training/page:toggle-asking! b)])
    (%page-asking?-set! p (not (%page-asking? p)))
    (redraw!)))

(define (effort b) "Returns the workout whose row offers efforts, or #f." (%page-effort (%page-of 'training/page:effort b)))

(define (set-effort-row! b id)
  "Offers the efforts in the row of the workout ID of B, or with #f in none."
  (%page-effort-set! (%page-of 'training/page:set-effort-row! b) id))

(define (suggestion b i)
  "Returns the suggestion number I of B as a list of its text, group, kind and value, or #f."
  (let ([s (%page-screen (%page-of 'training/page:suggestion b))])
    (and s (< i (length (training/screen:screen-suggestions s))) (list-ref (training/screen:screen-suggestions s) i))))

(define (move-cursor! b share)
  "Moves the cursor of B's chart by SHARE of the whole, from its start or its end when there is none."
  (let* ([p (%page-of 'training/page:move-cursor! b)] [s (%page-screen p)] [chart (and s (training/screen:screen-chart s))])
    (when chart
      (let ([last (- (%points chart) 1)] [step (let ([step (exact (round (* share (%points chart))))]) (if (= step 0) (if (> share 0) 1 -1) step))])
        (%page-at-set! p (max 0 (min last (+ (or (%page-at p) (if (> share 0) 0 last)) step))))))))

(define (clear-cursor! b) "Takes away the cursor of B's chart." (%page-at-set! (%page-of 'training/page:clear-cursor! b) #f))

(define (%killed b)
  (let ([p (eq-hashtable-ref %pages b #f)])
    (when p
      (%publish! p #f)
      (eq-hashtable-delete! %pages b))))

(hooks:add! buffers:killed %killed)
(tables:set! web:stylesheets 'training "page.css")
(tables:set! web:scripts 'training "page.js")
