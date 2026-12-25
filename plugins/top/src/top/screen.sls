#!tuna
(plugin (top screen))
(import (icons) (views) (tables) (haml) (top graph) (top figures) (top rows)
        (except (drop-prefix (top readings) top/readings:) %scope))

(tables:define-table control-keys "Clicks on a button of the screen, whose part names it.")

(tables:define-table heading-keys "Clicks on a column's heading in the process list.")

(tables:define-table row-keys "Clicks on a process.")

(tables:define-table fold-keys "Clicks on the mark that hides or shows a process's descendants.")

;; What a page holds twice when two views show it is told apart by this,
;; and the keys in a button's title come from the keymap as it is.
(define %page-name (make-thread-parameter ""))

(define %key-of (make-thread-parameter (lambda (part) #f)))

;; The heights graphs of load are cut to in this drawing.
(define %cuts (make-thread-parameter (box '())))

;; How a graph slides: its class and the style that says from where.
(define %slide (make-thread-parameter #f))

;; What is shown stays this many steps behind, so that the next reading is
;; there before its place in the graph is.
(define %behind 3/2)

(define (call-with-page name key-of slide thunk)
  "Calls THUNK, which draws, with NAME in every id the drawing has, and with KEY-OF giving the key of a button's part, or #f. SLIDE is the number of the reading shown and how many steps it is past its graphs' end, for graphs that slide, or #f."
  (parameterize ([%page-name name] [%key-of key-of] [%cuts (box '())]
                 [%slide (and slide
                              (cons (if (even? (car slide)) "top-slide-even" "top-slide-odd")
                                    (string-append ";--top-from:" (decimal-text (- %behind (cdr slide)) 2))))])
    (thunk)))

(define (%id name) (string-append "top-" (%page-name) "-" name))

(define %height 100)

(define-record-type %scale (sealed #t) (fields top crop))

;; Load is drawn on one scale, on which its colours stand by height, and
;; the picture is cut to CROP of it, so that a quiet machine fills its
;; graph and keeps its colours.
(define %whole (make-%scale 1 1))

;; A graph that stands on its base is cut at its top, so its colours are
;; those of a gradient set down by as much. WebKit takes a line's gradient
;; from the picture's own corner, wherever the view box starts, so the
;; box starts at 0.
(define (%cut-paint height)
  (let ([cuts (%cuts)])
    (unless (memv height (unbox cuts)) (set-box! cuts (cons height (unbox cuts))))
    (format ";--top-paint-fill-up:url(#~a-~a);--top-paint-line-up:url(#~a-~a)" (%id "fill") height (%id "line") height)))

(define (%graph history kind scale hanging?)
  (let* ([slots (history-slots history)] [steps (- (vector-length slots) lead 1)] [slide (%slide)] [crop (%scale-crop scale)] [fine? (< crop 1/2)]
         [height (* %height crop)])
    (haml (:svg.top-graph ([class (and slide (car slide))] [viewBox (format "0 0 ~a ~a" steps height)] [preserveAspectRatio "none"] [aria-hidden "true"]
                           [style (string-append (format "--top-steps:~a" steps) (if slide (cdr slide) "") (if (or hanging? (= crop 1)) "" (%cut-paint height)))])
            (:path ([class kind]
                    [d (area-path slots (linear-scale (%scale-top scale) (if fine? (* 10 %height) %height)) (if hanging? %height height) hanging? fine?)]))))))

(define %crops '(1/10 1/4 1/2 1))

;; A process can keep several cores busy, and is drawn past the whole of
;; one in the colour of the most. One busy core is read as a little more
;; than one now and then, which is no reason for a scale of two.
(define (%process-crop history)
  (let ([peak (history-peak history)])
    (if (<= peak 21/20) (%crop history) (make-%scale 1 (round-top peak '(2 4 8 16 32 64 128 256) 1)))))

(define (%crop history) (make-%scale 1 (round-top (history-peak history) %crops 92/100)))

(define (%to top) (make-%scale (max top 1) 1))

(define %fills '("fill-up" "fill-down" "line-up" "line-down" "memory" "cache" "disk-up" "disk-down" "in-up" "out-down"))

;; The stylesheet reads these, since only here is each gradient's id
;; known.
(define (%fill-properties)
  (let-values ([(p text) (open-string-output-port)])
    (for-each (lambda (name) (fprintf p "--top-paint-~a:url(#~a);" name (%id name))) %fills)
    (text)))

(define (%stops part offsets)
  (let loop ([offsets offsets] [i 0])
    (if (null? offsets)
        '()
        (cons (haml (:stop ([offset (car offsets)] [class (format "top-~a-~a" part i)]))) (loop (cdr offsets) (+ i 1))))))

(define (%upright id from foot head)
  (haml (:linearGradient ([id (%id id)] [href (string-append "#" (%id from))] [gradientUnits "userSpaceOnUse"]
                          [x1 "0"] [x2 "0"] [y1 (number->string foot)] [y2 (number->string head)]))))

(define (%ramp part)
  (list (haml (:linearGradient ([id (%id part)]) (%stops part '("0" ".1" ".2" ".3" ".4" ".5" ".6" ".7" ".8" ".9" "1"))))
        (%upright (string-append part "-up") part %height 0)
        (%upright (string-append part "-down") part 0 %height)
        (map (lambda (height) (%upright (format "~a-~a" part height) part height (- height %height))) (unbox (%cuts)))))

(define (%hue name)
  (haml (:linearGradient ([id (%id name)] [class (string-append "top-hue-" name)] [x1 "0"] [x2 "0"] [y1 "1"] [y2 "0"])
          (%stops "hue" '("0" "1")))))

(define (%definitions)
  (haml (:svg.top-definitions ([aria-hidden "true"])
          (:defs (%ramp "fill") (%ramp "line") (map %hue '("memory" "cache" "disk" "in" "out"))
            (%upright "disk-up" "disk" %height 0) (%upright "disk-down" "disk" 0 %height) (%upright "in-up" "in" %height 0) (%upright "out-down" "out" 0 %height)))))

(define (%plot . graphs) (haml (:div.top-plot graphs)))

(define (%strip . graphs) (haml (:span.top-strip graphs)))

(define %unknown "–")

(define (%classes . names)
  (let ([names (filter values names)])
    (and (pair? names) (fold-left (lambda (text name) (string-append text " " name)) (car names) (cdr names)))))

(define (%shown v text-of) (if v (text-of v) %unknown))

(define (%class-over v limits)
  (format "top-load-~a" (+ 1 (length (filter (lambda (limit) (>= v limit)) limits)))))

;; Which of the load's five colours a share of the whole is written in.
(define (%load-class share) (and share (%class-over share '(25/100 50/100 72/100 90/100))))

;; A process's goes by how much of one core it keeps busy, whatever the
;; machine.
(define (%effort-class cores) (and cores (%class-over cores '(12/100 30/100 80/100 3))))

(define (%index text wanted)
  (let loop ([i 0]) (cond [(= i (string-length text)) #f] [(char=? wanted (string-ref text i)) i] [else (loop (+ i 1))])))

(define (%figure text)
  (let* ([space (%index text #\space)] [number (if space (substring text 0 space) text)]
         [unit (if space (substring text (+ space 1) (string-length text)) "")])
    (haml (:strong.top-figure number (:small ([class (and (string=? unit "%") "top-percent")]) unit)))))

(define (%share-figure share) (%figure (if share (string-append (decimal-text (* 100 share) 0) " %") %unknown)))

(define %pair
  (case-lambda
    [(name value) (haml (:div.top-pair (:span name) (:b value)))]
    [(name value key) (haml (:div.top-pair (:i.top-key ([class key])) (:span name) (:b value)))]))

(define (%bar share kind)
  (haml (:span.top-bar ([class kind]) (:i ([style (format "--top-share:~a%" (decimal-text (* 100 (max 0 (min 1 share))) 1))])))))

(define (%facts . texts)
  (let ([texts (filter values texts)])
    (if (null? texts) '() (haml (:span.top-facts (map (lambda (text) (haml (:span text))) texts))))))

(define (%span-text history)
  (let ([seconds (exact (round (history-seconds history)))])
    (if (< seconds 90) (format "~a s" seconds) (format "~a min" (round (/ seconds 60))))))

(define (%span history) (haml (:span ([title "The time the graph covers"]) (%span-text history))))

(define (%titled part title)
  (let ([key ((%key-of) part)]) (if key (string-append title "  " key) title)))

(define (%mark part) (views:keymap-mark control-keys part))

(define %action
  (case-lambda
    [(part icon fallback title) (%action part icon fallback title 'none)]
    [(part icon fallback title pressed)
     (haml (:button.top-action ([type "button"] [tabindex "-1"] [title (%titled part title)] [aria-label title]
                                [aria-pressed (case pressed [(none) #f] [(#f) "false"] [else "true"])] [data-tuna-at (%mark part)])
             (icons:icon icon fallback)))]))

(define (%button part label title)
  (haml (:button.top-button ([type "button"] [tabindex "-1"] [title (%titled part title)] [data-tuna-at (%mark part)]) label)))

(define (%seconds-text seconds)
  (string-append (decimal-text seconds (if (integer? seconds) 0 1)) "\x202F;s"))

;; The view's text is the filter's, and a page edits it natively: a tap
;; anywhere else would be taken for a place in it.
(define %not-text "false")

(define (screen-controls interval held? menu?)
  "The buttons for the whole screen: the time between readings, holding still and the menu."
  (haml (:span.top-own
          (:span.top-stepper ([title "Time between readings"])
            (%action "faster" 'remove "-" "Read more often") (:b.top-interval (%seconds-text interval)) (%action "slower" 'add "+" "Read less often"))
          (%action "hold" (if held? 'play 'debug-pause) (if held? "▷" "‖") (if held? "Let the screen go on" "Hold the screen still") held?)
          (%action "menu" 'menu "≡" "Menu" menu?))))

;; One half of a mirrored graph: its figures, then the load over time.
(define (%half class history hanging? share . figures)
  (let ([scale (%crop history)])
    (haml (:div.top-half ([class (%classes (if hanging? "top-down" "top-up") class)])
            (:div.top-margin (%share-figure share) figures (:span.top-scale (percent-text (%scale-crop scale))))
            (%plot (%graph history (if hanging? "top-load-down" "top-load") scale hanging?))))))

;; A named reading with its history, in the load's colours or, for
;; SHARE #f, in memory's.
(define (%vital name history scale text share)
  (haml (:div.top-cell (:span name)
          (%strip (%graph history (if share "top-load" "top-memory-graph") scale #f))
          (:b.top-number ([class (%load-class share)]) text))))

;; Degrees count from a cool 20 to the limit, which a processor runs near
;; by design.
(define (%temperature-vital g)
  (define (share v) (max 0 (min 1 (/ (- v 20) (- (gauge-top g) 20)))))
  (let ([h (gauge-history g)])
    (%vital "Temperature" (make-history (vector-map (lambda (v) (and v (share v))) (history-slots h)) (history-step h)) %whole
            (degrees-text (gauge-value g)) (share (gauge-value g)))))

(define (%power-vital g)
  (%vital "Power" (gauge-history g) (%to (gauge-top g)) (watts-text (gauge-value g)) (/ (gauge-value g) (gauge-top g))))

(define (%memory-text g) (format "~a of ~a" (short-bytes-text (gauge-value g)) (short-bytes-text (gauge-top g))))

(define (%cpu-half c)
  (%half #f (cpu-history c) #f (cpu-share c)
    (haml (:b.top-cut ([title (cpu-model c)]) (%shown (cpu-model c) processor-name)))
    (%facts (and (cpu-frequency c) (frequency-text (cpu-frequency c))))))

;; Under the CPU's graph a card hangs, and one that has done nothing for
;; the whole time shown gives its room to the CPU.
(define (%gpu-half g several?)
  (%half (cond [(< (history-peak (gpu-history g)) 2/100) "top-quiet top-short"] [several? "top-short"] [else #f]) (gpu-history g) #t (gpu-share g)
    (haml (:b.top-cut ([title (%gpu-name g)]) (if several? (string-append "GPU " (gpu-card g)) "GPU")))
    (%facts (and (gpu-memory g) (%memory-text (gpu-memory g))))
    (%facts (and (gpu-temperature g) (degrees-text (gauge-value (gpu-temperature g)))) (and (gpu-power g) (watts-text (gauge-value (gpu-power g)))))))

(define (%gpu-name g) (if (gpu-maker g) (string-append (gpu-maker g) " GPU") (gpu-card g)))

(define (%core c)
  (haml (:li.top-cell (:span (core-label c))
          (%strip (%graph (core-history c) "top-load" %whole #f))
          (:b.top-number ([class (%load-class (core-share c))]) (%shown (core-share c) percent-text)))))

(define (%core-columns n) (cond [(<= n 4) 1] [(<= n 16) 2] [(<= n 36) 3] [(<= n 64) 4] [else 6]))

(define (%cores cores)
  (let* ([n (length cores)] [columns (%core-columns n)])
    (haml (:ol.top-cores ([class (and (> n 36) "top-dense")]
                          [style (format "--top-columns:~a;--top-lines:~a" columns (max 1 (div (+ n columns -1) columns)))])
            (map %core cores)))))

(define (%battery b)
  (haml (:span.top-pair ([title (string-append (if (battery-charging? b) "Charging" "Discharging")
                                               (if (battery-power b) (string-append ", " (watts-text (battery-power b))) ""))])
          (:span "Battery") (:b ([class (and (< (battery-charge b) 15/100) (not (battery-charging? b)) "top-load-5")]) (percent-text (battery-charge b)))
          (when (battery-seconds-left b) (:span (uptime-text (battery-seconds-left b)))))))

(define (%status c)
  (haml (:span.top-end.top-status
          (map %battery (cpu-batteries c))
          (:span.top-pair ([title "Processes running or waiting, over 1, 5 and 15 minutes"])
            (:span "Load")
            (map (lambda (v) (haml (:b ([class (%load-class (/ v (max 1 (length (cpu-cores c)))))]) (decimal-text v 2)))) (cpu-load c)))
          (:span.top-pair (:span "Up") (:b (%shown (cpu-uptime c) uptime-text))))))

(define (cpu-section c gpus controls)
  "The processors, with GPUS under them. C is #f before the first reading."
  (haml (:section.top-cpu ([aria-label "CPU"] [contenteditable %not-text])
          (:header (:h2 "CPU") (when c (%span (cpu-history c)) (%status c)) controls)
          (when c
            (:div.top-body
              (:div.top-fields (%cpu-half c) (map (lambda (g) (%gpu-half g (pair? (cdr gpus)))) gpus))
              (:div.top-panel
                (when (cpu-temperature c) (:div.top-vitals (%temperature-vital (cpu-temperature c))))
                (%cores (cpu-cores c))))))))

(define (gpu-section g several? controls)
  "A graphics card as a section of its own."
  (haml (:section.top-gpu ([aria-label "GPU"] [contenteditable %not-text])
          (:header (:h2 (if several? (string-append "GPU " (gpu-card g)) "GPU")) (%span (gpu-history g)) (:span.top-end) controls)
          (:div.top-body
            (:div.top-fields (%half #f (gpu-history g) #f (gpu-share g) (haml (:b.top-cut (%gpu-name g)))))
            (:div.top-panel
              (:div.top-vitals
                (when (gpu-memory g)
                  (let ([m (gpu-memory g)]) (%vital "Memory" (gauge-history m) (%to (gauge-top m)) (%memory-text m) #f)))
                (when (gpu-temperature g) (%temperature-vital (gpu-temperature g)))
                (when (gpu-power g) (%power-vital (gpu-power g)))))))))

(define (%memory-graphs m)
  (define (taken history) (vector-map (lambda (v) (and v (- (memory-total m) v))) (history-slots history)))
  (let ([scale (%to (memory-total m))] [step (history-step (memory-free-history m))])
    (list (%graph (make-history (taken (memory-free-history m)) step) "top-cache-graph" scale #f)
          (%graph (make-history (taken (memory-available-history m)) step) "top-memory-graph" scale #f))))

(define (%swap m)
  (let ([total (or (memory-swap-total m) 0)])
    (if (> total 0)
        (let ([used (- total (or (memory-swap-free m) total))])
          (haml (:div.top-swap ([title (format "~a of ~a" (bytes-text used) (bytes-text total))])
                  (:div.top-margin (%pair "Swap" (bytes-text used))) (%bar (/ used total) #f) (:b.top-number (percent-text (/ used total))))))
        '())))

(define (memory-section m controls)
  (haml (:section.top-memory ([aria-label "Memory"] [contenteditable %not-text])
          (:header (:h2 "Memory") (:span.top-end (when m (bytes-text (memory-total m)))) controls)
          (when m
            (:div.top-body
              (:div.top-margin
                (:div (%share-figure (/ (memory-used m) (memory-total m)))
                  (%pair "Used" (bytes-text (memory-used m)) "top-key-used")
                  (%pair "Cache" (bytes-text (max 0 (- (memory-available m) (memory-free m)))) "top-key-cache")
                  (%pair "Free" (bytes-text (memory-free m)) "top-key-free"))
                (%pair "Available" (bytes-text (memory-available m))))
              (apply %plot (%memory-graphs m)))
            (%swap m)))))

(define (%last-part path)
  (let loop ([i (- (string-length path) 1)])
    (cond
      [(<= (string-length path) 1) "root"]
      [(char=? #\/ (string-ref path i)) (substring path (+ i 1) (string-length path))]
      [else (loop (- i 1))])))

;; As df counts it: the space kept for the system is neither used nor
;; there to use.
(define (%disk-share d)
  (let* ([used (- (disk-size d) (disk-free d))] [whole (+ used (disk-available d))]) (if (> whole 0) (/ used whole) 0)))

(define (%disk-class share) (cond [(>= share 97/100) "top-full"] [(>= share 9/10) "top-filling"] [else #f]))

(define (%some? rate) (and rate (>= rate 1)))

(define %up '(arrow-small-up . "↑"))

(define %down '(arrow-small-down . "↓"))

(define (%speed arrows rate)
  (haml (:span.top-speed.top-hue-disk (map (lambda (a) (icons:icon (car a) (cdr a))) arrows) (if (%some? rate) (short-bytes-text rate) "0"))))

(define (%speeds d apart?)
  (let ([read (disk-read d)] [write (disk-write d)])
    (cond
      [(not (or (%some? read) (%some? write))) '()]
      [apart? (list (%speed (list %up) read) (%speed (list %down) write))]
      [else (%speed (append (if (%some? write) (list %down) '()) (if (%some? read) (list %up) '())) (+ (or read 0) (or write 0)))])))

(define (%traffic d)
  (let-values ([(top unit) (rate-scale (max (history-peak (disk-read-history d)) (history-peak (disk-write-history d))))])
    (list (haml (:div.top-apart (%plot (%graph (disk-read-history d) "top-disk-graph" (%to top) #f))
                                (%plot (%graph (disk-write-history d) "top-disk-down" (%to top) #t))))
          (haml (:span.top-number ([title "The top of the scale, each way"]) (rate-scale-text top unit))))))

(define (%activity d)
  (list (%plot (%graph (disk-busy-history d) "top-disk-graph" %whole #f))
        (haml (:b.top-number.top-hue-disk ([title "Busy"]) (%shown (disk-busy d) percent-text)))))

(define (%still? d)
  (or (not (disk-busy-history d))
      (not (or (%some? (disk-read d)) (%some? (disk-write d)) (> (history-peak (disk-busy-history d)) 0)))))

(define (%disk d apart?)
  (let* ([share (%disk-share d)] [class (%disk-class share)] [still? (%still? d)])
    (haml (:li ([class (and still? "top-still")])
            (:div.top-line (:b.top-cut ([title (disk-mount d)]) (%last-part (disk-mount d))) (:span (bytes-text (disk-size d)))
              (:span.top-end (%speeds d apart?) (:span (bytes-text (disk-available d)) " free")))
            (:div.top-line (%bar share class) (:b.top-number ([class class]) (percent-text share)))
            (unless still? (:div.top-line.top-activity (if apart? (%traffic d) (%activity d))))))))

(define (disks-section disks apart? controls)
  (haml (:section.top-disks ([aria-label "Disks"] [contenteditable %not-text])
          (:header (:h2 "Disks")
            (:span.top-end (%button "disks" (if apart? "Reads and writes" "Activity") (if apart? "Show how busy each disk is" "Show reads and writes apart")))
            controls)
          (:ul.top-body ([class (and (> (length disks) 5) "top-many")]) (map (lambda (d) (%disk d apart?)) disks)))))

(define (%direction d name hue hanging? top unit minor?)
  (haml (:div.top-half ([class (%classes (if hanging? "top-down" "top-up") (and minor? "top-minor"))])
          (:div.top-margin
            (:span.top-direction ([class (string-append "top-hue-" hue)])
              (icons:icon (if hanging? 'arrow-small-up 'arrow-small-down) (if hanging? "↑" "↓")) name)
            (%figure (%shown (direction-rate d) rate-text))
            (%pair "Peak" (rate-text (direction-peak d)))
            (%pair "Total" (%shown (direction-total d) bytes-text))
            (:span.top-scale (rate-scale-text top unit)))
          (%plot (%graph (direction-history d) (string-append "top-" hue "-graph") (%to top) hanging?)))))

;; The two directions, each on its own scale in half of the room. On one
;; scale a byte has one height in both, so a direction that carries less
;; than half of the other takes a third of the room, and half the scale.
(define (%directions received sent shared?)
  (let ([down (history-peak (direction-history received))] [up (history-peak (direction-history sent))])
    (let-values ([(down-top down-unit) (rate-scale down)] [(up-top up-unit) (rate-scale up)] [(top unit) (rate-scale (max down up))])
      (define (drawn share down-top down-unit up-top up-unit)
        (haml (:div.top-body.top-fields ([style (string-append "--top-share:" share)])
                (%direction received "Download" "in" #f down-top down-unit (string=? share "33.3%"))
                (%direction sent "Upload" "out" #t up-top up-unit (string=? share "66.7%")))))
      (cond
        [(not shared?) (drawn "50%" down-top down-unit up-top up-unit)]
        [(> (* 2 (min down up)) (max down up)) (drawn "50%" top unit top unit)]
        [(>= down up) (drawn "66.7%" top unit (/ top 2) unit)]
        [else (drawn "33.3%" (/ top 2) unit top unit)]))))

(define (network-section n shared? controls)
  "The network. N is #f before the first reading."
  (let ([received (and n (network-received n))])
    (haml (:section.top-network ([aria-label "Network"] [contenteditable %not-text])
            (:header (:h2 "Network") (when received (%span (direction-history received)))
              (:span.top-end
                (when received
                  (%button "scales" (if shared? "One scale" "Two scales") (if shared? "Give each direction its own scale" "Put both directions on one scale"))
                  (:span.top-stepper
                    (%action "previous-interface" 'chevron-left "<" "Previous interface")
                    (%button "next-interface" (network-interface n) "Next interface")
                    (%action "next-interface" 'chevron-right ">" "Next interface"))))
              controls)
            (cond
              [received (%directions received (network-sent n) shared?)]
              [n (:div.top-body (:p.top-nothing "No network interface"))])))))

(define %bars 10)

;; From a tenth of a percent to a quarter of the machine: most processes
;; use under a fiftieth, and on a linear scale they would all look idle.
(define (%bar-scale unit processors) (logarithmic-scale (* 5/10000 unit) (* 8/10000 unit) (* 1/4 processors) 12))

(define (%recent-bars taken p unit)
  (let ([path (bars-path (recent-shares taken p %bars) %bars (%bar-scale unit (processors)) 12)])
    (if (string=? path "") '() (haml (:svg ([viewBox "0 0 39 12"] [aria-hidden "true"]) (:path ([d path])))))))

(define (column-title column)
  (case column
    [(pid) "PID"] [(name) "Name"] [(command) "Command"] [(threads) "Threads"] [(user) "User"] [(memory) "Memory"] [(cpu) "CPU %"]))

(define (headings sorted descending? cpu-meaning)
  "The columns' headings; CPU-MEANING says what the last column's figure is."
  (define (heading column)
    (let ([sorted? (eq? column sorted)] [title (column-title column)])
      (haml (:button ([type "button"] [tabindex "-1"] [aria-sort (and sorted? (if descending? "descending" "ascending"))]
                      [title (string-append (if sorted? (%titled "reverse" "Reverse the order") (string-append "Sort by " title))
                                            (if (eq? column 'cpu) (string-append "\n" cpu-meaning) ""))]
                      [data-tuna-at (views:keymap-mark heading-keys (symbol->string column))])
              title (when sorted? (icons:icon (if descending? 'arrow-small-down 'arrow-small-up) (if descending? "↓" "↑")))))))
  (haml (:div.top-row.top-columns ([contenteditable %not-text]) (map heading '(pid name command threads user memory)) (:i) (heading 'cpu))))

(define (%branch e)
  (haml (:span.top-branch ([style (format "--top-depth:~a" (entry-depth e))])
          (when (> (entry-children e) 0)
            (:button ([type "button"] [tabindex "-1"] [aria-expanded (if (entry-folded? e) "false" "true")]
                      [aria-label (if (entry-folded? e) "Show its descendants" "Hide its descendants")]
                      [data-tuna-at (views:keymap-mark fold-keys (number->string (process-pid (entry-process e))))])
              (icons:icon (if (entry-folded? e) 'chevron-right 'chevron-down) (if (entry-folded? e) "+" "-")))))))

;; The widest column shows some two hundred characters, and a browser's
;; command line has thousands, which every screen would send.
(define %most-shown 240)

(define (%command-text p)
  (let ([command (process-command p)])
    (cond
      [(string=? command (process-name p)) ""]
      [(> (string-length command) %most-shown) (string-append (substring command 0 %most-shown) "…")]
      [else command])))

(define (row e taken selected? followed? tree? unit memory-share?)
  "One process, whose share is of UNIT cores."
  (let* ([p (entry-process e)] [cores (process-cpu p)] [share (and cores (share-text (/ cores unit)))])
    (haml (:li.top-row ([class (if (or (not share) (string=? share "0.0")) "top-idle" (%effort-class cores))] [aria-current (and selected? "true")]
                        [data-tuna-at (views:keymap-mark row-keys (number->string (process-pid p)))])
            (:span (process-pid p))
            (:b (when tree? (%branch e)) (when followed? (icons:icon 'target "◎")) (:span (process-name p)))
            (:span (%command-text p))
            (:span.top-threads (%shown (process-threads p) count-text))
            (:span (or (process-user p) ""))
            (:span (if memory-share? (%shown (process-memory-share p) small-share-text) (%shown (process-memory p) short-bytes-text)))
            (:i (%recent-bars taken p unit))
            (:b (or share %unknown))))))

(define (filter-field text empty? editing?)
  "The filter, whose TEXT is the buffer's own."
  (haml (:span.top-field ([class (cond [editing? "top-editing"] [empty? "top-empty"] [else #f])])
          (:span.top-find ([data-tuna-at (and (not editing?) (%mark "filter"))] [title (and (not editing?) (%titled "filter" "Filter"))])
            (icons:icon 'search "/") text (when (and empty? (not editing?)) (:span "Filter")))
          (when (and (not empty?) (not editing?)) (%action "clear-filter" 'close "×" "Clear the filter")))))

(define (processes-section total state field share-of-core? tree? reversed? following? headings list controls)
  "The processes, TOTAL of them, in LIST. STATE is what holds the list or keeps it moving, or #f."
  (haml (:section.top-processes ([class (and tree? "top-as-tree")] [aria-label "Processes"])
          (:header (:h2 ([contenteditable %not-text]) "Processes") (:span.top-count ([contenteditable %not-text]) total)
            (when state (:b.top-cut.top-state ([contenteditable %not-text]) state))
            (:span.top-end field
              (%button "share" (if share-of-core? "% of one core" "% of machine") (if share-of-core? "Show shares of the machine" "Show shares of one core"))
              (%action "tree" 'list-tree "⊢" (if tree? "Show as a list" "Show as a tree") tree?)
              (%action "reverse" 'sort-precedence "⇅" "Reverse the order" reversed?)
              (%action "follow" 'target "◎" (if following? "Stop following" "Follow the selected process") following?))
            controls)
          headings
          (:div.top-table ([contenteditable %not-text]) list (when (= total 0) (:p.top-nothing "No process matches"))))))

(define (%state-text state)
  (case (string-ref state 0)
    [(#\R) "Running"] [(#\S) "Sleeping"] [(#\D) "Waiting"] [(#\Z) "Zombie"] [(#\T) "Stopped"] [(#\t) "Traced"] [(#\X #\x) "Dead"]
    [(#\I) "Idle"] [(#\P) "Parked"] [else state]))

(define-record-type detail (sealed #t) (fields process ended? state parent elapsed nice read written shares sizes))

(define (%detail-facts d)
  (let ([p (detail-process d)])
    (list (cons "Status" (if (detail-ended? d) "Exited" (%state-text (detail-state d))))
          (cons "User" (or (process-user p) %unknown))
          (cons "Parent" (or (detail-parent d) %unknown))
          (cons "Running for" (%shown (detail-elapsed d) duration-text))
          (cons "Threads" (%shown (process-threads p) count-text))
          (cons "Nice" (%shown (detail-nice d) number->string))
          (cons "Read" (%shown (detail-read d) bytes-text))
          (cons "Written" (%shown (detail-written d) bytes-text)))))

;; The first size known stands low in the strip, so that growth shows.
(define (%size-scale sizes)
  (let ([first (or (find values (vector->list (history-slots sizes))) 1)]) (%to (max (* 5/2 first) (* 11/10 (history-peak sizes))))))

(define (detail-section d following?)
  (let* ([p (detail-process d)] [scale (%process-crop (detail-shares d))])
    (haml (:section.top-detail ([aria-label (format "Process ~a" (process-pid p))] [contenteditable %not-text])
            (:header (:h2 (process-name p)) (:span (process-pid p))
              (:span.top-end (%button "signal" "Signal" "Send it a signal") (%button "renice" "Renice" "Change its priority"))
              (%action "follow" 'target "◎" (if following? "Stop following it" "Follow it in the list") following?)
              (%action "details" 'close "×" "Close the details"))
            (:div.top-body
              (:div.top-graphs
                (:div.top-half
                  (:div.top-margin (%figure (if (process-cpu p) (string-append (share-text (process-cpu p)) " %") %unknown)) "of one core"
                    (:span.top-scale (percent-text (%scale-crop scale))))
                  (%plot (%graph (detail-shares d) "top-load" scale #f)))
                (:div.top-half
                  (:div.top-margin (%figure (%shown (process-memory p) bytes-text))
                    (%shown (process-memory-share p) (lambda (share) (string-append (decimal-text (* 100 share) 2) "% of memory"))))
                  (%plot (%graph (detail-sizes d) "top-memory-graph" (%size-scale (detail-sizes d)) #f))))
              (:div.top-about
                (:dl (map (lambda (fact) (haml (:div (:dt (car fact)) (:dd.top-cut (cdr fact))))) (%detail-facts d)))
                (:p (process-command p))))))))

(define (page step held? controls above upper network main)
  "The whole screen: ABOVE spans it; UPPER, NETWORK and MAIN, the processes, share the rest, each a list of sections. CONTROLS stand alone when there is none. STEP is the seconds between readings, and the graphs stand still when HELD?."
  (let ([side? (or (pair? upper) (pair? network))])
    (haml (:div.top-page ([class (%classes (and (not side?) "top-wide") (and held? "top-held"))] [style (format "--top-step:~as;~a" (decimal-text step 3) (%fill-properties))])
            (%definitions)
            above
            (when (or side? (pair? main))
              (:div.top-lower
                (when side? (:div.top-side (when (pair? upper) (:div.top-upper upper)) network))
                (when (pair? main) (:div.top-main main))))
            (when (and (null? above) (not side?) (null? main))
              (:div.top-nothing
                (:p "Every section is hidden.")
                (:p (%button "cpu" "CPU" "Show CPU") (%button "memory" "Memory" "Show memory") (%button "disks-shown" "Disks" "Show disks")
                  (%button "network" "Network" "Show the network") (%button "processes" "Processes" "Show processes") controls)))))))
