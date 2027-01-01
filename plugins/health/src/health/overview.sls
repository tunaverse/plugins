#!tuna
(plugin (health overview))
(import (health data) (health parts) (health series) (health graph) (health measures) (health days) (health store) (health text)
        (buffers) (document) (views) (haml) (tables) (options) (web))

(tables:define-table click-keymap "Clicks on the overview of health, whose part names what was clicked.")

(define %spans (filter (lambda (s) (memq (car s) '(month year five all))) spans))

(define-record-type %strip-model
  (sealed #t)
  (fields name label group lead? figure note svg columns))

(define-record-type %model
  (sealed #t)
  (fields span label back? forward? groups gone ticks source sent empty?))

(define %models (make-weak-eq-hashtable))

(define (%model-of who b)
  (or (eq-hashtable-ref %models b #f) (assertion-violation who "not the overview of health" b)))

;; A mark is parted from the next only where there is room.
(define %few-marks 150)

(define (%ago day today span)
  (date-text day (if (or (> day (months-before today 12)) (eq? span 'year)) 'day 'month)))

(define (%sent phones today)
  "Returns what says when a phone last sent, short and in full, or #f."
  (let ([seen (filter health/store:phone-seen phones)])
    (and (pair? seen)
         (let* ([latest (car (list-sort (lambda (a b) (> (health/store:phone-seen a) (health/store:phone-seen b))) seen))]
                [ms (health/store:phone-seen latest)]
                [day (day-at ms)]
                [phone (device-name (health/store:phone-device latest))])
           (cons
             (format "Last synced ~a" (if (= day today) (clock-at ms) (date-text day (if (= (day-year day) (day-year today)) 'day 'year))))
             (format "Your ~a last sent ~a at ~a" phone (if (= day today) "today" (date-text day 'year)) (clock-at ms)))))))

(define (%rest measure inside span today)
  "The figure a strip shows at rest, and the words under it."
  (if (measure-counted? measure)
      (values (health/parts:figure measure (mean (map point-value (finished inside today))) #f)
        (cond [(measure-duration? measure) "a night"] [(string=? (measure-name measure) "exercise") "if any"] [else "a day"]))
      (let ([last (car (last-pair inside))])
        (values (health/parts:figure measure (point-value last) (point-second last)) (%ago (point-day last) today span)))))

(define (%column-texts measure mark)
  (if (measure-duration? measure)
      (cons (figure-text measure (mark-value mark) #f) "")
      (let ([parts (figure-parts measure (mark-value mark))])
        (if (mark-second mark)
            (cons (string-append (car (car parts)) "/" (number-text (mark-second mark) (measure-places measure))) (cdr (car parts)))
            (cons (car (car parts)) (cdr (car parts)))))))

(define (%strip-svg measure name marks span from to rules)
  (let-values ([(low high) (value-scale measure marks #t)])
    (health/parts:graph-svg "health-graph"
      (cons (haml (:path ([class "health-rule"] [d rules])))
        (health/parts:series-paths measure marks low high span from to %few-marks (string-append "health-fill-" name) #f)))))

(define (%build book span at today)
  (let* ([entries (health/data:book-entries book)]
         [first (and (pair? entries) (fold-left min today (map (lambda (e) (point-day (car (health/data:entry-points e)))) entries)))])
    (if (not first)
        (make-%model span "" #f #f '() '() '() #f (%sent (health/data:book-phones book) today) #t)
        (let-values ([(from to) (span-bounds span at #f first today)])
          (let* ([step (if (memq span '(five all)) 7 1)]
                 [columns (div (+ (- to from) step -1) step)]
                 [ticks (span-ticks span from to #f)]
                 [rules (rules-path (filter (lambda (x) (> x 0)) (map car ticks)) '())]
                 [strips '()]
                 [gone '()])
            (for-each
              (lambda (entry)
                (let* ([measure (health/data:entry-measure entry)]
                       [name (health/data:entry-name entry)]
                       [points (health/data:entry-points entry)]
                       [inside (between points from to)])
                  (if (null? inside)
                      (set! gone (cons (list name (measure-label measure) (point-day (car (last-pair points)))) gone))
                      (let ([marks (marks-of points span from to today)]
                            [texts (make-vector columns (cons "–" ""))])
                        (for-each (lambda (m) (vector-set! texts (div (- (mark-day m) from) step) (%column-texts measure m))) marks)
                        (let-values ([(value note) (%rest measure inside span today)])
                          (set! strips
                            (cons (make-%strip-model name (measure-label measure) (measure-group measure) (leading? measure) value note
                                    (%strip-svg measure name marks span from to rules) texts)
                              strips)))))))
              entries)
            (let* ([strips (reverse strips)]
                   [grouped (filter (lambda (g) (pair? (cdr g)))
                              (map (lambda (group) (cons group (filter (lambda (s) (eq? group (%strip-model-group s))) strips))) groups))]
                   [ordered (apply append (map cdr grouped))]
                   [data (list
                           (cons "at" (list->vector (map (lambda (i) (min 10000 (exact (round (* 10000 (/ (* (+ i 1/2) step) (- to from))))))) (iota columns))))
                           (cons "when" (list->vector (map (lambda (i)
                                                             (let ([day (+ from (* i step))])
                                                               (if (= step 7) (string-append "week of " (date-text day 'year)) (date-text day 'week))))
                                                        (iota columns))))
                           (cons "rows" (list->vector (map (lambda (s)
                                                             (list (cons "v" (vector-map car (%strip-model-columns s)))
                                                                   (cons "u" (vector-map cdr (%strip-model-columns s)))))
                                                        ordered))))])
              (make-%model span (span-label span from to)
                (and (not (eq? span 'all)) (> from first))
                (and (not (eq? span 'all)) (<= to today))
                grouped (reverse gone)
                (cons ticks (span-ticks span from to #t))
                (health/parts:publish data)
                (%sent (health/data:book-phones book) today)
                #f)))))))

(define (%withdraw! m) (when (and m (%model-source m)) (web:withdraw! (%model-source m))))

(define (%refuse node edit) #f)

(define (%strip-index m name)
  (let loop ([strips (apply append (map cdr (%model-groups m)))] [k 0])
    (cond [(null? strips) 0] [(string=? (%strip-model-name (car strips)) name) k] [else (loop (cdr strips) (+ k 1))])))

(define (%find-strip m name)
  (find (lambda (s) (string=? (%strip-model-name s) name)) (apply append (map cdr (%model-groups m)))))

(define (%draw-strip node view)
  (let* ([m (%model-of 'health/overview (views:buffer view))]
         [name (document:node-attribute node 'name)]
         [s (%find-strip m name)]
         [k (%strip-index m name)]
         [current? (let ([p (views:point view)]) (and p (<= (document:node-start node) p) (< p (document:node-end node))))])
    (if (not s)
        '()
        (haml (:div.health-strip ([class (and (%strip-model-lead? s) "health-lead")] [data-group (symbol->string (%strip-model-group s))]
                                  [data-row k] [aria-current (and current? "true")] [role "link"]
                                  [data-tuna-at (views:keymap-mark click-keymap (string-append "open:" name))]
                                  [style (format "--health-shown:var(--health-v~a);--health-unit:var(--health-u~a)" k k)])
                (:span.health-margin
                  (:span.health-name (%strip-model-label s))
                  (:span.health-figure (:b.health-resting (%strip-model-figure s)) (:b.health-at))
                  (:span.health-note (:span.health-resting (%strip-model-note s))))
                (:span.health-plot (%strip-model-svg s)))))))

(define (%draw-section node view)
  (haml (:section.health-group ([data-group (symbol->string (document:node-attribute node 'group))])
          (views:draw-children view node))))

(define (%gone-words gone)
  (map (lambda (g i)
         (list (if (= i 0) "" ", ")
           (haml (:span.health-link ([data-tuna-at (views:keymap-mark click-keymap (string-append "open:" (car g)))]) (cadr g)))
           " until " (date-text (caddr g) 'year)))
    gone (iota (length gone))))

(define (%draw-gone node view)
  (let ([gone (%model-gone (%model-of 'health/overview (views:buffer view)))])
    (if (null? gone)
        '()
        (haml (:p.health-gone "Nothing here: " (%gone-words gone) ".")))))

(define (%draw-overview node view)
  (haml (:tuna-health ([id (string-append "health-overview-" (number->string (views:id view)))]
                       ["src" (%model-source (%model-of 'health/overview (views:buffer view)))])
          (:div.health-page.health-overview (views:draw-children view node)))))

;; The head is a node of its own: a view put back at its first position
;; shows that node's row at its top, above which nothing would be seen.
(define (%draw-head node view)
  (let* ([m (%model-of 'health/overview (views:buffer view))] [span (%model-span m)])
    (health/parts:header click-keymap "Health" (%model-label m) (%model-back? m) (%model-forward? m) %spans span
      (let ([sent (%model-sent m)])
        (if sent (haml (:span.health-sent ([title (cdr sent)]) (car sent))) '())))))

(define (%draw-body node view)
  (let ([m (%model-of 'health/overview (views:buffer view))])
    (if (%model-empty? m)
        (haml (:p.health-none "No data yet. " (let ([sent (%model-sent m)]) (if sent (cdr sent) "No phone has sent")) ". "
                (:span.health-link ([data-tuna-at (views:keymap-mark click-keymap "pair")]) "Pair a phone") " (" (:kbd "P") ")."))
        (haml (:div.health-body
                (:div.health-axis
                  (:span.health-margin.health-when (:span.health-at))
                  (:span.health-plot (health/parts:ticks (car (%model-ticks m)) (cdr (%model-ticks m)))))
                (:div.health-strips (views:draw-children view node) (:i.health-cursor)))))))

(buffers:define-kind %overview (content nodes) (consent %refuse) (draw %draw-overview))
(buffers:define-kind %head (content atom) (consent %refuse) (draw %draw-head))
(buffers:define-kind %body (content nodes) (consent %refuse) (draw %draw-body))
(buffers:define-kind %section (content nodes) (consent %refuse) (draw %draw-section))
(buffers:define-kind %strip (content atom) (consent %refuse) (draw %draw-strip))
(buffers:define-kind %gone (content atom) (consent %refuse) (draw %draw-gone))

(define (make name)
  "Makes a buffer NAME that shows the overview, empty until it is filled."
  (let ([b (buffers:make name (%overview '() (%head '((key . "head"))) (%body '((key . "body")))))])
    (eq-hashtable-set! %models b (make-%model 'year "" #f #f '() '() '() #f #f #t))
    b))

(define (fill! b book span at today)
  "Shows in B what BOOK holds over SPAN around the day AT."
  (let ([old (%model-of 'health/overview:fill! b)]
        [new (%build book span at today)]
        [root (document:token (buffers:document b) 0)])
    (eq-hashtable-set! %models b new)
    (%withdraw! old)
    (buffers:with-read-only-inhibited b
      (buffers:reconcile! b root
        (list (%head '((key . "head")))
          (apply %body '((key . "body"))
            (append
              (map (lambda (group)
                     (apply %section (list (cons 'key (symbol->string (car group))) (cons 'group (car group)))
                       (map (lambda (s) (%strip (list (cons 'key (%strip-model-name s)) (cons 'name (%strip-model-name s)))))
                         (cdr group))))
                (%model-groups new))
              (list (%gone '((key . "gone")))))))))))

(define (label b)
  "Returns the name of the time B shows."
  (%model-label (%model-of 'health/overview:label b)))

(define (forget! b)
  "Lets go of what is published for B."
  (%withdraw! (eq-hashtable-ref %models b #f))
  (eq-hashtable-delete! %models b))

(define %strip-kind (buffers:kind-name (buffers:constructor-kind %strip)))

(define (strip-positions b)
  "Returns the positions of the strips of B, in the order they are drawn."
  (let ([doc (buffers:document b)])
    (let loop ([p 0] [out '()])
      (if (>= p (document:length doc))
          (reverse out)
          (let ([t (document:token doc p)])
            (if (and (document:node? t) (eq? (document:node-kind t) %strip-kind))
                (loop (document:node-end t) (cons p out))
                (loop (+ p 1) out)))))))

(define (strip-name b p)
  "Returns the name of the type whose strip is at P in B, or #f."
  (and (< p (document:length (buffers:document b)))
       (let ([t (document:token (buffers:document b) p)])
         (and (document:node? t) (eq? (document:node-kind t) %strip-kind) (document:node-attribute t 'name)))))
