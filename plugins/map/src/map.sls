#!tuna
(plugin map)
(import (buffers) (document) (views) (web) (haml) (keys) (commands) (options) (tables) (hooks) (json))

(define-record-type (%track %make-track %track?)
  (sealed #t)
  (fields bytes bounds))

;; The camera's changes are counted, so a page sees one that puts back a
;; value it already had.
(define-record-type (%map %make-map %map?)
  (sealed #t)
  (fields number buffer
          (mutable paths) (mutable track-bounds)
          (mutable points) (mutable point-bounds)
          (mutable marker)
          (mutable camera) (mutable changes) (mutable by)
          (mutable ground?)
          (mutable last-report) reports))

(define %main-thread (get-thread-id))

(define (%check-main-thread who)
  (unless (fx= (get-thread-id) %main-thread)
    (assertion-violation who "not on the main thread")))

(define %maps (make-eqv-hashtable))

(define %number 0)

(tables:define-table keymap "Keys on a map.")

(options:define-option units 'metric (lambda (v) (and (memq v '(metric imperial)) #t))
  "What the scale in a map's corner is told in, metric or imperial, read in the view.")

(define %max-zoom 22)

(define (%in? x limit)
  (and (real? x) (<= (- limit) x limit)))

(define (%place? v)
  (and (pair? v) (%in? (car v) 180) (%in? (cdr v) 90)))

(define (%round x)
  (/ (round (* (inexact x) 1e7)) 1e7))

(define (%coordinates place)
  (vector (%round (car place)) (%round (cdr place))))

(define (%union a b)
  (cond
    [(not a) b]
    [(not b) a]
    [else (vector (min (vector-ref a 0) (vector-ref b 0)) (min (vector-ref a 1) (vector-ref b 1))
                  (max (vector-ref a 2) (vector-ref b 2)) (max (vector-ref a 3) (vector-ref b 3)))]))

(define (%bounds coordinates)
  (fold-left (lambda (bounds c)
               (%union bounds (vector (vector-ref c 0) (vector-ref c 1) (vector-ref c 0) (vector-ref c 1))))
             #f coordinates))

(define (track stretches)
  (unless (list? stretches)
    (assertion-violation 'map:track "not a list of stretches" stretches))
  (let ([lines (map (lambda (stretch)
                      (unless (list? stretch)
                        (assertion-violation 'map:track "not a stretch, a list of (longitude . latitude)" stretch))
                      (map (lambda (place)
                             (unless (%place? place)
                               (assertion-violation 'map:track "not a (longitude . latitude)" place))
                             (%coordinates place))
                           stretch))
                    stretches)])
    (%make-track
      (json->bytevector
        (list (cons "type" "Feature")
              (cons "properties" '())
              (cons "geometry"
                (list (cons "type" "MultiLineString")
                      (cons "coordinates" (list->vector (map list->vector lines)))))))
      (fold-left (lambda (bounds line) (%union bounds (%bounds line))) #f lines))))

(define (%check-buffer who buffer)
  (unless (buffers:buffer? buffer)
    (assertion-violation who "not a buffer" buffer))
  (unless (buffers:live? buffer)
    (assertion-violation who "the buffer has been killed" buffer)))

(define (%check-map who m)
  (unless (%map? m)
    (assertion-violation who "not a map" m))
  (%check-main-thread who)
  (unless (eq? m (hashtable-ref %maps (%map-number m) #f))
    (assertion-violation who "the map's buffer has been killed" m)))

(define (make buffer)
  (%check-buffer 'map:make buffer)
  (%check-main-thread 'map:make)
  (set! %number (+ %number 1))
  (let ([m (%make-map %number buffer '() #f '#() #f #f #f 0 #f #t #f (make-weak-eq-hashtable))])
    (hashtable-set! %maps %number m)
    m))

(define (%camera-changed! m camera by)
  (%map-camera-set! m camera)
  (%map-by-set! m by)
  (%map-changes-set! m (+ (%map-changes m) 1)))

(define (set-tracks! m tracks)
  (%check-map 'map:set-tracks! m)
  (unless (and (list? tracks) (for-all %track? tracks))
    (assertion-violation 'map:set-tracks! "not a list of tracks map:track made" tracks))
  (let ([old (%map-paths m)])
    (%map-paths-set! m (map (lambda (t) (web:publish! (%track-bytes t) "application/geo+json" #f)) tracks))
    (%map-track-bounds-set! m (fold-left (lambda (bounds t) (%union bounds (%track-bounds t))) #f tracks))
    (for-each web:withdraw! old)
    (%camera-changed! m #f #f)))

(define (%point? v)
  (and (list? v) (= (length v) 3) (%in? (car v) 180) (%in? (cadr v) 90) (string? (caddr v))))

(define (set-points! m points)
  (%check-map 'map:set-points! m)
  (unless (and (list? points) (for-all %point? points))
    (assertion-violation 'map:set-points! "not a list of (longitude latitude text)" points))
  (let ([coordinates (map (lambda (p) (%coordinates (cons (car p) (cadr p)))) points)])
    (%map-points-set! m (list->vector (map (lambda (c p) (vector (vector-ref c 0) (vector-ref c 1) (caddr p)))
                                           coordinates points)))
    (%map-point-bounds-set! m (%bounds coordinates))))

(define (set-marker! m place)
  (%check-map 'map:set-marker! m)
  (unless (or (not place) (%place? place))
    (assertion-violation 'map:set-marker! "not a (longitude . latitude) or #f" place))
  (%map-marker-set! m (and place (%coordinates place))))

(define (set-ground! m shown?)
  (%check-map 'map:set-ground! m)
  (unless (boolean? shown?)
    (assertion-violation 'map:set-ground! "not a boolean" shown?))
  (%map-ground?-set! m shown?))

(define (element-id m view)
  (unless (%map? m)
    (assertion-violation 'map:element-id "not a map" m))
  (unless (views:view? view)
    (assertion-violation 'map:element-id "not a view" view))
  (string-append "map-" (number->string (views:id view)) "-" (number->string (%map-number m))))

(define (%camera-json m)
  (let ([camera (%map-camera m)])
    (cons* (cons "n" (%map-changes m))
           (cons "by" (or (%map-by m) 'null))
           (if camera
               (list (cons "center" (vector (vector-ref camera 0) (vector-ref camera 1)))
                     (cons "zoom" (vector-ref camera 2)))
               (list (cons "fit" #t))))))

(define (%draw node view)
  (let ([m (hashtable-ref %maps (document:node-attribute node 'map #f) #f)])
    (if m
        (haml (:tuna-map ([id (element-id m view)]
                          ["tracks" (web:attribute-json (list->vector (%map-paths m)))]
                          ["bounds" (web:attribute-json (or (%union (%map-track-bounds m) (%map-point-bounds m)) '#()))]
                          ["points" (web:attribute-json (%map-points m))]
                          ["marker" (web:attribute-json (or (%map-marker m) '#()))]
                          ["camera" (web:attribute-json (%camera-json m))]
                          ["ground" (%map-ground? m)]
                          ["units" (symbol->string (units))])))
        (haml (:span.map-gone "Map gone")))))

(buffers:define-kind %place (content atom) (draw %draw) (keymap keymap))

(define %kind (buffers:kind-name (buffers:constructor-kind %place)))

(define (atom m)
  (%check-map 'map:atom m)
  (%place (list (cons 'map (%map-number m)))))

(define (%map-at-point who view)
  (let* ([b (views:buffer view)]
         [doc (buffers:document b)]
         [p (views:point view)]
         [t (and (< p (document:length doc)) (document:token doc p))])
    (or (and (document:node? t) (document:atom? t) (eq? (document:node-kind t) %kind)
             (hashtable-ref %maps (document:node-attribute t 'map #f) #f))
        (let ([own (filter (lambda (m) (eq? (%map-buffer m) b)) (vector->list (hashtable-values %maps)))])
          (and (= (length own) 1) (car own)))
        (errorf who "no map at point"))))

;; A fitted map's camera differs from page to page, so the zoom starts
;; from what the client that asked for it sees.
(define (%zoom! who step)
  (let* ([m (%map-at-point who (views:command-view who))]
         [from (or (%map-camera m)
                   (eq-hashtable-ref (%map-reports m) (web:current-client) #f)
                   (%map-last-report m))])
    (unless from
      (errorf who "no page has drawn the map yet"))
    (%camera-changed! m
      (vector (vector-ref from 0) (vector-ref from 1) (max 0 (min %max-zoom (+ (vector-ref from 2) step))))
      #f)))

(commands:define-command (zoom-in)
  "Zooms the map at point, or the buffer's only map, in by one level."
  (%zoom! 'map:zoom-in 1))

(commands:define-command (zoom-out)
  "Zooms the map at point, or the buffer's only map, out by one level."
  (%zoom! 'map:zoom-out -1))

(commands:define-command (fit)
  "Fits the map at point, or the buffer's only map, to its tracks and points."
  (%camera-changed! (%map-at-point 'map:fit (views:command-view 'map:fit)) #f #f))

(define (%camera-reported client item)
  (define (field name) (cond [(assoc name item) => cdr] [else #f]))
  (let ([center (field "center")] [zoom (field "zoom")] [by (field "by")] [hand (field "hand")])
    (unless (and (vector? center) (= (vector-length center) 2)
                 (%in? (vector-ref center 0) 180) (%in? (vector-ref center 1) 90)
                 (real? zoom) (<= 0 zoom %max-zoom) (string? by) (boolean? hand))
      (assertion-violation 'map "not a map's camera report" item))
    ;; A page may report a map whose buffer was just killed.
    (cond
      [(hashtable-ref %maps (field "map") #f) =>
       (lambda (m)
         (let ([camera (vector (vector-ref center 0) (vector-ref center 1) zoom)])
           (eq-hashtable-set! (%map-reports m) client camera)
           (%map-last-report-set! m camera)
           (when hand (%camera-changed! m camera by))))])))

(define (%killed b)
  (vector-for-each
    (lambda (m)
      (when (eq? (%map-buffer m) b)
        (for-each web:withdraw! (%map-paths m))
        (hashtable-delete! %maps (%map-number m))))
    (hashtable-values %maps)))

(hooks:add! buffers:killed %killed)
(tables:set! web:input-handlers "map-camera" %camera-reported)
(tables:set! web:stylesheets 'map "map/map.css")
(tables:set! web:scripts 'map "map/map.js")
(keys:bind! keymap "+" zoom-in)
(keys:bind! keymap "-" zoom-out)
(keys:bind! keymap "0" fit)
