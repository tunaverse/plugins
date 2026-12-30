#!tuna
(plugin map)
(import (ask) (buffers) (document) (views) (web) (haml) (keys) (commands) (options) (tables) (hooks) (json))

(define-record-type (%track %make-track %track?)
  (sealed #t)
  (fields bytes bounds))

;; The camera's changes are counted, so a page sees one that puts back a
;; value it already had.
(define-record-type (%map %make-map %map?)
  (sealed #t)
  (fields number buffer
          (mutable paths) (mutable track-bounds)
          (mutable points) (mutable point-bounds) (mutable selected)
          (mutable marker)
          (mutable camera) (mutable changes) (mutable by)
          (mutable ground) (mutable layers) (mutable shown) (mutable titles)
          (mutable last-report) reports))

(define-record-type (%paint %make-paint %paint?)
  (sealed #t)
  (fields hue opacity legend values))

(define-record-type (%layer %make-layer %layer?)
  (sealed #t)
  (fields name label address credit property paints))

(define %grounds '(streets aerial))

;; A map's layers are numbered on its buttons and asked for by number.
(define %layer-keys "123456789")

(hooks:define-hook point-pressed "Called with a map and a point's key when the point is pressed.")

(hooks:define-hook switched "Called with a map after its buttons changed its ground or the layers it shows.")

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
  (let ([m (%make-map %number buffer '() #f '#() #f #f #f #f 0 #f 'streets #f '() '() #f (make-weak-eq-hashtable))])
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

(define (%key? v)
  (or (string? v) (and (integer? v) (exact? v))))

(define (%point? v)
  (and (list? v) (<= 3 (length v) 4) (%in? (car v) 180) (%in? (cadr v) 90) (string? (caddr v))
       (or (null? (cdddr v)) (%key? (cadddr v)))))

(define (set-points! m points)
  (%check-map 'map:set-points! m)
  (unless (and (list? points) (for-all %point? points))
    (assertion-violation 'map:set-points! "not a list of (longitude latitude text) or (longitude latitude text key)" points))
  (let ([coordinates (map (lambda (p) (%coordinates (cons (car p) (cadr p)))) points)])
    (%map-points-set! m (list->vector (map (lambda (c p) (apply vector (vector-ref c 0) (vector-ref c 1) (cddr p)))
                                           coordinates points)))
    (%map-point-bounds-set! m (%bounds coordinates))))

(define (select-point! m key)
  (%check-map 'map:select-point! m)
  (unless (or (not key) (%key? key))
    (assertion-violation 'map:select-point! "not a point's key or #f" key))
  (%map-selected-set! m key))

(define (set-marker! m place)
  (%check-map 'map:set-marker! m)
  (unless (or (not place) (%place? place))
    (assertion-violation 'map:set-marker! "not a (longitude . latitude) or #f" place))
  (%map-marker-set! m (and place (%coordinates place))))

(define (set-ground! m ground)
  (%check-map 'map:set-ground! m)
  (unless (or (not ground) (memq ground %grounds))
    (assertion-violation 'map:set-ground! "not streets, aerial or #f" ground))
  (%map-ground-set! m ground))

(define (ground m)
  (%check-map 'map:ground m)
  (%map-ground m))

(define (paint hue opacity legend values)
  (unless (and (symbol? hue) (real? opacity) (<= 0 opacity 1) (or (not legend) (string? legend))
               (or (not values) (and (list? values) (pair? values) (for-all string? values))))
    (assertion-violation 'map:paint "not a hue, an opacity, a legend or #f, and a list of values or #f"
      hue opacity legend values))
  (%make-paint hue opacity legend values))

(define (layer name label address credit property paints)
  (unless (and (symbol? name) (string? label) (string? address) (string? credit) (string? property)
               (list? paints) (pair? paints) (for-all %paint? paints))
    (assertion-violation 'map:layer "not a name, a label, an address, a credit, a property and paints"
      name label address credit property paints))
  (%make-layer name label address credit property paints))

(define set-layers!
  (case-lambda
    [(m layers) (set-layers! m layers '())]
    [(m layers titles)
     (%check-map 'map:set-layers! m)
     (unless (and (list? layers) (for-all %layer? layers))
       (assertion-violation 'map:set-layers! "not a list of layers map:layer made" layers))
     (unless (and (list? titles) (for-all (lambda (t) (and (pair? t) (symbol? (car t)) (string? (cdr t)))) titles))
       (assertion-violation 'map:set-layers! "not an alist of a button's name and its tooltip" titles))
     (%map-layers-set! m layers)
     (%map-titles-set! m titles)]))

(define (show-layers! m names)
  (%check-map 'map:show-layers! m)
  (unless (and (list? names) (for-all symbol? names))
    (assertion-violation 'map:show-layers! "not a list of names" names))
  (%map-shown-set! m names))

(define (shown-layers m)
  (%check-map 'map:shown-layers m)
  (%map-shown m))

(define (refit! m)
  (%check-map 'map:refit! m)
  (%camera-changed! m #f #f))

(define (%check-switchable who m)
  (%check-map who m)
  (unless (%map-layers m)
    (errorf who "this map has no ground or layers to switch")))

(define (%toggle-layer! m name)
  (%map-shown-set! m (if (memq name (%map-shown m)) (remq name (%map-shown m)) (cons name (%map-shown m)))))

(define (switch-ground! m)
  "Switches M, a map given layers, between streets and photos from above, as its buttons do."
  (%check-switchable 'map:switch-ground! m)
  (%map-ground-set! m (if (eq? (%map-ground m) 'streets) 'aerial 'streets))
  (switched m))

(define (choose-layer! m)
  "Asks for a layer of M, and shows or hides it, as its button does."
  (%check-switchable 'map:choose-layer! m)
  (let ([layers (%map-layers m)])
    (when (null? layers)
      (errorf 'map:choose-layer! "this map has no layers"))
    (%toggle-layer! m
      (ask:multiple-choice "Layer: "
        (map (lambda (layer key) (ask:option (string key) (%layer-label layer) (%layer-name layer)))
          layers (list-head (string->list %layer-keys) (length layers)))))
    (switched m)))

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

(define (%layer-json l)
  (list (cons "name" (symbol->string (%layer-name l)))
        (cons "label" (%layer-label l))
        (cons "address" (%layer-address l))
        (cons "credit" (%layer-credit l))
        (cons "property" (%layer-property l))
        (cons "paints" (list->vector
                         (map (lambda (p)
                                (list (cons "hue" (symbol->string (%paint-hue p)))
                                      (cons "opacity" (%paint-opacity p))
                                      (cons "legend" (or (%paint-legend p) 'null))
                                      (cons "values" (if (%paint-values p) (list->vector (%paint-values p)) 'null))))
                           (%layer-paints l))))))

;; Each button's tooltip ends in its keys.
(define (%titles m)
  (define (title name text keys)
    (cons (symbol->string name)
      (string-append (cond [(assq name (%map-titles m)) => cdr] [else text]) "  " keys)))
  (cons* (title 'streets "Streets" "v") (title 'aerial "Aerial" "v")
    (let loop ([layers (or (%map-layers m) '())] [i 1])
      (if (null? layers)
          '()
          (cons (title (%layer-name (car layers)) (%layer-label (car layers)) (format "l ~a" i))
            (loop (cdr layers) (+ i 1)))))))

(define (%draw node view)
  (let ([m (hashtable-ref %maps (document:node-attribute node 'map #f) #f)])
    (if m
        (haml (:tuna-map ([id (element-id m view)]
                          ["tracks" (web:attribute-json (list->vector (%map-paths m)))]
                          ["bounds" (web:attribute-json (or (%union (%map-track-bounds m) (%map-point-bounds m)) '#()))]
                          ["points" (web:attribute-json (%map-points m))]
                          ["selected" (web:attribute-json (if (%map-selected m) (vector (%map-selected m)) '#()))]
                          ["marker" (web:attribute-json (or (%map-marker m) '#()))]
                          ["camera" (web:attribute-json (%camera-json m))]
                          ["ground" (if (%map-ground m) (symbol->string (%map-ground m)) "")]
                          ["switches" (if (%map-layers m) "yes" "")]
                          ["layers" (web:attribute-json (list->vector (map %layer-json (or (%map-layers m) '()))))]
                          ["shown" (web:attribute-json (list->vector (map symbol->string (%map-shown m))))]
                          ["titles" (web:attribute-json (%titles m))]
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

(commands:define-command (switch-ground)
  "Switches the map at point, or the buffer's only map, between streets and photos from above."
  (switch-ground! (%map-at-point 'map:switch-ground (views:command-view 'map:switch-ground))))

(commands:define-command (toggle-layer)
  "Shows or hides a layer of the map at point, or of the buffer's only map."
  (choose-layer! (%map-at-point 'map:toggle-layer (views:command-view 'map:toggle-layer))))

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

(define (%item-map item)
  (hashtable-ref %maps (cond [(assoc "map" item) => cdr] [else #f]) #f))

(define (%point-pressed client item)
  (let ([m (%item-map item)] [key (cond [(assoc "key" item) => cdr] [else #f])])
    (unless (%key? key)
      (assertion-violation 'map "not a press on a point" item))
    (when m (point-pressed m key))))

(define (%switch client item)
  (let ([m (%item-map item)]
        [ground (cond [(assoc "ground" item) => cdr] [else #f])]
        [name (cond [(assoc "layer" item) => cdr] [else #f])])
    (unless (if ground (member ground '("streets" "aerial")) (string? name))
      (assertion-violation 'map "not a map's switch" item))
    (when m
      (if ground
          (%map-ground-set! m (string->symbol ground))
          (let ([layer (find (lambda (l) (string=? name (symbol->string (%layer-name l)))) (or (%map-layers m) '()))])
            (when layer
              (%toggle-layer! m (%layer-name layer)))))
      (switched m))))

(define (%killed b)
  (vector-for-each
    (lambda (m)
      (when (eq? (%map-buffer m) b)
        (for-each web:withdraw! (%map-paths m))
        (hashtable-delete! %maps (%map-number m))))
    (hashtable-values %maps)))

(hooks:add! buffers:killed %killed)
(tables:set! web:input-handlers "map-camera" %camera-reported)
(tables:set! web:input-handlers "map-point" %point-pressed)
(tables:set! web:input-handlers "map-switch" %switch)
(tables:set! web:stylesheets 'map "map/map.css")
(tables:set! web:scripts 'map "map/map.js")
;; M-x cannot tell a buffer with a map given layers from any other.
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list switch-ground toggle-layer))
(keys:bind! keymap "+" zoom-in)
(keys:bind! keymap "-" zoom-out)
(keys:bind! keymap "0" fit)
(keys:bind! keymap "v" switch-ground)
(keys:bind! keymap "l" toggle-layer)
