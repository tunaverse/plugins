#!tuna
(plugin map)
(import (ask) (buffers) (document) (views) (web) (haml) (keys) (commands) (options) (tables) (hooks) (json) (ui))

(define-record-type (%track %make-track %track?)
  (sealed #t)
  (fields bytes bounds))

;; The camera's changes are counted, so a page sees one that puts back a
;; value it already had. A camera is #f, which fits everything, a vector of
;; a longitude, a latitude and a zoom, or a vector of the bounds to fit. A
;; pan, its number and a place, is apart from the camera, so that one leaves
;; a fitted map fitted.
(define-record-type (%map %make-map %map?)
  (sealed #t)
  (fields number buffer
          (mutable paths) (mutable track-bounds)
          (mutable stretch-path) (mutable stretch-bounds) (mutable kinds) (mutable brought-out)
          (mutable points) (mutable point-bounds) (mutable selected)
          (mutable marker) (mutable here)
          (mutable camera) (mutable changes) (mutable by) (mutable follows) (mutable pan)
          (mutable ground) (mutable layers) (mutable shown) (mutable titles)
          (mutable gestures) (mutable line-details) (mutable terrain) (mutable buttons)
          (mutable drags) (mutable unfolded)
          (mutable last-report) reports)
  (protocol
    (lambda (new)
      (lambda (number buffer)
        (new number buffer '() #f #f #f '() #f '#() #f #f #f #f #f 0 #f #t '#() 'streets #f '() '() '() '() '() '()
          0 #f #f (make-weak-eq-hashtable))))))

(define-record-type (%stretch %make-stretch %stretch?)
  (sealed #t)
  (fields from to kind coordinates dashed))

(define-record-type (%pin %make-pin %pin?)
  (sealed #t)
  (fields longitude latitude text key name look mark))

(define-record-type (%background %make-background %background?)
  (sealed #t)
  (fields label address credit))

(define-record-type (%paint %make-paint %paint?)
  (sealed #t)
  (fields hue opacity legend values))

(define-record-type (%layer %make-layer %layer?)
  (sealed #t)
  (fields name label address credit property paints))

(define %grounds '(streets aerial))

;; A map's layers are numbered on its buttons and asked for by number.
(define %layer-keys "123456789")

(hooks:define-hook point-pressed
  "Called with a map, a point's key and the posn of the press, or #f, when the point is pressed.")

(hooks:define-hook ground-pressed
  "Called with a map that takes presses, the (longitude . latitude) of a press on its ground, the modifiers held, a list of control, alt, shift and super, the posn of the press, or #f, and the name the background shows at the press, or #f.")

(hooks:define-hook line-pressed
  "Called with a map that takes presses, the from and to of the stretch pressed, the (longitude . latitude) on it, the modifiers held and the posn of the press, or #f.")

(hooks:define-hook menu-asked
  "Called with a map that takes menu, what was pressed with the right button or a finger held still, (point KEY), (line FROM TO) or (ground), the (longitude . latitude) there, the posn of the press and the name the background shows there, or #f.")

(hooks:define-hook moved
  "Called with a map after a page told where its view of it stands, which map:camera then returns.")

(hooks:define-hook point-dragged
  "Called with a map, a point's key and the (longitude . latitude) it was dragged to. The point stays where it was until the plugin sets the points.")

(hooks:define-hook line-dragged
  "Called with a map, the from and to of a stretch and the (longitude . latitude) a new point was pulled out of it to.")

(hooks:define-hook located
  "Called with a map, the (longitude . latitude) of the device and its accuracy in metres, after map:locate!; with #f for both when the device's place could not be had.")

(hooks:define-hook switched
  "Called with a map after its buttons changed its ground, its terrain or the layers it shows.")

(tables:define-table backgrounds
  "Maps a ground's name to a background map:background makes, which a map offers beside streets and aerial.")

(define %main-thread (get-thread-id))

(define (%check-main-thread who)
  (unless (fx= (get-thread-id) %main-thread)
    (assertion-violation who "not on the main thread")))

(define %maps (make-eqv-hashtable))

(define %number 0)

(tables:define-table keymap "Keys on a map.")

(options:define-option units 'metric (lambda (v) (and (memq v '(metric imperial)) #t))
  "What the scale, the distance marks, the contours and the heights of peaks are told in, metric or imperial, read in the view.")

(options:define-option terrain-address "https://s3.amazonaws.com/elevation-tiles-prod/terrarium/{z}/{x}/{y}.png" string?
  "Where the heights that shade a map and draw its contours come from: the address of tiles in the terrarium encoding, with {z}, {x} and {y}.")

(define %max-zoom 22)

(define (%in? x limit)
  (and (real? x) (<= (- limit) x limit)))

(define (%place? v)
  (and (pair? v) (%in? (car v) 180) (%in? (cdr v) 90)))

(define (%round x)
  (/ (round (* (inexact x) 1e7)) 1e7))

(define (%coordinates place)
  (vector (%round (car place)) (%round (cdr place))))

(define (%key? v)
  (or (string? v) (and (integer? v) (exact? v))))

(define (%check-subset who message value allowed)
  (unless (and (list? value) (for-all (lambda (v) (memq v allowed)) value))
    (assertion-violation who message value)))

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
  (let ([m (%make-map %number buffer)])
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
    (for-each web:withdraw! old)))

(define (%point? v)
  (or (%pin? v)
      (and (list? v) (<= 3 (length v) 4) (%in? (car v) 180) (%in? (cadr v) 90) (string? (caddr v))
           (or (null? (cdddr v)) (%key? (cadddr v))))))

(define %looks '(first way last both failed))

(define pin
  (case-lambda
    [(longitude latitude text key) (pin longitude latitude text key #f 'way)]
    [(longitude latitude text key name) (pin longitude latitude text key name 'way)]
    [(longitude latitude text key name look) (pin longitude latitude text key name look (cons longitude latitude))]
    [(longitude latitude text key name look mark)
     (unless (%place? (cons longitude latitude))
       (assertion-violation 'map:pin "not a longitude and a latitude" longitude latitude))
     (unless (string? text) (assertion-violation 'map:pin "not a string" text))
     (unless (%key? key) (assertion-violation 'map:pin "not a point's key" key))
     (unless (or (not name) (string? name)) (assertion-violation 'map:pin "not a name or #f" name))
     (unless (memq look %looks) (assertion-violation 'map:pin "not a look: first, way, last, both or failed" look))
     (unless (%place? mark) (assertion-violation 'map:pin "not a (longitude . latitude) to draw the mark at" mark))
     (%make-pin longitude latitude text key name look mark)]))

;; A page tells a pin from a label by the length of its vector.
(define (%point-vector p coordinate)
  (if (%pin? p)
      (let ([mark (%coordinates (%pin-mark p))])
        ;; Where the mark stands comes first, and the point's own place last,
        ;; where it is another.
        (apply vector (vector-ref mark 0) (vector-ref mark 1) (%pin-text p) (%pin-key p)
          (or (%pin-name p) 'null) (symbol->string (%pin-look p))
          (if (equal? mark coordinate) '() (vector->list coordinate))))
      (apply vector (vector-ref coordinate 0) (vector-ref coordinate 1) (cddr p))))

(define (set-points! m points)
  (%check-map 'map:set-points! m)
  (unless (and (list? points) (for-all %point? points))
    (assertion-violation 'map:set-points!
      "not a list of (longitude latitude text), (longitude latitude text key) or pins map:pin made" points))
  (let ([coordinates (map (lambda (p)
                            (%coordinates (if (%pin? p) (cons (%pin-longitude p) (%pin-latitude p)) (cons (car p) (cadr p)))))
                       points)])
    (%map-points-set! m (list->vector (map %point-vector points coordinates)))
    (%map-point-bounds-set! m (%bounds coordinates))))

(define %states '(waiting failed tail))

(define (%new-stretch who from to kind places dashed)
  (unless (and (or (not from) (%key? from)) (or (not to) (%key? to)))
    (assertion-violation who "not a point's key or #f" from to))
  (unless (or (not kind) (string? kind) (memq kind %states))
    (assertion-violation who "not a kind's name, waiting, failed, tail or #f" kind))
  (unless (and (list? places) (>= (length places) 2) (for-all %place? places))
    (assertion-violation who "not two or more (longitude . latitude)" places))
  (%make-stretch from to kind (map %coordinates places) dashed))

(define (stretch from to kind places)
  (%new-stretch 'map:stretch from to kind places #f))

(define (dashed-stretch from to kind places)
  "Returns a stretch as map:stretch does, drawn dashed in its kind's colour, as one that follows no way."
  (%new-stretch 'map:dashed-stretch from to kind places #t))

(define (%stretch-json s)
  (let ([kind (%stretch-kind s)])
    (list (cons "type" "Feature")
          (cons "properties"
            (list (cons "from" (or (%stretch-from s) 'null))
                  (cons "to" (or (%stretch-to s) 'null))
                  (cons "kind" (if (string? kind) kind 'null))
                  (cons "dashed" (%stretch-dashed s))
                  (cons "state" (if (symbol? kind) (symbol->string kind) 'null))))
          (cons "geometry"
            (list (cons "type" "LineString")
                  (cons "coordinates" (list->vector (%stretch-coordinates s))))))))

(define (set-stretches! m stretches)
  (%check-map 'map:set-stretches! m)
  (unless (and (list? stretches) (for-all %stretch? stretches))
    (assertion-violation 'map:set-stretches! "not a list of stretches map:stretch made" stretches))
  (let ([old (%map-stretch-path m)])
    (%map-stretch-path-set! m
      (and (pair? stretches)
           (web:publish!
             (json->bytevector (list (cons "type" "FeatureCollection")
                                     (cons "features" (list->vector (map %stretch-json stretches)))))
             "application/geo+json" #f)))
    (%map-stretch-bounds-set! m
      (fold-left (lambda (bounds s) (%union bounds (%bounds (%stretch-coordinates s)))) #f stretches))
    (when old (web:withdraw! old))))

(define (set-kinds! m kinds)
  (%check-map 'map:set-kinds! m)
  (unless (and (list? kinds) (for-all (lambda (k) (and (pair? k) (string? (car k)) (symbol? (cdr k)))) kinds))
    (assertion-violation 'map:set-kinds! "not an alist of a kind's name and its hue" kinds))
  (%map-kinds-set! m kinds))

(define (bring-out! m kind)
  (%check-map 'map:bring-out! m)
  (unless (or (not kind) (string? kind))
    (assertion-violation 'map:bring-out! "not a kind's name or #f" kind))
  (%map-brought-out-set! m kind))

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

;; A name no background has is drawn as streets: a saved choice may outlive
;; the line that added its background.
(define (set-ground! m ground)
  (%check-map 'map:set-ground! m)
  (unless (or (not ground) (symbol? ground))
    (assertion-violation 'map:set-ground! "not streets, aerial, a background's name or #f" ground))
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

(define (background label address credit)
  (unless (and (string? label) (string? address) (string? credit))
    (assertion-violation 'map:background "not a label, an address and a credit" label address credit))
  (%make-background label address credit))

(define (%backgrounds)
  (filter (lambda (entry) (%background? (cdr entry))) (tables:entries backgrounds)))

(define %gesture-names '(press drag scroll menu))

(define (set-gestures! m gestures)
  (%check-map 'map:set-gestures! m)
  (%check-subset 'map:set-gestures! "not a list of press, drag, scroll and menu" gestures %gesture-names)
  (%map-gestures-set! m gestures))

(define (set-line-details! m details)
  (%check-map 'map:set-line-details! m)
  (%check-subset 'map:set-line-details! "not a list of arrows and distances" details '(arrows distances))
  (%map-line-details-set! m details))

(define %terrains '(shading contours peaks))

(define (set-terrain! m shown)
  (%check-map 'map:set-terrain! m)
  (%check-subset 'map:set-terrain! "not a list of shading, contours and peaks" shown %terrains)
  (%map-terrain-set! m shown))

(define (terrain m)
  (%check-map 'map:terrain m)
  (%map-terrain m))

(define %button-names '(ground shading contours zoom fit locate))

(define (set-buttons! m buttons)
  (%check-map 'map:set-buttons! m)
  (%check-subset 'map:set-buttons! "not a list of ground, shading, contours, zoom, fit and locate" buttons %button-names)
  (%map-buttons-set! m buttons))

(define (set-follows! m follows?)
  (%check-map 'map:set-follows! m)
  (unless (boolean? follows?)
    (assertion-violation 'map:set-follows! "not a boolean" follows?))
  (%map-follows-set! m follows?))

(define (refit! m)
  (%check-map 'map:refit! m)
  (%camera-changed! m #f #f))

(define (pan-to! m place)
  "Brings PLACE to the middle of each page's view of M that it lies outside of, without zooming."
  (%check-map 'map:pan-to! m)
  (unless (%place? place)
    (assertion-violation 'map:pan-to! "not a (longitude . latitude)" place))
  (let ([last (%map-pan m)])
    (%map-pan-set! m (vector (if (eqv? (vector-length last) 0) 1 (+ (vector-ref last 0) 1))
                       (%round (car place)) (%round (cdr place))))))

(define (fit-places! m places)
  (%check-map 'map:fit-places! m)
  (unless (and (list? places) (pair? places) (for-all %place? places))
    (assertion-violation 'map:fit-places! "not a list of (longitude . latitude) with one at least" places))
  (%camera-changed! m (%bounds (map %coordinates places)) #f))

(define (camera m)
  "Returns the view of M a page last told, a vector of a longitude, a latitude and a zoom, or #f before any has."
  (%check-map 'map:camera m)
  (%map-last-report m))

(define (set-camera! m longitude latitude zoom)
  "Shows the place at LONGITUDE and LATITUDE in the middle of M at ZOOM, from 0 for the world."
  (%check-map 'map:set-camera! m)
  (unless (%place? (cons longitude latitude))
    (assertion-violation 'map:set-camera! "not a longitude and a latitude" longitude latitude))
  (unless (and (real? zoom) (<= 0 zoom %max-zoom))
    (assertion-violation 'map:set-camera! "not a zoom" zoom))
  (%camera-changed! m (vector (%round longitude) (%round latitude) zoom) #f))

(define (%ask-device! who m stays?)
  (%check-map who m)
  (let ([client (web:current-client)])
    (unless client
      (errorf who "no page asked"))
    (web:call-page! client "mapLocate" (list (cons "map" (%map-number m)) (cons "stays" stays?)))))

(define (locate! m)
  "Asks the page of the client whose command runs where its device is, and fits M on it. The hook located says where it is."
  (%ask-device! 'map:locate! m #f))

(define (ask-location! m)
  "Asks as map:locate! does, and leaves M's view where it is."
  (%ask-device! 'map:ask-location! m #t))

(define (%check-switchable who m)
  (%check-map who m)
  (unless (or (%map-layers m) (memq 'ground (%map-buttons m)))
    (errorf who "this map has no ground or layers to switch")))

(define (%toggle-layer! m name)
  (%map-shown-set! m (if (memq name (%map-shown m)) (remq name (%map-shown m)) (cons name (%map-shown m)))))

(define (switch-ground! m)
  "Gives M, a map with buttons for its ground, the ground after the one it has, as v does: streets, aerial, then each background."
  (%check-switchable 'map:switch-ground! m)
  (let* ([grounds (append %grounds (map car (%backgrounds)))]
         [rest (memq (%map-ground m) grounds)])
    (%map-ground-set! m (if (and rest (pair? (cdr rest))) (cadr rest) (car grounds))))
  (switched m))

(define (choose-layer! m)
  "Asks for a layer of M, and shows or hides it, as its button does."
  (%check-switchable 'map:choose-layer! m)
  (let ([layers (or (%map-layers m) '())])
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
           (cond
             [(not camera) (list (cons "fit" #t))]
             [(= (vector-length camera) 4) (list (cons "box" camera))]
             [else (list (cons "center" (vector (vector-ref camera 0) (vector-ref camera 1)))
                         (cons "zoom" (vector-ref camera 2)))]))))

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

(define (%background-json entry)
  (let ([b (cdr entry)])
    (list (cons "name" (symbol->string (car entry)))
          (cons "label" (%background-label b))
          (cons "address" (%background-address b))
          (cons "credit" (%background-credit b)))))

(define (%symbols-json symbols)
  (web:attribute-json (list->vector (map symbol->string symbols))))

;; Each button's tooltip ends in its keys.
(define (%titles m)
  (define (title name text keys)
    (cons (symbol->string name)
      (string-append (cond [(assq name (%map-titles m)) => cdr] [else text]) "  " keys)))
  (cons* (title 'streets "Streets" "v") (title 'aerial "Aerial" "v")
         (title 'shading "Shading of the hills" "h") (title 'contours "Contour lines" "c")
    (let loop ([layers (or (%map-layers m) '())] [i 1])
      (if (null? layers)
          '()
          (cons (title (%layer-name (car layers)) (%layer-label (car layers)) (format "l ~a" i))
            (loop (cdr layers) (+ i 1)))))))

(define (%draw-host m view)
  (haml (:tuna-map ([id (element-id m view)]
                    ["tracks" (web:attribute-json (list->vector (%map-paths m)))]
                    ["stretches" (or (%map-stretch-path m) "")]
                    ["kinds" (web:attribute-json (map (lambda (k) (cons (car k) (symbol->string (cdr k)))) (%map-kinds m)))]
                    ["out" (or (%map-brought-out m) "")]
                    ["bounds" (web:attribute-json (or (%union (%union (%map-track-bounds m) (%map-stretch-bounds m))
                                                        (%map-point-bounds m))
                                                      '#()))]
                    ["points" (web:attribute-json (%map-points m))]
                    ["selected" (web:attribute-json (if (%map-selected m) (vector (%map-selected m)) '#()))]
                    ["marker" (web:attribute-json (or (%map-marker m) '#()))]
                    ["here" (web:attribute-json (or (%map-here m) '#()))]
                    ["camera" (web:attribute-json (%camera-json m))]
                    ["pan" (web:attribute-json (%map-pan m))]
                    ["follows" (if (%map-follows m) "yes" "")]
                    ["ground" (if (%map-ground m) (symbol->string (%map-ground m)) "")]
                    ["backgrounds" (web:attribute-json (list->vector (map %background-json (%backgrounds))))]
                    ["switches" (if (%map-layers m) "yes" "")]
                    ["layers" (web:attribute-json (list->vector (map %layer-json (or (%map-layers m) '()))))]
                    ["shown" (web:attribute-json (list->vector (map symbol->string (%map-shown m))))]
                    ["titles" (web:attribute-json (%titles m))]
                    ["gestures" (%symbols-json (%map-gestures m))]
                    ["details" (%symbols-json (%map-line-details m))]
                    ["terrain" (%symbols-json (%map-terrain m))]
                    ["heights" (terrain-address)]
                    ["buttons" (%symbols-json (%map-buttons m))]
                    ["drags" (%map-drags m)]
                    ["unfolded" (if (%map-unfolded m) "yes" "")]
                    ["units" (symbol->string (units))]))))

(define (%draw-buttons m view)
  (let* ([has? (lambda (button) (memq button (%map-buttons m)))]
         [group (lambda (actions) (ui:draw-actions view actions))]
         [others (append (if (has? 'fit) (list whole) '()) (if (has? 'locate) (list here) '()))])
    (list
      (if (or (%map-layers m) (exists has? '(ground shading contours)))
          (haml (:div.map-group.map-unfold (group (list unfold))))
          (list))
      (haml (:div.map-tools
              (if (has? 'zoom) (haml (:div.map-group.map-zoom (group (list closer farther)))) (list))
              (if (pair? others) (haml (:div.map-group (group others))) (list)))))))

(define (%draw node view)
  (let ([m (hashtable-ref %maps (document:node-attribute node 'map #f) #f)])
    (cond
      [(not m) (haml (:span.map-gone "Map gone"))]
      [(null? (%map-buttons m)) (%draw-host m view)]
      [else (haml (:div.map-frame (%draw-host m view) (%draw-buttons m view)))])))

(buffers:define-kind %place (content atom) (draw %draw) (keymap keymap))

(define %kind (buffers:kind-name (buffers:constructor-kind %place)))

(define (atom m)
  (%check-map 'map:atom m)
  (%place (list (cons 'map (%map-number m)))))

(define (%map-on view p)
  (let* ([doc (buffers:document (views:buffer view))]
         [t (and p (< p (document:length doc)) (document:token doc p))])
    (and (document:node? t) (document:atom? t) (eq? (document:node-kind t) %kind)
         (hashtable-ref %maps (document:node-attribute t 'map #f) #f))))

;; A button drawn over a map is clicked with point anywhere, maybe on another
;; map, so the click says which map it is.
(define (%map-at-point who view)
  (let ([b (views:buffer view)]
        [event (keys:command-event)])
    (or (and (keys:event? event)
             (let ([posn (keys:event-start event)])
               (and (eq? (views:posn-view posn) view) (%map-on view (views:posn-point posn)))))
        (%map-on view (views:point view))
        (let ([own (filter (lambda (m) (eq? (%map-buffer m) b)) (vector->list (hashtable-values %maps)))])
          (and (= (length own) 1) (car own)))
        (errorf who "no map at point"))))

;; A fitted map's camera differs from page to page, so the zoom starts
;; from what the client that asked for it sees.
(define (%camera-seen m)
  (let ([camera (%map-camera m)])
    (or (and (vector? camera) (= (vector-length camera) 3) camera)
        (eq-hashtable-ref (%map-reports m) (web:current-client) #f)
        (%map-last-report m))))

(define (%zoom! who step)
  (let* ([m (%map-at-point who (views:command-view who))]
         [from (%camera-seen m)])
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
  "Fits the map at point, or the buffer's only map, to its tracks, stretches and points."
  (%camera-changed! (%map-at-point 'map:fit (views:command-view 'map:fit)) #f #f))

(commands:define-command (switch-ground)
  "Switches the map at point, or the buffer's only map, between streets and photos from above."
  (switch-ground! (%map-at-point 'map:switch-ground (views:command-view 'map:switch-ground))))

(commands:define-command (toggle-layer)
  "Shows or hides a layer of the map at point, or of the buffer's only map."
  (choose-layer! (%map-at-point 'map:toggle-layer (views:command-view 'map:toggle-layer))))

(define (%toggle-terrain! who name)
  (let ([m (%map-at-point who (views:command-view who))])
    (%map-terrain-set! m (if (memq name (%map-terrain m)) (remq name (%map-terrain m)) (cons name (%map-terrain m))))
    (switched m)))

(commands:define-command (toggle-shading)
  "Shades or stops shading the hills of the map at point, or of the buffer's only map."
  (%toggle-terrain! 'map:toggle-shading 'shading))

(commands:define-command (toggle-contours)
  "Shows or hides the contour lines of the map at point, or of the buffer's only map."
  (%toggle-terrain! 'map:toggle-contours 'contours))

(commands:define-command (toggle-switches)
  "Shows or hides the buttons of the ground, the terrain and the layers, which a narrow map keeps behind one."
  (let ([m (%map-at-point 'map:toggle-switches (views:command-view 'map:toggle-switches))])
    (%map-unfolded-set! m (not (%map-unfolded m)))))

(commands:define-command (locate)
  "Centres the map at point, or the buffer's only map, on where this device is."
  (locate! (%map-at-point 'map:locate (views:command-view 'map:locate))))

(ui:define-action closer (title "Closer") (icon 'add "+") (command zoom-in))
(ui:define-action farther (title "Farther") (icon 'remove "−") (command zoom-out))
(ui:define-action whole (title "The whole map") (icon 'screen-full "□") (command fit))
(ui:define-action here (title "Where this device is") (icon 'location "◎") (command locate))
(ui:define-action unfold (title "The ground, the terrain and the layers") (icon 'layers "Map") (command toggle-switches))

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
           (when hand (%camera-changed! m camera by))
           (moved m)))])))

(define (%item-field item name)
  (cond [(assoc name item) => cdr] [else #f]))

(define (%item-map item)
  (hashtable-ref %maps (%item-field item "map") #f))

(define (%item-place item)
  (let ([v (%item-field item "place")])
    (and (vector? v) (= (vector-length v) 2)
         (let ([place (cons (vector-ref v 0) (vector-ref v 1))])
           (and (%place? place) place)))))

(define (%item-key item name)
  (let ([v (%item-field item name)])
    (cond [(%key? v) v] [else #f])))

(define (%item-modifiers item)
  (let ([held (%item-field item "mods")])
    (if (vector? held)
        (filter (lambda (name) (member (symbol->string name) (vector->list held))) '(control alt shift super))
        '())))

(define (%item-name item)
  (let ([name (%item-field item "name")])
    (and (string? name) name)))

(define (%item-posn item)
  (let ([spot (%item-field item "spot")])
    (and spot (views:item-posn spot))))

(define (%point-pressed client item)
  (let ([m (%item-map item)] [key (%item-field item "key")])
    (unless (%key? key)
      (assertion-violation 'map "not a press on a point" item))
    (when m (point-pressed m key (%item-posn item)))))

(define (%pressed client item)
  (let ([m (%item-map item)] [place (%item-place item)])
    (unless place
      (assertion-violation 'map "not a press on a map" item))
    (when m
      (if (%item-field item "line")
          (line-pressed m (%item-key item "from") (%item-key item "to") place (%item-modifiers item) (%item-posn item))
          (ground-pressed m place (%item-modifiers item) (%item-posn item) (%item-name item))))))

(define (%menu-asked client item)
  (let ([m (%item-map item)] [place (%item-place item)] [key (%item-key item "key")])
    (unless (and place (%item-field item "spot"))
      (assertion-violation 'map "not a press on a map" item))
    (let ([posn (and m (%item-posn item))])
      (when posn
        (menu-asked m
          (cond
            [key (list 'point key)]
            [(%item-field item "line") (list 'line (%item-key item "from") (%item-key item "to"))]
            [else (list 'ground)])
          place posn (%item-name item))))))

;; A drag is counted though no plugin moves anything, so that the next screen
;; differs and the page puts back what it moved.
(define (%dragged client item)
  (let ([m (%item-map item)] [place (%item-place item)] [key (%item-key item "key")])
    (unless (and place (or key (%item-field item "line")))
      (assertion-violation 'map "not a drag on a map" item))
    (when m
      (%map-drags-set! m (+ (%map-drags m) 1))
      (if key
          (point-dragged m key place)
          (line-dragged m (%item-key item "from") (%item-key item "to") place)))))

(define (%location-refusal reason)
  (cond
    [(equal? reason "insecure") "it needs a page served over HTTPS or from localhost"]
    [(equal? reason "denied") "the browser refused it"]
    [(equal? reason "timeout") "the device did not say in time"]
    [else "the device does not know where it is"]))

(define (%device-located client item)
  (let ([m (%item-map item)]
        [refused (%item-field item "error")])
    (if refused
        (begin
          (ask:message (format "No position of this device: ~a" (%location-refusal refused)))
          (when m (located m #f #f)))
        (let ([place (%item-place item)]
              [accuracy (%item-field item "accuracy")])
          (unless (and place (real? accuracy))
            (assertion-violation 'map "not a device's position" item))
          (when m
            (%map-here-set! m (%coordinates place))
            (unless (%item-field item "stays")
              (let ([from (%camera-seen m)])
                (%camera-changed! m
                  (vector (car place) (cdr place) (max 14 (if from (vector-ref from 2) 0)))
                  #f)))
            (located m place accuracy))))))

;; The page's own word of a press it kept from everything else.
(define (%folded client item)
  (let ([m (%item-map item)])
    (when m (%map-unfolded-set! m #f))))

(define (%switch client item)
  (let ([m (%item-map item)]
        [ground (%item-field item "ground")]
        [shown (%item-field item "terrain")]
        [name (%item-field item "layer")])
    (unless (cond
              [ground (member ground (map symbol->string (append %grounds (map car (%backgrounds)))))]
              [shown (member shown '("shading" "contours"))]
              [else (string? name)])
      (assertion-violation 'map "not a map's switch" item))
    (when m
      (cond
        [ground (%map-ground-set! m (string->symbol ground))]
        [shown (let ([name (string->symbol shown)])
                 (%map-terrain-set! m (if (memq name (%map-terrain m)) (remq name (%map-terrain m)) (cons name (%map-terrain m)))))]
        [else
         (let ([layer (find (lambda (l) (string=? name (symbol->string (%layer-name l)))) (or (%map-layers m) '()))])
           (when layer
             (%toggle-layer! m (%layer-name layer))))])
      (switched m))))

(define (%killed b)
  (vector-for-each
    (lambda (m)
      (when (eq? (%map-buffer m) b)
        (for-each web:withdraw! (%map-paths m))
        (when (%map-stretch-path m) (web:withdraw! (%map-stretch-path m)))
        (hashtable-delete! %maps (%map-number m))))
    (hashtable-values %maps)))

(hooks:add! buffers:killed %killed)
(tables:set! web:input-handlers "map-camera" %camera-reported)
(tables:set! web:input-handlers "map-point" %point-pressed)
(tables:set! web:input-handlers "map-switch" %switch)
(tables:set! web:input-handlers "map-fold" %folded)
(tables:set! web:input-handlers "map-press" %pressed)
(tables:set! web:input-handlers "map-drag" %dragged)
(tables:set! web:input-handlers "map-menu" %menu-asked)
(tables:set! web:input-handlers "map-located" %device-located)
(tables:set! web:stylesheets 'map "map/map.css")
(tables:set! web:scripts 'map "map/map.js")
;; M-x cannot tell a buffer with a map given layers from any other.
(for-each (lambda (command) (tables:set! commands:command-modes command '()))
  (list switch-ground toggle-layer toggle-shading toggle-contours toggle-switches locate))
(keys:bind! keymap "+" zoom-in)
(keys:bind! keymap "-" zoom-out)
(keys:bind! keymap "0" fit)
(keys:bind! keymap "v" switch-ground)
(keys:bind! keymap "l" toggle-layer)
(keys:bind! keymap "h" toggle-shading)
(keys:bind! keymap "c" toggle-contours)
(keys:bind! keymap "." locate)
