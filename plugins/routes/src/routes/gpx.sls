(library (routes gpx)
  (export read-gpx gpx-name gpx-notes gpx-type gpx-line gpx-waypoints gpx-text)
  (import (chezscheme) (xml read))

  (define-record-type (%gpx %make-gpx gpx?)
    (sealed #t)
    ;; The line is a list of #(longitude latitude height), +nan.0 for none;
    ;; each waypoint is #(longitude latitude name note).
    (fields (immutable name gpx-name) (immutable notes gpx-notes) (immutable type gpx-type)
            (immutable line gpx-line) (immutable waypoints gpx-waypoints)))

  (define (%children element name)
    (filter (lambda (c) (and (xml-element? c) (string=? (xml-tag-name c) name))) (xml-element-children element)))

  (define (%child element name)
    (let ([found (%children element name)])
      (and (pair? found) (car found))))

  (define (%trimmed text)
    (let loop ([from 0] [to (string-length text)])
      (cond
        [(and (< from to) (char-whitespace? (string-ref text from))) (loop (+ from 1) to)]
        [(and (< from to) (char-whitespace? (string-ref text (- to 1)))) (loop from (- to 1))]
        [else (substring text from to)])))

  (define (%child-text element name)
    (let ([child (and element (%child element name))])
      (and child
           (let ([text (%trimmed (apply string-append (filter string? (xml-element-children child))))])
             (and (not (string=? text "")) text)))))

  ;; string->number also reads Scheme's own notations, and exact integers of
  ;; any length.
  (define (%number text)
    (and text
         (< (string-length text) 40)
         (for-all (lambda (c) (or (char<=? #\0 c #\9) (memv c '(#\+ #\- #\. #\e #\E)))) (string->list text))
         (let ([v (string->number text 10)])
           (and v (real? v) (inexact v)))))

  (define (%position element)
    (let ([lat (%number (xml-attribute-ref element "lat"))]
          [lon (%number (xml-attribute-ref element "lon"))])
      (and lat lon (<= -90 lat 90) (<= -180 lon 180) (cons lon lat))))

  ;; A recorder that lost its height writes such as -9999, which is worse
  ;; than none.
  (define (%height element)
    (let ([height (%number (%child-text element "ele"))])
      (if (and height (<= -500 height 9000)) height +nan.0)))

  (define (%point element)
    (let ([at (%position element)])
      (and at (vector (car at) (cdr at) (%height element)))))

  (define (%waypoint element)
    (let ([at (%position element)])
      (and at (vector (car at) (cdr at) (%child-text element "name")
                (or (%child-text element "desc") (%child-text element "cmt"))))))

  (define (read-gpx bytes)
    "Returns what the GPX file BYTES holds: its tracks as one line, or its routes when it has no track, and its waypoints."
    (let* ([root (xml-document-root (read-xml bytes))]
           [tracks (%children root "trk")]
           [routes (%children root "rte")]
           [metadata (%child root "metadata")]
           [first (cond [(pair? tracks) (car tracks)] [(pair? routes) (car routes)] [else #f])]
           [line (filter values
                   (map %point
                     (if (pair? tracks)
                         (apply append (map (lambda (s) (%children s "trkpt"))
                                         (apply append (map (lambda (t) (%children t "trkseg")) tracks))))
                         (apply append (map (lambda (r) (%children r "rtept")) routes)))))]
           [named (if (pair? tracks)
                      '()
                      (filter (lambda (w) (vector-ref w 2))
                        (filter values (map %waypoint (apply append (map (lambda (r) (%children r "rtept")) routes))))))])
      (unless (string=? (xml-tag-name root) "gpx") (errorf 'routes:import-gpx! "not a GPX file"))
      (let ([waypoints (append (filter values (map %waypoint (%children root "wpt"))) named)])
        (when (and (null? line) (null? waypoints))
          (errorf 'routes:import-gpx! "the file holds no line and no points"))
        (%make-gpx (or (%child-text metadata "name") (%child-text first "name"))
          (or (%child-text metadata "desc") (%child-text first "desc"))
          (%child-text first "type")
          line waypoints))))

  (define (%escaped text)
    (let-values ([(out take) (open-string-output-port)])
      (string-for-each
        (lambda (c)
          (case c
            [(#\&) (put-string out "&amp;")]
            [(#\<) (put-string out "&lt;")]
            [(#\>) (put-string out "&gt;")]
            [(#\") (put-string out "&quot;")]
            [(#\tab #\newline) (put-char out c)]
            ;; XML holds no other control character.
            [else (unless (char<? c #\space) (put-char out c))]))
        text)
      (take)))

  (define (%element out name text)
    (when text (format out "<~a>~a</~a>" name (%escaped text) name)))

  (define (%write-point out tag point name note)
    (format out "<~a lat=\"~,6f\" lon=\"~,6f\">" tag (vector-ref point 1) (vector-ref point 0))
    (when (and (> (vector-length point) 2) (not (flnan? (vector-ref point 2))))
      (format out "<ele>~,2f</ele>" (vector-ref point 2)))
    (%element out "name" name)
    (%element out "desc" note)
    (format out "</~a>\n" tag))

  (define (gpx-text name notes type line waypoints as)
    "Returns a GPX file of LINE, a list of #(longitude latitude height), as a track, or as a route when AS is route, with WAYPOINTS, each #(longitude latitude name note)."
    (let-values ([(out take) (open-string-output-port)])
      (put-string out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<gpx version=\"1.1\" creator=\"Tuna\" xmlns=\"http://www.topografix.com/GPX/1/1\">\n<metadata>")
      (%element out "name" name)
      (%element out "desc" notes)
      (put-string out "</metadata>\n")
      (for-each (lambda (w) (%write-point out "wpt" (vector (vector-ref w 0) (vector-ref w 1)) (vector-ref w 2) (vector-ref w 3)))
        waypoints)
      (let ([route? (eq? as 'route)])
        (put-string out (if route? "<rte>" "<trk>"))
        (%element out "name" name)
        (%element out "type" type)
        (unless route? (put-string out "<trkseg>"))
        (put-string out "\n")
        (for-each (lambda (p) (%write-point out (if route? "rtept" "trkpt") p #f #f)) line)
        (put-string out (if route? "</rte>\n</gpx>\n" "</trkseg></trk>\n</gpx>\n")))
      (take))))
