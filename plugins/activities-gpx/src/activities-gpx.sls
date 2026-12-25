#!tuna
(plugin activities-gpx)
(import (xml read) (only (datetime) iso8601->instant instant-seconds instant-nanosecond) (tables) (activities store))

(define (%children element name)
  (filter (lambda (c) (and (xml-element? c) (string=? (xml-tag-name c) name))) (xml-element-children element)))

(define (%child element name)
  (let ([found (%children element name)])
    (and (pair? found) (car found))))

(define (%text element)
  (apply string-append (filter string? (xml-element-children element))))

(define (%child-text element name)
  (let ([child (%child element name)])
    (and child (%text child))))

;; string->number also reads Scheme's own notations, such as #x1F, and
;; exact integers of any length.
(define (%number text)
  (and text
       (let ([n (string-length text)])
         (and (< n 40)
              (for-all (lambda (c) (or (char<=? #\0 c #\9) (memv c '(#\+ #\- #\. #\e #\E #\space #\tab #\newline #\return))))
                (string->list text))
              (let ([v (string->number (%trimmed text) 10)])
                (and v (real? v) v))))))

(define (%trimmed text)
  (let loop ([from 0] [to (string-length text)])
    (cond
      [(and (< from to) (char-whitespace? (string-ref text from))) (loop (+ from 1) to)]
      [(and (< from to) (char-whitespace? (string-ref text (- to 1)))) (loop from (- to 1))]
      [else (substring text from to)])))

;; A time with no offset is in UTC, as GPX says all are.
(define (%time text)
  (and text
       (let* ([text (%trimmed text)]
              [instant (or (iso8601->instant text) (iso8601->instant (string-append text "Z")))])
         (and instant (+ (instant-seconds instant) (/ (instant-nanosecond instant) 1000000000))))))

;; Writers put these under prefixes and wrapping elements of their own.
(define (%extension point name)
  (let search ([elements (%children point "extensions")])
    (exists (lambda (e)
              (or (and (string=? (xml-tag-name e) name) (%number (%text e)))
                  (search (filter xml-element? (xml-element-children e)))))
      elements)))

(define (%point point stretch)
  (let ([moment (%time (%child-text point "time"))])
    (and moment
         (list moment
               (%number (xml-attribute-ref point "lat"))
               (%number (xml-attribute-ref point "lon"))
               (%number (%child-text point "ele"))
               (%extension point "hr")
               (%extension point "cad")
               (%extension point "atemp")
               (or (%extension point "power") (%extension point "PowerInWatts"))
               stretch))))

(define %series '(time latitude longitude altitude heart-rate cadence temperature power stretch))

(define (%track track place device)
  (let ([points (let loop ([segments (%children track "trkseg")] [stretch 0] [points '()])
                  (if (null? segments)
                      (reverse points)
                      (loop (cdr segments) (+ stretch 1)
                        (fold-left (lambda (points p)
                                     (let ([point (%point p stretch)])
                                       (if point (cons point points) points)))
                          points (%children (car segments) "trkpt")))))])
    (and (pair? points)
         (let ([start (car (car points))]
               [name (%child-text track "name")]
               [type (%child-text track "type")])
           (append
             `((sport . ,(if type (activities/store:word-sport (%trimmed type)) 'other))
               (start . ,start)
               (place . ,place)
               (series . ,(map (lambda (series i)
                                 (cons series
                                   (list->vector
                                     (map (lambda (p)
                                            (let ([v (list-ref p i)])
                                              (if (and v (eq? series 'time)) (- v start) v)))
                                       points))))
                            %series (iota (length %series)))))
             (if (and name (not (string=? (%trimmed name) ""))) `((name . ,(%trimmed name))) '())
             (if device `((device . ,device)) '()))))))

(define (%read bytes)
  (let* ([root (xml-document-root (read-xml bytes))]
         [tracks (%children root "trk")]
         [device (xml-attribute-ref root "creator")]
         [recordings (filter values (map (lambda (track place) (%track track place device))
                                      tracks (cdr (iota (+ (length tracks) 1)))))])
    (unless (string=? (xml-tag-name root) "gpx") (error 'activities-gpx "not a GPX file"))
    (when (null? recordings) (error 'activities-gpx activities/store:no-times))
    recordings))

(tables:set! activities/store:formats "gpx" (activities/store:file-format %read 1))
