#!tuna
(plugin (houses city))
(import (options) (plugins) (only (plugins files) make-folders!) (only (json) string->json json-error?)
        (only (libcurl) make-http-client http-client-close! http-request http-options
              http-response-status http-response-body http-error?))

(options:define-option services "https://services.arcgis.com/3PDwyTturHqnGCu0/arcgis/rest/services" string?
  "The address the City of Spokane's public map services are asked at.")

(define %layers
  '((flood "FEMA_Flood_Zone/FeatureServer/3" "FloodCode,FloodZone")
    (zoning "Zoning/FeatureServer/5" "ZoneCode,ZoneDesc,ZoneGen")))

(define %permit-types '("Electrical" "Roofing Siding Window" "Mechanical" "Plumbing"))

(define (%unexpected detail)
  (errorf 'houses/city "the city's reply is not the shape expected (~a)" detail))

(define (%url-encode text)
  (let-values ([(out take) (open-string-output-port)])
    (vector-for-each
      (lambda (byte)
        (let ([c (integer->char byte)])
          (if (or (and (< byte 128) (or (char-alphabetic? c) (char-numeric? c))) (memv c '(#\- #\. #\_ #\~)))
              (put-char out c)
              (begin
                (put-char out #\%)
                (when (< byte 16) (put-char out #\0))
                (put-string out (string-upcase (number->string byte 16)))))))
      (let ([bytes (string->utf8 text)])
        (let ([v (make-vector (bytevector-length bytes))])
          (do ([i 0 (+ i 1)]) ((= i (vector-length v)) v)
            (vector-set! v i (bytevector-u8-ref bytes i))))))
    (take)))

(define (%form pairs)
  (fold-left
    (lambda (form pair)
      (let ([one (string-append (car pair) "=" (%url-encode (cdr pair)))])
        (if (string=? form "") one (string-append form "&" one))))
    "" pairs))

(define (send url form)
  "Sends FORM, an alist of names and texts, to the city's service at URL and returns the HTTP status and the reply's bytes."
  (sleep (make-time 'time-duration 500000000 0))
  (let ([client (make-http-client)])
    (dynamic-wind
      void
      (lambda ()
        (guard (c [(http-error? c)
                   (errorf 'houses/city "the city could not be reached: ~a" (condition-message c))])
          (let ([response (http-request client "POST" url
                            '(("Content-Type" . "application/x-www-form-urlencoded") ("User-Agent" . "Tuna"))
                            (string->utf8 (%form form))
                            (http-options [timeout 120000]))])
            (values (http-response-status response) (http-response-body response)))))
      (lambda () (http-client-close! client)))))

(define (%ref object key)
  (and (pair? object) (cond [(assoc key object) => cdr] [else #f])))

(define (%read bytes)
  (guard (c [(json-error? c) (%unexpected "it is not JSON")])
    (string->json (utf8->string bytes))))

;; ArcGIS answers an error with HTTP 200 and an error object.
(define (%query layer form)
  (let-values ([(status bytes) (send (string-append (services) "/" layer "/query") form)])
    (unless (= status 200) (errorf 'houses/city "the city refused (HTTP ~a)" status))
    (let ([reply (%read bytes)])
      (when (%ref reply "error")
        (errorf 'houses/city "the city refused: ~a" (or (%ref (%ref reply "error") "message") "no reason given")))
      (unless (vector? (%ref reply "features")) (%unexpected "it holds no features"))
      (values reply bytes))))

(define (layer-file name)
  "Returns where the copy of the city's layer NAME, flood or zoning, is kept, as GeoJSON."
  (string-append (plugins:data-folder) "/houses/" (symbol->string name) ".geojson"))

(define (fetch-layer! name)
  "Fetches the whole of the city's layer NAME, flood or zoning, and keeps a copy."
  (let ([layer (cdr (assq name %layers))] [file (layer-file name)])
    (let-values ([(reply bytes)
                  (%query (car layer)
                    `(("where" . "1=1") ("outFields" . ,(cadr layer)) ("outSR" . "4326")
                      ("maxAllowableOffset" . "0.0001") ("geometryPrecision" . "5") ("f" . "geojson")))])
      (when (%ref (%ref reply "properties") "exceededTransferLimit")
        (%unexpected "a layer is larger than one reply holds"))
      (make-folders! (path-parent file) #o700)
      (let ([part (string-append file ".part")])
        (call-with-port (open-file-output-port part (file-options no-fail))
          (lambda (out) (put-bytevector out bytes)))
        (rename-file part file)))))

(define (%date milliseconds)
  (and (integer? milliseconds)
       (let ([date (time-utc->date (make-time 'time-utc 0 (div (exact (round milliseconds)) 1000)) 0)])
         (format "~a-~2,'0d-~2,'0d" (date-year date) (date-month date) (date-day date)))))

(define (%groups items size)
  (if (null? items)
      '()
      (let ([n (min size (length items))])
        (cons (list-head items n) (%groups (list-tail items n) size)))))

(define (%quoted texts)
  (fold-left
    (lambda (list text)
      (let ([quoted (string-append "'" text "'")])
        (if (string=? list "") quoted (string-append list "," quoted))))
    "" texts))

(define (permits parcels)
  "Returns the electrical, roofing, heating and plumbing permits the city holds for PARCELS, each a list of (parcel date type category status notes)."
  (apply append
    (map (lambda (group)
           (let loop ([offset 0])
             (let-values ([(reply bytes)
                           (%query "Permit/FeatureServer/3"
                             `(("where" . ,(format "Parcel IN (~a) AND PermitType IN (~a)" (%quoted group) (%quoted %permit-types)))
                               ("outFields" . "Parcel,PermitType,PermitCat,OpenDate,Status,Notes")
                               ("returnGeometry" . "false") ("orderByFields" . "OBJECTID")
                               ("resultOffset" . ,(number->string offset)) ("f" . "json")))])
               (let* ([features (vector->list (%ref reply "features"))]
                      [found (map (lambda (feature)
                                    (let ([a (%ref feature "attributes")])
                                      (define (text key) (let ([v (%ref a key)]) (and (string? v) v)))
                                      (list (text "Parcel") (%date (%ref a "OpenDate")) (or (text "PermitType") "Permit")
                                        (text "PermitCat") (text "Status") (text "Notes"))))
                                  features)])
                 (if (%ref reply "exceededTransferLimit")
                     (append found (loop (+ offset (length features))))
                     found)))))
         (%groups parcels 100))))

;; A ring's points, and even-odd over every ring of a polygon, so a hole is
;; outside it.
(define (%inside? rings x y)
  (let ([inside? #f])
    (vector-for-each
      (lambda (ring)
        (let ([n (vector-length ring)])
          (do ([i 0 (+ i 1)] [j (- n 1) i]) ((= i n))
            (let* ([a (vector-ref ring i)] [b (vector-ref ring j)]
                   [ax (vector-ref a 0)] [ay (vector-ref a 1)] [bx (vector-ref b 0)] [by (vector-ref b 1)])
              (when (and (not (eq? (> ay y) (> by y)))
                         (< x (+ ax (/ (* (- bx ax) (- y ay)) (- by ay)))))
                (set! inside? (not inside?)))))))
      rings)
    inside?))

(define (layer name)
  "Returns a procedure of a longitude and a latitude that gives the properties of the shape of the copy of layer NAME there, an alist, or #f when none is there. Returns #f without a copy."
  (let ([file (layer-file name)])
    (and (file-exists? file)
         (let* ([shapes (%ref (%read (call-with-port (open-file-input-port file) get-bytevector-all)) "features")]
                [polygons
                 (apply append
                   (map (lambda (feature)
                          (let* ([geometry (%ref feature "geometry")]
                                 [coordinates (%ref geometry "coordinates")]
                                 [properties (%ref feature "properties")])
                            (map (lambda (rings) (cons rings properties))
                              (cond
                                [(not coordinates) '()]
                                [(equal? (%ref geometry "type") "Polygon") (list coordinates)]
                                [else (vector->list coordinates)]))))
                     (if (vector? shapes) (vector->list shapes) '())))])
           (lambda (longitude latitude)
             (cond
               [(find (lambda (polygon) (%inside? (car polygon) longitude latitude)) polygons) => cdr]
               [else #f]))))))
