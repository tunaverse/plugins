#!tuna
(plugin (houses-test fixtures))
(import (only (json) json->string string->json))

(define (path name) (string-append (getenv "HOME") "/" name))

;; A home as Zillow's search gives it. CHANGES are pairs of a key and a
;; value that replace the home's, or remove it when the value is #f.
(define (home zpid line price . changes)
  (fold-left
    (lambda (home change)
      (let ([rest (remp (lambda (entry) (string=? (car entry) (car change))) home)])
        (if (cdr change) (append rest (list change)) rest)))
    `(("zpid" . ,zpid)
      ("formattedAddress" . (("line1" . ,line) ("line2" . "Spokane, WA 99200") ("city" . "Spokane")
                             ("stateOrProvince" . "WA") ("postalCode" . "99200")))
      ("homeStatus" . (("marketing" . (("status" . "active") ("statusSimplified" . "active")))
                       ("contingencies" . ,(vector))))
      ("geoRegion" . (("latLong" . (("latitude" . 47.5) ("longitude" . -117.5)))))
      ("bedroomCount" . 3.0)
      ("bathroomCount" . 2.0)
      ("livingAreaSquareFeet" . 1500)
      ("lotArea" . (("size" . 6000.0) ("sizeUnits" . "Square Feet")))
      ("homeType" . "singleFamily")
      ("price" . (("filteredPrice" . ,price)))
      ("enrichment" . (("estimate" . (("zestimate" . (("value" . ,(+ price 1000))))
                                      ("restimate" . (("value" . 2000)))))))
      ("composablePrimaryPhoto" .
        (("baseUrls" . ,(vector '(("baseUrl" . "https://photos.example/{photoKey}-small.jpg"))))
         ("photosData" . ,(vector '(("photoKey" . "abc123"))))))
      ("propertyResultRules" . (("brokerNameIfRequired" . "Invented Realty"))))
    changes))

;; VALUE inside objects of one key each, the outermost first.
(define (%under keys value)
  (fold-right (lambda (key value) (list (cons key value))) value keys))

;; The reply of the search: a server-sent event, the full records under _meta
;; and each home's page only in structuredContent.
(define (reply homes total shown)
  (define records
    (list->vector (map (lambda (home) `(("type" . "property") ("result" . ,home))) homes)))
  (define pages
    (list->vector
      (map (lambda (home)
             (%under '("result" "homeDetailsPageUrl")
               (format "https://www.zillow.example/homedetails/~a_zpid/?from=search" (cdr (assoc "zpid" home)))))
        (filter (lambda (home) (assoc "zpid" home)) homes))))
  (define search
    (list (cons "results" records)
          (cons "resultCounts" (list (cons "totalMatchingCount" total) (cons "displayResultsCount" shown)))))
  (define result
    (list (cons "_meta" (%under '("zillow.com/data" "payload" "search" "propertySearchLookupResponse") search))
          (cons "structuredContent" (list (cons "results" pages)))
          (cons "isError" #f)))
  (string-append "event: message\ndata: "
    (json->string (list (cons "jsonrpc" "2.0") (cons "id" 1) (cons "result" result)))
    "\n\n"))

(define (%price home) (cdr (assoc "filteredPrice" (cdr (assoc "price" home)))))

;; What a filter keeps, from the keys a home of the fixtures may carry beside
;; Zillow's: shows, words, views, parking, days and minutes.
(define (%kept? home filter)
  (define (has key) (cond [(assoc key home) => cdr] [else #f]))
  (define (member-of? wanted key) (and (member wanted (vector->list (or (has key) '#()))) #t))
  (define (bound key) (cond [(assoc key (cdr filter)) => cdr] [else #f]))
  (case (car filter)
    [("saleShowOnly") (member-of? (vector-ref (cdr filter) 0) "shows")]
    [("keywords") (member-of? (cdr filter) "words")]
    [("viewTypes") (member-of? (vector-ref (cdr filter) 0) "views")]
    [("parkingSpots") (>= (or (has "parking") 0) (bound "min"))]
    [("daysOnZillow") (let ([days (or (has "days") 5)])
                        (and (>= days (or (bound "min") 0)) (<= days (or (bound "max") days))))]
    [("commuteTimeFilter") (<= (or (has "minutes") 99) (bound "maxCommuteTimeInMinutes"))]
    [else #t]))

;; Answers as Zillow does: the homes in the request's price range that its
;; filters keep, at most CAP of them. PROC sees each range asked for and the
;; filters.
(define (search-service homes cap proc)
  (lambda (body)
    (let* ([arguments (cdr (assoc "arguments" (cdr (assoc "params" (string->json body)))))]
           [filters (cdr (assoc "propertyFiltersRequest" (cdr (assoc "request" arguments))))]
           [prices (cond [(assoc "salePrice" filters) => cdr] [else '()])]
           [lowest (cond [(assoc "min" prices) => cdr] [else #f])]
           [highest (cond [(assoc "max" prices) => cdr] [else #f])]
           [asked (remp (lambda (filter) (member (car filter) '("salePrice" "homeTypes"))) filters)]
           [matching (filter (lambda (home)
                               (and (or (not lowest) (>= (%price home) lowest))
                                    (or (not highest) (<= (%price home) highest))
                                    (for-all (lambda (filter) (%kept? home filter)) asked)))
                       homes)]
           [shown (if (> (length matching) cap) (list-head matching cap) matching)])
      (proc lowest highest asked)
      (values 200 (reply shown (length matching) (length shown))))))

;; The city's services: the flood and zoning layers, each one square west
;; of -117.5 or all around, and PERMITS, each (parcel milliseconds type).
(define (city-service permits)
  (define (square west east properties)
    (list (cons "type" "Feature")
          (cons "properties" properties)
          (cons "geometry"
            (list (cons "type" "Polygon")
                  (cons "coordinates"
                    (vector (vector (vector west 47) (vector east 47) (vector east 48) (vector west 48) (vector west 47))))))))
  (define (layer feature) (list (cons "type" "FeatureCollection") (cons "features" (vector feature))))
  (lambda (url form)
    (define (named? part)
      (let loop ([i 0])
        (and (<= (+ i (string-length part)) (string-length url))
             (or (string=? part (substring url i (+ i (string-length part)))) (loop (+ i 1))))))
    (values 200
      (string->utf8
        (json->string
          (cond
            [(named? "FEMA") (layer (square -118 -117.45 '(("FloodCode" . "AE") ("FloodZone" . "100 Year"))))]
            [(named? "Zoning") (layer (square -118 -117 '(("ZoneCode" . "R1") ("ZoneGen" . "Low Density Residential"))))]
            [else
             (list (cons "features"
                     (list->vector
                       (map (lambda (permit)
                              (list (cons "attributes"
                                      (list (cons "Parcel" (car permit)) (cons "OpenDate" (cadr permit))
                                            (cons "PermitType" (caddr permit))))))
                         permits))))])))))) 

;; One line of a county file: WIDTH columns, those of COLUMNS, pairs of an
;; index and a text, filled.
(define (%row width columns)
  (let ([row (make-vector width "")])
    (for-each (lambda (column) (vector-set! row (car column) (cdr column))) columns)
    (let ([texts (vector->list row)])
      (fold-left (lambda (line text) (string-append line "|" text)) (car texts) (cdr texts)))))

(define (property parcel address unit city . changes)
  (%row 18 (append `((0 . ,parcel) (1 . "R") (2 . ,address) (9 . ,unit) (10 . ,city) (11 . "Active") (15 . "6000")
                     (16 . "SqFt") (17 . "Invented Owner"))
             changes)))

(define (building parcel extension code area . columns)
  (%row 44 (append `((0 . ,parcel) (1 . ,extension) (4 . ,code) (15 . ,area)) columns)))

(define (dwelling parcel . columns)
  (apply building parcel "R01" "DWELL" "1200"
    (append '((5 . "Dwelling") (6 . "Avg") (7 . "G") (9 . "1950") (10 . "1975") (11 . "0") (19 . "46 Ranch")
              (21 . "1.0") (23 . "Full") (26 . "Concrete") (27 . "Gable") (28 . "Comp sh")
              (30 . "Forced hot air-gas") (31 . "None"))
      columns)))

(define (floor parcel name area finished)
  (%row 6 `((0 . ,parcel) (1 . "R01") (2 . ,name) (3 . ,area) (4 . ,finished))))

(define (value parcel year amount)
  (%row 9 `((0 . ,parcel) (1 . ,year) (8 . ,amount))))

(define (charge parcel year kind amount)
  (%row 4 `((0 . ,parcel) (1 . ,year) (2 . ,kind) (3 . ,amount))))

(define (sale parcel date price deed)
  (%row 9 `((0 . ,parcel) (4 . ,price) (5 . ,deed) (7 . ,(string-append date " 00:00:00")))))

(define %crc-table
  (let ([table (make-vector 256)])
    (do ([n 0 (+ n 1)]) ((= n 256) table)
      (let loop ([c n] [k 0])
        (if (= k 8)
            (vector-set! table n c)
            (loop (if (odd? c) (bitwise-xor #xedb88320 (div c 2)) (div c 2)) (+ k 1)))))))

(define (%crc bytes)
  (let loop ([i 0] [c #xffffffff])
    (if (= i (bytevector-length bytes))
        (bitwise-xor c #xffffffff)
        (loop (+ i 1)
              (bitwise-xor (vector-ref %crc-table (bitwise-and (bitwise-xor c (bytevector-u8-ref bytes i)) 255))
                           (div c 256))))))

;; Writes MEMBERS, pairs of a name and a list of lines, as a zip with nothing
;; compressed, so that the tests need no program to make one.
(define (zip! file members)
  (define (number size n)
    (let ([bytes (make-bytevector size)])
      (bytevector-uint-set! bytes 0 n (endianness little) size)
      bytes))
  (define (two n) (number 2 n))
  (define (four n) (number 4 n))
  (define (joined parts)
    (let-values ([(out take) (open-bytevector-output-port)])
      (for-each (lambda (part) (put-bytevector out part)) parts)
      (take)))
  (let loop ([members members] [files '()] [directory '()] [offset 0])
    (if (null? members)
        (let ([directory (joined (reverse directory))]
              [count (length files)])
          (call-with-port (open-file-output-port file (file-options no-fail))
            (lambda (out)
              (put-bytevector out
                (joined (append (reverse files)
                          (list directory (four #x06054b50) (two 0) (two 0) (two count) (two count)
                            (four (bytevector-length directory)) (four offset) (two 0)))))))
          file)
        (let* ([name (string->utf8 (caar members))]
               [data (string->utf8 (apply string-append
                                     (map (lambda (line) (string-append line "\r\n")) (cdar members))))]
               [size (bytevector-length data)]
               ;; method, time, date, checksum, the two sizes and the name's length
               [common (joined (list (two 0) (two 0) (two #x21) (four (%crc data)) (four size) (four size)
                                 (two (bytevector-length name))))]
               [local (joined (list (four #x04034b50) (two 20) (two 0) common (two 0) name data))]
               [entry (joined (list (four #x02014b50) (two 20) (two 20) (two 0) common (two 0) (two 0) (two 0)
                                (two 0) (four 0) (four offset) name))])
          (loop (cdr members) (cons local files) (cons entry directory) (+ offset (bytevector-length local)))))))

;; The county's file of these rows, DATE the day of its data.
(define (feature parcel code description)
  (%row 9 `((0 . ,parcel) (1 . "R01") (2 . "D") (3 . ,code) (4 . ,description))))

(define (county! file date properties buildings floors values charges sales . features)
  (zip! file
    `(("curr_year_info.txt" "2026")
      ("curr_date_info.txt" ,(string-append "x|" date " 00:00:00"))
      ("property_info.txt" ,@properties)
      ("res_impr_info.txt" ,@buildings)
      ("Residential_Parcel_Floor_Information.txt" ,@floors)
      ("value_info.txt" ,@values)
      ("charge_info.txt" ,@charges)
      ("sale_info.txt" ,@sales)
      ("features_info.txt" ,@features))))

;; A county of one home with a detached garage, 12 N Birch Ln, and one
;; without a garage, 20 N Birch Ln.
(define (small-county! file)
  (county! file "2026-12-01"
    (list (property "P1" "12 N BIRCH LN" "" "Spokane") (property "P2" "20 N BIRCH LN" "" "Spokane"))
    (list (dwelling "P1") (building "P1" "R02" "DETGAR" "576") (dwelling "P2"))
    (list (floor "P1" "1st Floor" "1200" "1200") (floor "P2" "1st Floor" "900" "900"))
    (list (value "P1" "2026" "300000") (value "P2" "2026" "250000"))
    '()
    '()))
