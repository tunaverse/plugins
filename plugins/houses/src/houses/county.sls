#!tuna
(plugin (houses county))
(import (options) (plugins) (sqlite) (houses helpers)
        (only (plugins files) make-folders!)
        (only (process) spawn-process process-options process-stdout process-wait process-kill!
              exit-status-success? exit-status-code)
        (only (libcurl) make-http-client http-client-close! call-with-http-response http-options
              http-response-status http-response-header http-error?))

(options:define-option download-address
  "https://spokanecounty.maps.arcgis.com/sharing/rest/content/items/daae3a5c7d31471184f4013015b90c14/data"
  string?
  "The address the county's bulk parcel file is downloaded from.")

;; garage is none, attached, detached or both, and fireplace, patio, deck and
;; porch are yes or no. #f anywhere else is a thing the county does not say.
;; sales is a list of (date price deed), the latest first.
(define-record-type (facts %make-facts facts?)
  (sealed #t)
  (fields parcel garage attached-area detached-area other built effective-year remodeled finished
          basement basement-finished heating cooling roof foundation quality condition stories
          house-type lot assessed tax sales fireplace patio deck porch bedrooms baths kitchens))

;; The county's file is made again whenever its tables change.
(define %version 2)

(define (%folder) (string-append (plugins:data-folder) "/houses"))

(define (%file) (string-append (%folder) "/county.sqlite"))

(define (ready?)
  (and (file-exists? (%file))
       (let ([db (sqlite-open (%file) (sqlite-open-options read-only))])
         (dynamic-wind
           void
           (lambda () (= %version (sqlite-value db "pragma user_version")))
           (lambda () (sqlite-close db))))))

(define (%delete! path)
  (when (file-exists? path) (delete-file path)))

(define (%words text)
  (let-values ([(out take) (open-string-output-port)])
    (let ([words '()])
      (define (end!)
        (let ([word (take)])
          (unless (string=? word "") (set! words (cons word words)))))
      (string-for-each
        (lambda (c)
          (cond
            [(or (char-whitespace? c) (char=? c #\,)) (end!)]
            [(char=? c #\#) (end!) (set! words (cons "#" words))]
            [(not (char=? c #\.)) (put-char out (char-upcase c))]))
        text)
      (end!)
      (reverse words))))

(define %suffixes
  '(("AVENUE" . "AVE") ("AV" . "AVE") ("STREET" . "ST") ("DRIVE" . "DR") ("ROAD" . "RD") ("LANE" . "LN")
    ("COURT" . "CT") ("CRT" . "CT") ("PLACE" . "PL") ("CIRCLE" . "CIR") ("BOULEVARD" . "BLVD")
    ("HIGHWAY" . "HWY") ("PARKWAY" . "PKWY") ("TERRACE" . "TER") ("TRAIL" . "TRL")))

(define %directions '(("NORTH" . "N") ("SOUTH" . "S") ("EAST" . "E") ("WEST" . "W")))

(define %unit-words '("#" "UNIT" "APT" "STE" "SPC" "BLDG"))

(define (%replaced word table)
  (cond [(assoc word table) => cdr] [else word]))

;; A direction is replaced only where a name follows it, and only in an
;; address long enough to hold a number, a direction, a name and a suffix,
;; so that North Street keeps its name.
(define (%street words)
  (let* ([n (length words)]
         [words (if (>= n 4)
                    (cons* (car words) (%replaced (cadr words) %directions) (cddr words))
                    words)]
         [words (if (>= n 3)
                    (let ([back (reverse words)])
                      (reverse (cons (%replaced (car back) %suffixes) (cdr back))))
                    words)])
    (if (null? words)
        ""
        (fold-left (lambda (street word) (string-append street " " word)) (car words) (cdr words)))))

(define (%joined words)
  (apply string-append (remove "#" words)))

(define %address-key
  (case-lambda
    [(line)
     (let loop ([words (%words line)] [before '()] [n 0])
       (cond
         [(null? words) (values (%street (reverse before)) "")]
         [(and (>= n 2) (member (car words) %unit-words))
          (values (%street (reverse before)) (%joined (cdr words)))]
         [else (loop (cdr words) (cons (car words) before) (+ n 1))]))]
    ;; The county gives the unit in a column of its own and repeats it at
    ;; the end of the address.
    [(line unit)
     (let ([unit (%joined (%words unit))])
       (if (string=? unit "")
           (%address-key line)
           (let* ([back (reverse (%words line))]
                  [back (if (and (pair? back) (string=? (car back) unit)) (cdr back) back)]
                  [back (if (and (pair? back) (member (car back) %unit-words)) (cdr back) back)])
             (values (%street (reverse back)) unit))))]))

(define (%trimmed s start end)
  (define (blank? i) (memv (string-ref s i) '(#\space #\tab #\return)))
  (let* ([start (let loop ([i start]) (if (and (< i end) (blank? i)) (loop (+ i 1)) i))]
         [end (let loop ([i end]) (if (and (> i start) (blank? (- i 1))) (loop (- i 1)) i))])
    (substring s start end)))

(define (%fields line)
  (let loop ([i 0] [start 0] [fields '()])
    (cond
      [(= i (string-length line)) (list->vector (reverse (cons (%trimmed line start i) fields)))]
      [(char=? (string-ref line i) #\|) (loop (+ i 1) (+ i 1) (cons (%trimmed line start i) fields))]
      [else (loop (+ i 1) start fields)])))

;; unzip writes one member to a pipe, so none of the large files is held
;; whole in memory or on disk.
(define (%for-each-row zip member least proc)
  (let* ([unzip (spawn-process "unzip" (list "-p" zip member) (process-options [stdin 'null] [stderr 'null]))]
         [in (transcoded-port (process-stdout unzip) (make-transcoder (latin-1-codec) (eol-style none)))])
    (dynamic-wind
      void
      (lambda ()
        (let loop ()
          (let ([line (get-line in)])
            (unless (eof-object? line)
              (let ([fields (%fields line)])
                (when (>= (vector-length fields) least) (proc fields)))
              (loop))))
        (let ([status (process-wait unzip)])
          (unless (exit-status-success? status)
            (errorf 'houses/county "unzip could not read ~a from the county file (exit ~a)"
              member (exit-status-code status)))))
      (lambda ()
        (process-kill! unzip)
        (close-port in)))))

(define (%number text)
  (let ([n (string->number text 10)])
    (and n (real? n) (exact (round n)))))

(define (%year text)
  (let ([n (%number text)])
    (and n (> n 0) n)))

;; The county writes one story both as 1 and as 1.0.
(define (%stories text)
  (let ([n (string->number text 10)])
    (and n (real? n) (> n 0) (inexact n))))

(define (%text text)
  (and (not (string=? text "")) text))

(define (%dwelling? code)
  (or (string=? code "DWELL") (string=? code "MHOME")))

(define (%lot area unit)
  (let ([n (string->number area 10)])
    (and n (real? n) (> n 0)
         (exact (round (if (string=? unit "Acre(s)") (* n 43560) n))))))

(define %tables
  "create table address (parcel text primary key, street text not null, unit text not null, city text not null,
     lot integer) strict;
   create table improvement (parcel text not null, extension text not null, code text not null, description text,
     area integer, quality text, condition text, built integer, effective integer, remodeled integer, stories real,
     house_type text, basement text, foundation text, roof text, heating text, cooling text, bedrooms integer,
     two_fixture integer, three_fixture integer, four_fixture integer, kitchens integer) strict;
   create table feature (parcel text not null, code text not null, description text) strict;
   create table floor (parcel text not null, extension text not null, floor text not null, area integer,
     finished integer) strict;
   create table money (parcel text primary key, assessed integer, tax real) strict;
   create table sale (parcel text not null, date text not null, price integer, deed text) strict;
   create table meta (as_of text) strict;")

(define %indexes
  "create index address_street on address (street, city);
   create index improvement_parcel on improvement (parcel);
   create index floor_parcel on floor (parcel);
   create index feature_parcel on feature (parcel);
   create index sale_parcel on sale (parcel);")

(define (%call-with-statement db sql proc)
  (let ([statement (sqlite-prepare db sql)])
    (dynamic-wind
      void
      (lambda ()
        (proc (lambda arguments
                (apply sqlite-bind! statement arguments)
                (sqlite-step statement)
                (sqlite-reset! statement))))
      (lambda () (sqlite-finalize statement)))))

;; Owner names stand in other files of the download, which are never read.
(define (%load! db zip progress)
  (define year #f)
  (define addresses (make-hashtable string-hash string=?))
  (define dwellings (make-hashtable string-hash string=?))
  (define assessed (make-hashtable string-hash string=?))
  (define taxes (make-hashtable string-hash string=?))
  (define (read! member least proc)
    (progress member)
    (%for-each-row zip member least proc))
  (sqlite-execute-script db %tables)
  (read! "curr_year_info.txt" 1
    (lambda (row) (unless year (set! year (vector-ref row 0)))))
  (read! "curr_date_info.txt" 2
    (lambda (row)
      (let ([at (vector-ref row 1)])
        (sqlite-execute db "insert into meta values (?)" (substring at 0 (min 10 (string-length at)))))))
  (read! "property_info.txt" 17
    (lambda (row)
      (when (and (string=? (vector-ref row 1) "R") (string=? (vector-ref row 11) "Active"))
        (hashtable-set! addresses (vector-ref row 0)
          (vector (vector-ref row 2) (vector-ref row 9) (vector-ref row 10)
                  (%lot (vector-ref row 15) (vector-ref row 16)))))))
  (%call-with-statement db
    "insert into improvement values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    (lambda (insert!)
      (read! "res_impr_info.txt" 17
        (lambda (row)
          (let ([parcel (vector-ref row 0)] [code (vector-ref row 4)])
            (when (hashtable-contains? addresses parcel)
              (if (and (%dwelling? code) (>= (vector-length row) 32))
                  (begin
                    (hashtable-set! dwellings parcel #t)
                    (insert! parcel (vector-ref row 1) code (%text (vector-ref row 5)) (%number (vector-ref row 15))
                      (%text (vector-ref row 6)) (%text (vector-ref row 7)) (%year (vector-ref row 9))
                      (%year (vector-ref row 10)) (%year (vector-ref row 11)) (%stories (vector-ref row 21))
                      (%text (vector-ref row 19)) (%text (vector-ref row 23)) (%text (vector-ref row 26))
                      (let ([type (vector-ref row 27)] [material (vector-ref row 28)])
                        (cond
                          [(string=? type "") (%text material)]
                          [(string=? material "") type]
                          [else (string-append type ", " material)]))
                      (%text (vector-ref row 30)) (%text (vector-ref row 31))
                      (and (> (vector-length row) 41) (%number (vector-ref row 33)))
                      (and (> (vector-length row) 41) (%number (vector-ref row 38)))
                      (and (> (vector-length row) 41) (%number (vector-ref row 39)))
                      (and (> (vector-length row) 41) (%number (vector-ref row 40)))
                      (and (> (vector-length row) 41) (%number (vector-ref row 41)))))
                  (insert! parcel (vector-ref row 1) code (%text (vector-ref row 5)) (%number (vector-ref row 15))
                    #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f))))))))
  (%call-with-statement db "insert or replace into address values (?, ?, ?, ?, ?)"
    (lambda (insert!)
      (vector-for-each
        (lambda (parcel)
          (let ([a (hashtable-ref addresses parcel #f)])
            (let-values ([(street unit) (%address-key (vector-ref a 0) (vector-ref a 1))])
              (insert! parcel street unit (string-upcase (vector-ref a 2)) (vector-ref a 3)))))
        (hashtable-keys dwellings))))
  (%call-with-statement db "insert into floor values (?, ?, ?, ?, ?)"
    (lambda (insert!)
      (read! "Residential_Parcel_Floor_Information.txt" 5
        (lambda (row)
          (when (hashtable-contains? dwellings (vector-ref row 0))
            (insert! (vector-ref row 0) (vector-ref row 1) (vector-ref row 2) (%number (vector-ref row 3))
              (%number (vector-ref row 4))))))))
  (%call-with-statement db "insert into feature values (?, ?, ?)"
    (lambda (insert!)
      (read! "features_info.txt" 5
        (lambda (row)
          (when (hashtable-contains? dwellings (vector-ref row 0))
            (insert! (vector-ref row 0) (vector-ref row 3) (%text (vector-ref row 4))))))))
  (read! "value_info.txt" 9
    (lambda (row)
      (let ([parcel (vector-ref row 0)] [value (%number (vector-ref row 8))])
        (when (and value (equal? (vector-ref row 1) year) (hashtable-contains? dwellings parcel))
          (hashtable-update! assessed parcel (lambda (sum) (+ sum value)) 0)))))
  (read! "charge_info.txt" 4
    (lambda (row)
      (let ([parcel (vector-ref row 0)] [amount (string->number (vector-ref row 3) 10)])
        (when (and amount (equal? (vector-ref row 1) year) (hashtable-contains? dwellings parcel)
                   (contains? (vector-ref row 2) "Principal"))
          (hashtable-update! taxes parcel (lambda (sum) (+ sum (inexact amount))) 0.0)))))
  (%call-with-statement db "insert into money values (?, ?, ?)"
    (lambda (insert!)
      (vector-for-each
        (lambda (parcel)
          (insert! parcel (hashtable-ref assessed parcel #f) (hashtable-ref taxes parcel #f)))
        (hashtable-keys dwellings))))
  (%call-with-statement db "insert into sale values (?, ?, ?, ?)"
    (lambda (insert!)
      (read! "sale_info.txt" 8
        (lambda (row)
          (let ([date (vector-ref row 7)])
            (when (and (hashtable-contains? dwellings (vector-ref row 0)) (>= (string-length date) 10))
              (insert! (vector-ref row 0) (substring date 0 10) (%number (vector-ref row 4))
                (%text (vector-ref row 5)))))))))
  (when (or (= 0 (hashtable-size dwellings)) (= 0 (hashtable-size assessed)))
    (errorf 'houses/county "the county file holds no homes; its shape is not the one expected"))
  (progress "indexes")
  (sqlite-execute-script db %indexes)
  (sqlite-execute db "delete from improvement where parcel not in (select parcel from address)"))

(define build!
  (case-lambda
    [(zip) (build! zip (lambda (member) (void)))]
    [(zip progress)
     "Builds the county database from the bulk file at ZIP, calling PROGRESS with the name of each part as it starts. The database in use is replaced only when the new one is whole."
     (let ([new (string-append (%file) ".new")])
       (make-folders! (%folder))
       (%delete! new)
       (dynamic-wind
         void
         (lambda ()
           (let ([db (sqlite-open new)])
             (dynamic-wind
               void
               (lambda ()
                 ;; A journal left by a killed build would be played into the
                 ;; next one, which a half-built file has no use for.
                 (sqlite-execute db "pragma journal_mode = off")
                 (sqlite-call-with-transaction db (lambda () (%load! db zip progress)))
                 (sqlite-execute db (format "pragma user_version = ~a" %version)))
               (lambda () (sqlite-close db))))
           (rename-file new (%file)))
         (lambda () (%delete! new))))]))

(define (%download! path progress)
  (let ([client (make-http-client)])
    (dynamic-wind
      void
      (lambda ()
        (guard (c [(http-error? c)
                   (errorf 'houses/county "the county file could not be downloaded: ~a" (condition-message c))])
          (call-with-http-response client "GET" (download-address) '(("User-Agent" . "Tuna")) #f (http-options [idle-timeout 60000])
            (lambda (response port)
              (unless (= 200 (http-response-status response))
                (errorf 'houses/county "the county refused the download (HTTP ~a)" (http-response-status response)))
              (let ([total (cond [(http-response-header response "content-length") => string->number] [else #f])]
                    [buffer (make-bytevector 65536)])
                (call-with-port (open-file-output-port path (file-options no-fail))
                  (lambda (out)
                    (let loop ([received 0])
                      (let ([n (get-bytevector-n! port buffer 0 (bytevector-length buffer))])
                        (unless (eof-object? n)
                          (put-bytevector out buffer 0 n)
                          (progress (+ received n) total)
                          (loop (+ received n))))))))))))
      (lambda () (http-client-close! client)))))

(define (fetch! progress)
  "Downloads the county's bulk file and builds the county database from it. PROGRESS is called with download, the bytes so far and their number if known, then with build and the name of each part."
  (let ([zip (string-append (%folder) "/All.ZIP.part")])
    (make-folders! (%folder))
    (dynamic-wind
      void
      (lambda ()
        (%download! zip (lambda (received total) (progress 'download received total)))
        (build! zip (lambda (member) (progress 'build member #f))))
      (lambda () (%delete! zip)))))

(define (%prefix? prefix text)
  (and (>= (string-length text) (string-length prefix))
       (string=? prefix (substring text 0 (string-length prefix)))))

(define (%suffix? suffix text)
  (let ([n (string-length text)] [k (string-length suffix)])
    (and (>= n k) (string=? suffix (substring text (- n k) n)))))

;; The county's codes for what it lists beside a house; many have no
;; description, so the code says what they are.
(define (%fireplace? code)
  (or (%prefix? "FP" code) (%suffix? "GFP" code) (%suffix? "EXTFP" code) (%suffix? "STK" code)
      (and (member code '("MASDBL" "WDSTOVE")) #t)))

;; Basement and integral garages are not buildings of their own: the county
;; lists them beside the house, and gives no area.
(define (%built-in-garage? code)
  (or (%prefix? "BGAR" code) (string=? code "IGAR")))

;; Porches, decks and patios are written as the county's codes, or among the
;; buildings in its own words, such as "Wd Deck" and "COV PATI".
(define (%kind-of prefixes words)
  (lambda (code)
    (let ([code (string-downcase code)])
      (or (exists (lambda (prefix) (%prefix? prefix code)) prefixes)
          (exists (lambda (word) (contains? code word)) words)))))

(define %patio? (%kind-of '("concp" "cvp") '("pati")))
(define %deck? (%kind-of '("wddk" "wdk" "wdp") '("deck" "dck")))
(define %porch? (%kind-of '("ofp" "efp" "omp" "emp") '("porch" "prch")))

;; Such a thing is no building beside the house.
(define (%part-of-house? code) (or (%porch? code) (%deck? code) (%patio? code)))

(define (%facts db parcel lot)
  (let* ([rows (sqlite-rows db
                 "select extension, code, description, area, quality, condition, built, effective, remodeled, stories,
                    house_type, basement, foundation, roof, heating, cooling, bedrooms, two_fixture, three_fixture,
                    four_fixture, kitchens
                  from improvement where parcel = ? order by extension"
                 parcel)]
         [code (lambda (row) (vector-ref row 1))]
         [area (lambda (row) (or (vector-ref row 3) 0))]
         [dwelling (fold-left
                     (lambda (largest row)
                       (if (and (%dwelling? (code row)) (or (not largest) (> (area row) (area largest)))) row largest))
                     #f rows)]
         [garage-area (lambda (wanted)
                        (let ([found (filter (lambda (row) (string=? (code row) wanted)) rows)])
                          (and (pair? found) (fold-left + 0 (map area found)))))]
         [attached (garage-area "ATTGAR")]
         [detached (garage-area "DETGAR")]
         [floors (sqlite-rows db "select floor, area, finished from floor where parcel = ? and extension = ?"
                   parcel (vector-ref dwelling 0))]
         [basement (find (lambda (row) (string=? (vector-ref row 0) "Basement")) floors)]
         [money (sqlite-row db "select assessed, tax from money where parcel = ?" parcel)]
         [codes (map (lambda (row) (vector-ref row 0))
                  (sqlite-rows db "select code from feature where parcel = ?" parcel))]
         [built-in? (exists %built-in-garage? codes)]
         [has (lambda (kind?) (if (or (exists kind? codes) (exists (lambda (row) (kind? (code row))) rows)) 'yes 'no))]
         [count (lambda (i) (vector-ref dwelling i))])
    (%make-facts parcel
      (cond [(and (or attached built-in?) detached) 'both] [(or attached built-in?) 'attached] [detached 'detached]
            [else 'none])
      (and (not built-in?) attached) detached
      (map (lambda (row) (cons (or (vector-ref row 2) (code row)) (vector-ref row 3)))
        (remp (lambda (row)
                (or (eq? row dwelling) (member (code row) '("ATTGAR" "DETGAR")) (%part-of-house? (code row))))
          rows))
      (vector-ref dwelling 6) (vector-ref dwelling 7) (vector-ref dwelling 8)
      (and (pair? floors) (fold-left + 0 (map (lambda (row) (or (vector-ref row 2) 0)) floors)))
      (cond
        [basement (vector-ref basement 1)]
        [(or (pair? floors) (equal? (vector-ref dwelling 11) "None")) 0]
        [else #f])
      (cond
        [basement (vector-ref basement 2)]
        [(or (pair? floors) (equal? (vector-ref dwelling 11) "None")) 0]
        [else #f])
      (vector-ref dwelling 14) (vector-ref dwelling 15) (vector-ref dwelling 13) (vector-ref dwelling 12)
      (vector-ref dwelling 4) (vector-ref dwelling 5) (vector-ref dwelling 9) (vector-ref dwelling 10)
      lot (vector-ref money 0) (vector-ref money 1)
      (map vector->list
        (sqlite-rows db "select distinct date, price, deed from sale where parcel = ? order by date desc, price desc"
          parcel))
      (has %fireplace?) (has %patio?) (has %deck?) (has %porch?)
      (count 16)
      ;; A half bath counts as half, as listings count it.
      (and (count 18) (count 19) (inexact (+ (count 18) (count 19) (/ (or (count 17) 0) 2))))
      (count 20))))

;; A home without a unit at a street whose parcels all have one, as a
;; condominium's address without its number, has several candidates.
(define (%lookup db line city)
  (let-values ([(street unit) (%address-key line)])
    (let* ([rows (sqlite-rows db "select parcel, unit, lot from address where street = ? and city = ?"
                   street (string-upcase city))]
           [exact (filter (lambda (row) (string=? (vector-ref row 1) unit)) rows)])
      (cond
        [(and (pair? exact) (null? (cdr exact))) (%facts db (vector-ref (car exact) 0) (vector-ref (car exact) 2))]
        [(pair? exact) 'ambiguous]
        [(and (string=? unit "") (pair? rows) (pair? (cdr rows))) 'ambiguous]
        [else 'none]))))

(define (call-with-lookup proc)
  "Calls PROC with a procedure that takes a street address and a city and returns the county's facts for the one home there, none, ambiguous, or no-file."
  (if (ready?)
      (let ([db (sqlite-open (%file) (sqlite-open-options read-only))])
        (dynamic-wind
          void
          (lambda () (proc (lambda (line city) (%lookup db line city))))
          (lambda () (sqlite-close db))))
      (proc (lambda (line city) 'no-file))))
