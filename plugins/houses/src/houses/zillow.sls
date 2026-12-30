#!tuna
(plugin (houses zillow))
(import (options) (saved) (houses helpers) (only (json) json->string string->json json-error?)
        (only (libcurl) make-http-client http-client-close! http-request http-options
              http-response-status http-response-body http-error?))

(options:define-option commute-to #f
  (lambda (v) (or (not v) (and (pair? v) (real? (car v)) (real? (cdr v)) (<= -90 (car v) 90) (<= -180 (cdr v) 180))))
  "The place a home's drive time is asked to, as (latitude . longitude), such as (47.658 . -117.426), or #f to ask for none.")

;; The facts Zillow's filters know and its replies leave out, as pairs of a
;; name and the filter that finds the homes with it. Those of changing-facts
;; change while a home is listed.
(define changing-facts
  '((reduced ("saleShowOnly" . #("priceReduction")))
    (open-house ("saleShowOnly" . #("openHouses")))))

(define listed-facts
  '((single-storey ("saleShowOnly" . #("singleStory")))
    (air-conditioning ("saleShowOnly" . #("airConditioning")))
    (laundry ("saleShowOnly" . #("inUnitLaundry")))
    (parking ("parkingSpots" . (("min" . 2))))
    (tour ("saleShowOnly" . #("approvedVirtualTour")))
    (view-city ("viewTypes" . #("city")))
    (view-territorial ("viewTypes" . #("territorial")))
    (view-mountain ("viewTypes" . #("mountain")))
    (view-park ("viewTypes" . #("park")))))

;; Words Zillow searches the listing's text for, which misses many homes
;; that have the thing, so a home not found by one is not known to lack it.
(define word-facts
  '((word-fireplace ("keywords" . "fireplace"))
    (word-shop ("keywords" . "shop"))
    (word-rv ("keywords" . "RV parking"))
    (word-roof ("keywords" . "new roof"))
    (word-corner ("keywords" . "corner lot"))))

(define (%bands from to width)
  (if (> from to)
      '()
      (cons (cons from (min to (+ from width -1))) (%bands (+ from width) to width))))

;; The ranges of days listed asked for, the youngest first, both ends
;; included; #f has no end. Each is a request at least, so they widen with age:
;; a day for two weeks, then a week, and past half a year about a month.
(define day-bands
  (append (%bands 0 14 1) (%bands 15 180 7) (%bands 181 365 31) '((366 . #f))))

(define (days-filter from to)
  "Returns the filter that keeps the homes listed from FROM to TO days ago, TO #f for no end."
  (list (cons "daysOnZillow" (cons (cons "min" from) (if to (list (cons "max" to)) '())))))

(define commute-minutes '(10 15 20 30))

(define (commute-filter place minutes)
  "Returns the filter that keeps the homes within MINUTES of driving to PLACE, a (latitude . longitude)."
  (list (cons "commuteTimeFilter"
          (list (cons "destinationLatLong" (list (cons "latitude" (car place)) (cons "longitude" (cdr place))))
                (cons "maxCommuteTimeInMinutes" minutes)
                (cons "mode" "driving")))))

(define-record-type search
  (sealed #t)
  (fields region lowest highest types))

(define home-types '("singleFamily" "townhome" "condo" "multiFamily" "apartment" "manufactured" "land"))

(define (%price? v) (or (not v) (and (integer? v) (exact? v) (>= v 0))))

(define (%search-datum? v)
  (and (list? v) (= (length v) 4)
       (string? (car v)) (> (string-length (car v)) 0)
       (%price? (cadr v)) (%price? (caddr v))
       (let ([types (cadddr v)])
         (and (list? types) (pair? types) (for-all (lambda (t) (and (member t home-types) #t)) types)))))

;; The place, the lowest and highest prices or #f, and the kinds of home.
(saved:define-saved searched '("Spokane, WA" #f 425000 ("singleFamily")) %search-datum?)

;; price is in dollars, lot in square feet. #f is a thing the reply does
;; not say.
(define-record-type (listing %make-listing listing?)
  (sealed #t)
  (fields zpid address city state zip latitude longitude price status beds baths area lot type zestimate
          rent photo url broker record))

(define (current-search)
  "Returns the search Zillow is asked for."
  (apply make-search (searched)))

(define (set-search! search)
  "Saves SEARCH as what Zillow is asked for."
  (saved:set! searched (list (search-region search) (search-lowest search) (search-highest search) (search-types search))))

(define (inside? search region type price)
  "Returns whether a home found in the search of REGION, of TYPE and PRICE, or #f, is one SEARCH asks for."
  (and (string=? region (search-region search))
       (or (not type) (and (member type (search-types search)) #t))
       (or (not price)
           (and (or (not (search-lowest search)) (>= price (search-lowest search)))
                (or (not (search-highest search)) (<= price (search-highest search)))))))

(define (send body)
  "Sends a request to Zillow: takes the request's text and returns the HTTP status and the reply's text."
  ;; A pause, so that a look's many requests reach the server one a while.
  (sleep (make-time 'time-duration 500000000 0))
  (let ([client (make-http-client)])
    (dynamic-wind
      void
      (lambda ()
        (guard (c [(http-error? c)
                   (errorf 'houses/zillow "Zillow could not be reached: ~a" (condition-message c))])
          (let ([response (http-request client "POST" "https://mcp.zillow.com/api/v2"
                            '(("Content-Type" . "application/json")
                              ("Accept" . "application/json,text/event-stream")
                              ("User-Agent" . "Tuna"))
                            (string->utf8 body)
                            (http-options [timeout 120000]))])
            (values (http-response-status response) (utf8->string (http-response-body response))))))
      (lambda () (http-client-close! client)))))

(define (%call tool arguments)
  (json->string
    `(("jsonrpc" . "2.0")
      ("id" . 1)
      ("method" . "tools/call")
      ("params" . (("name" . ,tool) ("arguments" . ,arguments))))))

(define (%request search lowest highest extra)
  (let* ([name (search-region search)]
         [short (let loop ([i 0])
                  (cond
                    [(= i (string-length name)) name]
                    [(char=? (string-ref name i) #\,) (substring name 0 i)]
                    [else (loop (+ i 1))]))]
         [prices (append (if lowest (list (cons "min" lowest)) '())
                   (if highest (list (cons "max" highest)) '()))]
         [filters (cons* (cons "homeTypes" (list->vector (search-types search)))
                    (append (if (null? prices) '() (list (cons "salePrice" prices))) extra))])
    (%call "zillow_property_search"
      `(("request" . (("displayLimit" . 500)
                      ("propertyFiltersRequest" . ,filters)
                      ("propertySearchRegionFiltersRequest" .
                        (("propertySearchRegions" .
                           ,(vector `(("name" . ,name) ("regionDisplayName" . ,short))))))))))))

(define (%unexpected detail)
  (errorf 'houses/zillow "Zillow's reply is not the shape expected (~a)" detail))

(define (%ref object . keys)
  (fold-left
    (lambda (value key)
      (cond
        [(and (pair? value) (assoc key value)) => cdr]
        [else #f]))
    object keys))

(define (%string v) (and (string? v) v))
(define (%number v) (and (real? v) v))

;; The reply is a server-sent event, whose data lines hold one JSON message.
(define (%message text)
  (define (read text)
    (guard (c [(json-error? c) (%unexpected "it is not JSON")])
      (string->json text)))
  (define lines
    (let ([in (open-string-input-port text)])
      (let loop ([lines '()])
        (let ([line (get-line in)])
          (if (eof-object? line)
              (reverse lines)
              (loop (if (and (>= (string-length line) 5) (string=? "data:" (substring line 0 5)))
                        (cons (substring line 5 (string-length line)) lines)
                        lines)))))))
  (if (null? lines)
      (read text)
      (or (find (lambda (message) (or (%ref message "result") (%ref message "error"))) (map read lines))
          (%unexpected "it holds no result"))))

(define (%photo home)
  (let ([bases (%ref home "composablePrimaryPhoto" "baseUrls")]
        [photos (%ref home "composablePrimaryPhoto" "photosData")])
    (and (vector? bases) (vector? photos) (> (vector-length bases) 0) (> (vector-length photos) 0)
         (let ([base (%string (%ref (vector-ref bases 0) "baseUrl"))]
               [key (%string (%ref (vector-ref photos 0) "photoKey"))]
               [mark "{photoKey}"])
           (and base key
                (let loop ([i 0])
                  (cond
                    [(> (+ i (string-length mark)) (string-length base)) base]
                    [(string=? mark (substring base i (+ i (string-length mark))))
                     (string-append (substring base 0 i) key
                       (substring base (+ i (string-length mark)) (string-length base)))]
                    [else (loop (+ i 1))])))))))

(define (%page-urls message)
  (let ([table (make-eqv-hashtable)]
        [results (%ref message "result" "structuredContent" "results")])
    (when (vector? results)
      (vector-for-each
        (lambda (result)
          (let ([url (%string (%ref result "result" "homeDetailsPageUrl"))])
            (when url
              (let* ([end (let loop ([i 0])
                            (cond
                              [(= i (string-length url)) i]
                              [(char=? (string-ref url i) #\?) i]
                              [else (loop (+ i 1))]))]
                     [url (substring url 0 end)]
                     [mark "_zpid"])
                ;; The link is all that says which home a result is.
                (let loop ([i (- (string-length url) (string-length mark))])
                  (when (> i 0)
                    (if (string=? mark (substring url i (+ i (string-length mark))))
                        (let digits ([start i])
                          (if (and (> start 0) (char-numeric? (string-ref url (- start 1))))
                              (digits (- start 1))
                              (when (< start i)
                                (hashtable-set! table (string->number (substring url start i) 10) url))))
                        (loop (- i 1)))))))))
        results))
    table))

(define (%positive v) (let ([n (%number v)]) (and n (> n 0) n)))

(define (%listing home urls)
  (let ([zpid (%ref home "zpid")]
        [address (%string (%ref home "formattedAddress" "line1"))]
        [city (%string (%ref home "formattedAddress" "city"))]
        [price (%ref home "price" "filteredPrice")])
    (unless (and (integer? zpid) (exact? zpid)) (%unexpected "a home has no zpid"))
    (unless (and address city) (%unexpected "a home has no address"))
    (%make-listing zpid address city
      (%string (%ref home "formattedAddress" "stateOrProvince"))
      (%string (%ref home "formattedAddress" "postalCode"))
      (%number (%ref home "geoRegion" "latLong" "latitude"))
      (%number (%ref home "geoRegion" "latLong" "longitude"))
      ;; Zillow gives an auction a price of 0, and some homes none.
      (and (integer? price) (exact? price) (> price 0) price)
      (let* ([status (or (%string (%ref home "homeStatus" "marketing" "statusSimplified"))
                         (%string (%ref home "homeStatus" "marketing" "status")))]
             [contingencies (%ref home "homeStatus" "contingencies")])
        (unless status (%unexpected "a home has no status"))
        (let* ([status (if (equal? (%ref home "homeStatus" "marketing" "type") "auction")
                           (string-append status ", auction")
                           status)])
          (if (and (vector? contingencies) (> (vector-length contingencies) 0))
              (string-append status ", contingent")
              status)))
      ;; Zillow gives 0 for what it does not know; a studio has no bedroom but a bath.
      (let ([beds (%number (%ref home "bedroomCount"))])
        (and beds (or (> beds 0) (%positive (%ref home "bathroomCount"))) beds))
      (%positive (%ref home "bathroomCount"))
      (%positive (%ref home "livingAreaSquareFeet"))
      (let ([size (%number (%ref home "lotArea" "size"))]
            [unit (%ref home "lotArea" "sizeUnits")])
        (and size (> size 0)
             (exact (round (if (equal? unit "Acres") (* size 43560) size)))))
      (%string (%ref home "homeType"))
      (%number (%ref home "enrichment" "estimate" "zestimate" "value"))
      (%number (%ref home "enrichment" "estimate" "restimate" "value"))
      (%photo home)
      (hashtable-ref urls zpid #f)
      (%string (%ref home "propertyResultRules" "brokerNameIfRequired"))
      (json->string home))))

(define (%content-text result)
  (let ([content (%ref result "content")])
    (and (vector? content) (> (vector-length content) 0)
         (%string (%ref (vector-ref content 0) "text")))))

(define (%check-error message)
  (let ([result (%ref message "result")])
    (cond
      [(%ref message "error")
       (errorf 'houses/zillow "Zillow could not answer: ~a"
         (or (%string (%ref message "error" "message")) "no reason given"))]
      [(%ref result "isError")
       (errorf 'houses/zillow "Zillow could not answer: ~a" (or (%content-text result) "no reason given"))])))

(define (parse-reply text)
  "Returns the listings in a reply of Zillow's search, the number of homes that match, and the number the reply was cut to."
  (let* ([message (%message text)]
         [result (%ref message "result")])
    (%check-error message)
    (let* ([response (%ref result "_meta" "zillow.com/data" "payload" "search" "propertySearchLookupResponse")]
           [total (%ref response "resultCounts" "totalMatchingCount")]
           [shown (%ref response "resultCounts" "displayResultsCount")]
           [results (%ref response "results")])
      (unless (and (integer? total) (exact? total)) (%unexpected "it gives no count of homes"))
      (unless (or (vector? results) (= total 0)) (%unexpected "it holds no list of homes"))
      (let ([urls (%page-urls message)]
            [results (if (vector? results) (vector->list results) '())])
        (values
          (map (lambda (result) (%listing (%ref result "result") urls))
            (filter (lambda (result) (equal? (%ref result "type") "property")) results))
          total
          (if (and (integer? shown) (exact? shown)) shown (length results)))))))

(define (%median prices)
  (list-ref (list-sort < prices) (div (length prices) 2)))

;; A reply is cut at 100 homes, so a search that matches more is asked in
;; price ranges, each cut at the middle price of what its parent returned.
(define fetch
  (case-lambda
    [(search) (fetch search (lambda (found) (void)) '())]
    [(search progress) (fetch search progress '())]
    [(search progress extra)
     "Asks Zillow for the homes SEARCH matches that the filters EXTRA keep, one request after another, and returns their listings, whether they are all of them, and why Zillow stopped answering or #f. PROGRESS is called with the number found so far."
     (let ([found (make-eqv-hashtable)]
           [order '()]
           [whole? #t]
           [failure #f]
           [requests 0])
       (define (part lowest highest)
         (set! requests (+ requests 1))
         (when (> requests 200) (%unexpected "its price filter does not narrow the search"))
         (let-values ([(listings total shown) (parse-reply (%ask (%request search lowest highest extra)))])
           (for-each
             (lambda (listing)
               (unless (hashtable-contains? found (listing-zpid listing))
                 (set! order (cons (listing-zpid listing) order)))
               (hashtable-set! found (listing-zpid listing) listing))
             listings)
           (progress (hashtable-size found))
           (when (< (length listings) total)
             (let ([floor (or lowest 0)]
                   [prices (filter values (map listing-price listings))])
               (cond
                 ;; Short of its count without having been cut, or too
                 ;; narrow to cut: keep what came, and claim no more.
                 [(or (>= shown total) (null? prices) (and highest (<= highest floor)))
                  (set! whole? #f)]
                 [else
                  (let* ([middle (max floor (%median prices))]
                         [middle (if highest (min middle (- highest 1)) middle)])
                    (part lowest middle)
                    (part (+ middle 1) highest))])))))
       (guard (c [(%zillow-error? c) (set! whole? #f) (set! failure (reason c))])
         (part (search-lowest search) (search-highest search)))
       (values (map (lambda (zpid) (hashtable-ref found zpid #f)) (reverse order)) whole? failure))]))

(define (%ask body)
  (let-values ([(status text) (send body)])
    (unless (= status 200)
      (errorf 'houses/zillow "Zillow refused (HTTP ~a)" status))
    text))

(define (%zillow-error? c)
  (and (who-condition? c) (eq? (condition-who c) 'houses/zillow)))

(define (%tool-message tool address)
  (%message (%ask (%call tool `(("address" . ,address))))))

;; Zillow answers with an error for a home it keeps no history of, and that
;; is an answer, not a failure to report and ask again.
(define (%no-history? message)
  (let* ([result (%ref message "result")]
         [text (and (%ref result "isError") (%content-text result))])
    (and text (contains? text "history is not available"))))

(define (zestimate-history address)
  "Returns how the Zestimate of the home at ADDRESS changed, as JSON of an object mapping a date to the percentage change since then, or #f when Zillow gives none."
  (let ([message (%tool-message "get_zestimate_history" address)])
    (and (not (%no-history? message))
         (begin
           (%check-error message)
           (let ([changes (%ref message "result" "structuredContent" "percentage_changes")])
             (and (pair? changes) (json->string changes)))))))

(define (zestimate-report address)
  "Returns Zillow's account of the Zestimate of the home at ADDRESS, with comparable sales, as text it asks to be shown as written, or #f."
  (let ([message (%tool-message "get_zestimate" address)])
    (%check-error message)
    (let ([result (%ref message "result")])
      (or (%string (%ref result "structuredContent" "result")) (%content-text result)))))

(define (fetch-photo url)
  "Returns the bytes of the photo at URL, in the largest size the panel shows."
  (let ([url (let ([mark "-p_c."])
               (let loop ([i 0])
                 (cond
                   [(> (+ i (string-length mark)) (string-length url)) url]
                   [(string=? mark (substring url i (+ i (string-length mark))))
                    (string-append (substring url 0 i) "-p_f." (substring url (+ i (string-length mark)) (string-length url)))]
                   [else (loop (+ i 1))])))]
        [client (make-http-client)])
    (dynamic-wind
      void
      (lambda ()
        (guard (c [(http-error? c)
                   (errorf 'houses/zillow "Zillow's photos could not be reached: ~a" (condition-message c))])
          (let ([response (http-request client "GET" url '(("User-Agent" . "Tuna")) #f (http-options [timeout 60000]))])
            (unless (= 200 (http-response-status response))
              (errorf 'houses/zillow "Zillow refused a photo (HTTP ~a)" (http-response-status response)))
            (http-response-body response))))
      (lambda () (http-client-close! client)))))
