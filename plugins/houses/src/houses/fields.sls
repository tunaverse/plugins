#!tuna
(plugin (houses fields))
(import (tables) (options) (json) (houses county) (houses store) (houses zillow))

;; source is zillow, county, city, computed or user. kind is number, money,
;; percent, year, text, or a vector of the values there are, in the order
;; they sort. value takes a home and returns its value, unknown when nobody
;; has said, or none.
(define-record-type (field %make-field field?)
  (sealed #t)
  (fields name label source kind value))

(tables:define-table home-fields "Maps a name to the field of a home that filters, sorts and columns use by that name.")

(define (%field! name label source kind value)
  (tables:set! home-fields name (%make-field name label source kind value)))

(define (%listed read)
  (lambda (home) (or (read home) 'unknown)))

(define (%county read)
  (lambda (home)
    (let* ([facts (houses/store:home-facts home)]
           [value (and (houses/county:facts? facts) (read facts))])
      (cond
        [(not value) 'unknown]
        ;; The county's word for a house without one, as in its cooling.
        [(equal? value "None") 'none]
        [else value]))))

(define %condition-words
  '(("EX" . "excellent") ("VG" . "very good") ("G" . "good") ("AV" . "average") ("F" . "fair") ("P" . "poor")
    ("VP" . "very poor")))

(define %quality-words
  '(("Exc" . "excellent") ("VGd" . "very good") ("VGd-" . "very good-") ("Good" . "good") ("Good-" . "good-")
    ("Avg" . "average") ("Avg-" . "average-") ("Fair" . "fair") ("Fair-" . "fair-") ("Low" . "low") ("Low-" . "low-")
    ("Cabin" . "cabin")))

(define (%replaced text part with)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (cond
        [(> (+ i n) (string-length text)) text]
        [(string=? part (substring text i (+ i n)))
         (string-append (substring text 0 i) with (%replaced (substring text (+ i n) (string-length text)) part with))]
        [else (loop (+ i 1))]))))

(define (%plainly text phrases)
  (fold-left (lambda (text phrase) (%replaced text (car phrase) (cdr phrase))) text phrases))

(define (%worded read phrases)
  (%county (lambda (facts)
             (let ([text (read facts)])
               (and text (%plainly text phrases))))))

(define %heating-phrases '(("-gas" . ", gas") ("-elec" . ", electric") ("-oil" . ", oil")))

(define %roof-phrases '(("Comp sh medium" . "composition shingle") ("Comp sh heavy" . "heavy composition shingle")))

(define %foundation-phrases '(("Conc block" . "Concrete block") ("Formed conc" . "Formed concrete")))

;; The county numbers its house types, as "11 Vintage Bungalow". A number
;; after that one, as in "60 2 Story+", is part of the name.
(define (%house-type facts)
  (let ([text (houses/county:facts-house-type facts)])
    (and text
         (let loop ([i 0])
           (cond
             [(and (< i (string-length text)) (char-numeric? (string-ref text i))) (loop (+ i 1))]
             [(and (< 0 i (string-length text)) (char=? (string-ref text i) #\space))
              (%plainly (substring text (+ i 1) (string-length text))
                '((" 0 bsmt" . ", no basement") ("w/Attic" . "with attic")))]
             [else text])))))

;; The county's descriptions of other buildings made plain, and its codes
;; that have none, "Other" where what they stand for is not known.
(define %building-words
  '(("General Purpose Bldg Wood Pole Frame" . "Pole building") ("General Purpose Bldg Steel Frame" . "Steel building")
    ("General Purpose Bldg Quonset Type" . "Quonset building") ("General Purpose Bldg x Other" . "General building")
    ("Attatched Carport" . "Attached carport") ("MHome Roof Cover" . "Mobile home roof cover")
    ("SHEDGP" . "Shed") ("SHED" . "Shed") ("shed" . "Shed") ("barn" . "Barn") ("storage" . "Storage")
    ("stge" . "Storage") ("CNPY/" . "Canopy") ("UG Prkng" . "Underground parking") ("2carpark" . "Two-car parking")
    ("OTHER" . "Other") ("RECREATI" . "Recreation") ("BRP" . "Other") ("FSP" . "Other") ("PLG" . "Other")
    ("SOL" . "Other") ("RFX" . "Other") ("RFX/" . "Other")))

(define (%coded read words)
  (%county (lambda (facts)
             (let ([code (read facts)])
               (cond [(and code (assoc code words)) => cdr] [else code])))))

(define (%area read)
  (%county (lambda (facts)
             (let ([area (read facts)])
               (if (eqv? area 0) 'none area)))))

(define (%garage-area facts)
  (let ([attached (houses/county:facts-attached-area facts)]
        [detached (houses/county:facts-detached-area facts)])
    (case (houses/county:facts-garage facts)
      [(attached) attached]
      [(detached) detached]
      [(both) (and attached detached (+ attached detached))]
      [else 'none])))

(define (%other facts)
  (let ([others (houses/county:facts-other facts)])
    (if (null? others)
        'none
        (fold-left
          (lambda (text other)
            (let* ([name (cond [(assoc (car other) %building-words) => cdr] [else (car other)])]
                   [one (if (and (cdr other) (> (cdr other) 0)) (format "~a ~a" name (cdr other)) name)])
              (if text (string-append text ", " one) one)))
          #f others))))

;; A transfer for no money, such as between heirs, is in the county's sales
;; with a price of 0.
(define (%last-sale part)
  (%county (lambda (facts)
             (let ([sale (find (lambda (sale) (and (cadr sale) (> (cadr sale) 0)))
                           (houses/county:facts-sales facts))])
               (if sale (part sale) 'none)))))

(define (%county-record home)
  (let ([facts (houses/store:home-facts home)])
    (cond
      [(houses/county:facts? facts) 'matched]
      [(eq? facts 'none) 'unmatched]
      [else facts])))

(define (%question-field question)
  (let ([name (houses/store:question-name question)])
    (%make-field name (houses/store:question-text question) 'user '#(yes no unknown)
      (lambda (home)
        (cond [(assq name (houses/store:home-answers home)) => cdr] [else 'unknown])))))

(define (%amount? v) (or (not v) (and (integer? v) (exact? v) (>= v 0))))

(options:define-option down-payment #f %amount?
  "What you would put down on a home, in dollars, or #f. The monthly payment is unknown until this and interest-rate are set.")

(options:define-option interest-rate #f (lambda (v) (or (not v) (and (real? v) (< 0 v 30))))
  "The yearly interest of a 30-year loan, in percent, such as 6.5, or #f.")

(define (%learned-value home name)
  (cond [(assq name (houses/store:home-learned home)) => cdr] [else #f]))

(define (%yes-no name)
  (lambda (home)
    (let ([v (%learned-value home name)])
      (if v (string->symbol v) 'unknown))))

(define (%words-of names)
  (lambda (home)
    (filter values
      (map (lambda (entry) (and (equal? (%learned-value home (car entry)) "yes") (cdr entry))) names))))

(define (%joined texts)
  (fold-left (lambda (all text) (if all (string-append all ", " text) text)) #f texts))

(define %views '((view-city . "city") (view-territorial . "territorial") (view-mountain . "mountain") (view-park . "park")))

;; All four views are asked for together, so one that answered no for each
;; has none.
(define %view
  (let ([found (%words-of %views)])
    (lambda (home)
      (cond
        [(%joined (found home))]
        [(for-all (lambda (entry) (%learned-value home (car entry))) %views) 'none]
        [else 'unknown]))))

(define %words
  (let ([found (%words-of '((word-fireplace . "fireplace") (word-shop . "shop") (word-rv . "RV parking")
                            (word-roof . "new roof") (word-corner . "corner lot")))])
    (lambda (home) (or (%joined (found home)) 'unknown))))

(define (%today) (div (time-second (current-time 'time-utc)) 86400))

;; The middle of the days the home may have been listed on, or the latest of
;; them when the range has no start.
(define (%days home)
  (let ([before (%learned-value home 'listed-before)]
        [within (%learned-value home 'listed-within)])
    (if before
        (+ (- (%today) before) (if within (div (+ within 1) 2) 0))
        'unknown)))

(define (%drive home)
  (let ([minutes (%learned-value home 'drive)]
        [place (houses/zillow:commute-to)])
    (if (and minutes place (equal? (%learned-value home 'drive-place) (format "~a,~a" (car place) (cdr place))))
        minutes
        'unknown)))

(define (%date-parts text)
  (and (>= (string-length text) 10)
       (let ([year (string->number (substring text 0 4))] [month (string->number (substring text 5 7))])
         (and year month (+ (* year 12) month)))))

;; A home sold and listed again within a year and a half may have been
;; bought to be sold on.
(define %flip
  (%county (lambda (facts)
             (let* ([sale (find (lambda (sale) (and (cadr sale) (> (cadr sale) 0))) (houses/county:facts-sales facts))]
                    [sold (and sale (%date-parts (car sale)))]
                    [now (current-date)])
               (if (and sold (>= sold (- (+ (* (date-year now) 12) (date-month now)) 18))) 'yes 'no)))))

(define (%per-cent part whole)
  (exact (round (* 100 (- (/ part whole) 1)))))

(define (%against read)
  (lambda (home)
    (let ([price (houses/store:home-price home)] [other (read home)])
      (if (and price other (> other 0)) (%per-cent price other) 'unknown))))

(define (%assessed home)
  (let ([facts (houses/store:home-facts home)])
    (and (houses/county:facts? facts) (houses/county:facts-assessed facts))))

(define (%per-sqft home)
  (let ([price (houses/store:home-price home)] [area (houses/store:home-area home)])
    (if (and price area (> area 0)) (exact (round (/ price area))) 'unknown)))

(define (%payment home)
  (let ([price (houses/store:home-price home)]
        [down (down-payment)]
        [rate (interest-rate)]
        [facts (houses/store:home-facts home)])
    (let ([tax (and (houses/county:facts? facts) (houses/county:facts-tax facts))])
      (if (and price down rate tax)
          (let ([loan (max 0 (- price down))] [monthly (/ rate 1200)])
            (exact (round (+ (/ (* loan monthly) (- 1 (expt (+ 1 monthly) -360))) (/ tax 12)))))
          'unknown))))

(define %permit-words '(("Electrical" . "electrical") ("Roofing Siding Window" . "roof, siding or windows")
                        ("Mechanical" . "heating") ("Plumbing" . "plumbing")))

(define (%permits home)
  (let ([permits (houses/store:home-permits home)])
    (cond
      [(not permits) 'unknown]
      [(null? permits) 'none]
      [else
       (%joined
         (map (lambda (permit)
                (let ([date (car permit)] [type (cadr permit)])
                  (string-append (cond [(assoc type %permit-words) => cdr] [else type])
                    (if date (string-append " " (substring date 0 4)) ""))))
           permits))])))

(define (%text-fact name)
  (lambda (home) (or (%learned-value home name) 'unknown)))

(define (%flood home)
  (let ([v (%learned-value home 'flood)])
    (if v (string->symbol v) 'unknown)))

(define (%zestimate-year home)
  (let ([history (%learned-value home 'zestimate-history)])
    (if (not history)
        'unknown
        ;; Zillow gives the change since each month's end. One further than
        ;; a month from a year ago would be shown as a year's change.
        (let* ([now (current-date)]
               [wanted (- (+ (* (date-year now) 12) (date-month now)) 12)]
               [best (fold-left
                       (lambda (best entry)
                         (let ([at (%date-parts (car entry))])
                           (if (and at (<= (abs (- at wanted)) 1)
                                    (or (not best) (< (abs (- at wanted)) (abs (- (car best) wanted)))))
                               (cons at (cdr entry))
                               best)))
                       #f
                       (string->json history))])
          (if best (cdr best) 'unknown)))))

(define (all-fields)
  "Returns every field, the user's questions last."
  (append (map cdr (tables:entries home-fields)) (map %question-field (houses/store:questions))))

(define (source field home)
  "Returns where FIELD's value for HOME comes from: zillow, county or user."
  (if (and (eq? (field-name field) 'garage) (houses/store:home-garage home))
      'user
      (field-source field)))

(define (%name text)
  (let-values ([(out take) (open-string-output-port)])
    (let loop ([chars (string->list (string-downcase text))] [gap? #f] [begun? #f])
      (cond
        [(null? chars) (take)]
        [(or (char-alphabetic? (car chars)) (char-numeric? (car chars)))
         (when (and gap? begun?) (put-char out #\-))
         (put-char out (car chars))
         (loop (cdr chars) #f #t)]
        [else (loop (cdr chars) #t begun?)]))))

(define (add-question! text)
  "Adds the user's question TEXT, a field from then on, and returns the field's name."
  (unless (string? text) (assertion-violation 'houses/fields:add-question! "not a string" text))
  (let ([name (%name text)])
    (when (string=? name "") (errorf 'houses "A question needs a letter or a digit"))
    (let ([name (string->symbol name)])
      (when (exists (lambda (field) (eq? (field-name field) name)) (all-fields))
        (errorf 'houses "There is already a column named ~a" name))
      (houses/store:save-question! name text)
      name)))

(%field! 'price "Price" 'zillow 'money (%listed houses/store:home-price))
(%field! 'status "Status" 'zillow 'text houses/store:home-status)
(%field! 'address "Address" 'zillow 'text houses/store:home-address)
(%field! 'city "City" 'zillow 'text houses/store:home-city)
(%field! 'zip "ZIP" 'zillow 'text (%listed houses/store:home-zip))
(%field! 'beds "Bd" 'zillow 'number (%listed houses/store:home-beds))
(%field! 'baths "Ba" 'zillow 'number (%listed houses/store:home-baths))
(%field! 'sqft "Sqft" 'zillow 'number (%listed houses/store:home-area))
(%field! 'lot "Lot" 'zillow 'number (%listed houses/store:home-lot))
(%field! 'type "Type" 'zillow 'text (%listed houses/store:home-type))
(%field! 'zestimate "Zestimate" 'zillow 'money (%listed houses/store:home-zestimate))
(%field! 'rent "Rent estimate" 'zillow 'money (%listed houses/store:home-rent))
(%field! 'broker "Listed by" 'zillow 'text (%listed houses/store:home-broker))
(%field! 'garage "Garage" 'county '#(none attached detached both)
  (let ([county (%county houses/county:facts-garage)])
    (lambda (home) (or (houses/store:home-garage home) (county home)))))
(%field! 'garage-area "Garage sqft" 'county 'number (%county %garage-area))
(%field! 'other "Outbuildings" 'county 'text (%county %other))
(%field! 'built "Built" 'county 'year (%county houses/county:facts-built))
(%field! 'effective-year "Effective year" 'county 'year (%county houses/county:facts-effective-year))
(%field! 'remodeled "Remodeled" 'county 'year (%county houses/county:facts-remodeled))
(%field! 'finished "Finished sqft" 'county 'number (%county houses/county:facts-finished))
(%field! 'basement "Basement sqft" 'county 'number (%area houses/county:facts-basement))
(%field! 'basement-finished "Finished basement" 'county 'number (%area houses/county:facts-basement-finished))
(%field! 'heating "Heating" 'county 'text (%worded houses/county:facts-heating %heating-phrases))
(%field! 'cooling "Cooling" 'county 'text (%county houses/county:facts-cooling))
(%field! 'roof "Roof" 'county 'text (%worded houses/county:facts-roof %roof-phrases))
(%field! 'foundation "Foundation" 'county 'text (%worded houses/county:facts-foundation %foundation-phrases))
(%field! 'quality "Quality" 'county 'text (%coded houses/county:facts-quality %quality-words))
(%field! 'condition "Condition" 'county 'text (%coded houses/county:facts-condition %condition-words))
(%field! 'stories "Stories" 'county 'number (%county houses/county:facts-stories))
(%field! 'style "House type" 'county 'text (%county %house-type))
(%field! 'assessed "Assessed" 'county 'money (%county houses/county:facts-assessed))
(%field! 'tax "Tax" 'county 'money (%county houses/county:facts-tax))
(%field! 'sold "Last sold" 'county 'text (%last-sale car))
(%field! 'sold-price "Last sale price" 'county 'money (%last-sale cadr))
(%field! 'county "County record" 'county '#(matched unmatched ambiguous no-file) %county-record)
(%field! 'days "Days" 'zillow 'number %days)
(%field! 'reduced "Reduced" 'zillow '#(yes no) (%yes-no 'reduced))
(%field! 'open-house "Open house" 'zillow '#(yes no) (%yes-no 'open-house))
(%field! 'single-storey "Single storey" 'zillow '#(yes no) (%yes-no 'single-storey))
(%field! 'air-conditioning "Air cond." 'zillow '#(yes no) (%yes-no 'air-conditioning))
(%field! 'laundry "Laundry in" 'zillow '#(yes no) (%yes-no 'laundry))
(%field! 'parking "2+ parking" 'zillow '#(yes no) (%yes-no 'parking))
(%field! 'tour "Virtual tour" 'zillow '#(yes no) (%yes-no 'tour))
(%field! 'view "View" 'zillow 'text %view)
(%field! 'words "Listing words" 'zillow 'text %words)
(%field! 'drive "Drive min" 'zillow 'number %drive)
(%field! 'flip "Bought lately" 'county '#(yes no) %flip)
(%field! 'fireplace "Fireplace" 'county '#(yes no) (%county houses/county:facts-fireplace))
(%field! 'patio "Patio" 'county '#(yes no) (%county houses/county:facts-patio))
(%field! 'deck "Deck" 'county '#(yes no) (%county houses/county:facts-deck))
(%field! 'porch "Porch" 'county '#(yes no) (%county houses/county:facts-porch))
(%field! 'county-beds "County bd" 'county 'number (%county houses/county:facts-bedrooms))
(%field! 'county-baths "County ba" 'county 'number (%county houses/county:facts-baths))
(%field! 'kitchens "Kitchens" 'county 'number (%county houses/county:facts-kitchens))
(%field! 'permits "Permits" 'city 'text %permits)
(%field! 'flood "Flood zone" 'city '#(100-year 500-year none) %flood)
(%field! 'zoning "Zoning" 'city 'text (%text-fact 'zone))
(%field! 'per-sqft "$/sqft" 'computed 'money %per-sqft)
(%field! 'vs-zestimate "vs Zestimate" 'computed 'percent (%against houses/store:home-zestimate))
(%field! 'vs-assessed "vs assessed" 'computed 'percent (%against %assessed))
(%field! 'payment "Monthly" 'computed 'money %payment)
(%field! 'zestimate-year "Zestimate 1 yr" 'zillow 'percent %zestimate-year)
