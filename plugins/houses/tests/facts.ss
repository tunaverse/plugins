#!tuna
(import (tuna) (test) (test-runner) (hooks) (options) (houses city) (houses county) (houses fields) (houses look)
        (houses store) (houses text) (houses zillow) (houses-test fixtures) (only (json) json->string string->json))

(define home houses-test/fixtures:home)

;; 12 N Birch Ln is in the county file with a fireplace and a deck, 20 N Birch
;; Ln with a basement garage alone, and 40 N Birch Ln, outside the city's
;; zoning, with neither.
(houses/county:build!
  (houses-test/fixtures:county! (houses-test/fixtures:path "All.ZIP") "2026-12-01"
    (list (houses-test/fixtures:property "P1" "12 N BIRCH LN" "" "Spokane")
          (houses-test/fixtures:property "P2" "20 N BIRCH LN" "" "Spokane")
          (houses-test/fixtures:property "P4" "40 N BIRCH LN" "" "Spokane"))
    (list (houses-test/fixtures:dwelling "P1" '(33 . "3") '(38 . "1") '(39 . "0") '(40 . "1") '(41 . "1"))
          (houses-test/fixtures:dwelling "P2")
          (houses-test/fixtures:dwelling "P4"))
    '()
    (list (houses-test/fixtures:value "P1" "2026" "300000") (houses-test/fixtures:value "P2" "2026" "250000")
          (houses-test/fixtures:value "P4" "2026" "250000"))
    (list (houses-test/fixtures:charge "P1" "2026" "Principal" "3000"))
    (list (houses-test/fixtures:sale "P1" (let ([d (current-date)]) (format "~a-~2,'0d-01" (date-year d) (date-month d))) "200000" "Deed"))
    (houses-test/fixtures:feature "P1" "FPG" "Fireplace - gas")
    (houses-test/fixtures:feature "P1" "WDDK-R" "")
    (houses-test/fixtures:feature "P2" "BGAR1C" "Basement garage - 1 car")))

(define homes
  (list (home 1 "12 N Birch Ln" 330000 '("shows" . #("priceReduction" "airConditioning")) '("words" . #("shop"))
          '("views" . #("park")) '("parking" . 2) '("days" . 3) '("minutes" . 12))
        (home 2 "20 N Birch Ln" 250000 '("days" . 400)
          '("geoRegion" . (("latLong" . (("latitude" . 47.5) ("longitude" . -117.2))))))))

(define asked '())

(define (service homes)
  (houses-test/fixtures:search-service homes 4
    (lambda (lowest highest filters) (set! asked (cons filters asked)))))

(override-set! houses/city:send
  (houses-test/fixtures:city-service (list (list "P1" 1738368000000 "Roofing Siding Window"))))
(override-set! houses/zillow:fetch-photo (lambda (url) (string->utf8 url)))
(override-set! houses/zillow:send (service homes))
(options:set! houses/zillow:commute-to '(47.66 . -117.42))
(options:set! houses/fields:down-payment 66000)
(options:set! houses/fields:interest-rate 6)

(define failures #f)
(hooks:add! houses/look:finished (lambda (outcome) (set! failures (houses/look:outcome-failures outcome))))

(define (look!)
  (set! asked '())
  (set! failures #f)
  (houses/look:look!)
  (test-runner:wait-until (lambda () failures))
  failures)

(define (values-of zpid . names)
  (let ([h (houses/store:find-home zpid)])
    (map (lambda (name)
           (houses/text:value (find (lambda (f) (eq? name (houses/fields:field-name f))) (houses/fields:all-fields)) h))
      names)))

(test "a first look learns what Zillow's filters, the county and the city know"
  (check-equal? '() (look!))
  (check-equal? '("yes" "no" "yes" "no" "shop" "park" "3" "≤15" "yes")
    (values-of 1 'reduced 'open-house 'air-conditioning 'single-storey 'words 'view 'days 'drive 'parking))
  (check-equal? '("no" "?" "-" "366+" ">30") (values-of 2 'reduced 'words 'view 'days 'drive))
  (check-equal? '("yes" "yes" "no" "3" "1.5" "1") (values-of 1 'fireplace 'deck 'porch 'county-beds 'county-baths 'kitchens))
  (check-equal? '("100-year" "R1 Low Density Residential" "roof, siding or windows 2025" "yes")
    (values-of 1 'flood 'zoning 'permits 'flip))
  (check-equal? '("-" "-" "no") (values-of 2 'flood 'permits 'flip))
  (check-equal? '("average" "good") (values-of 1 'quality 'condition))
  (check-equal? '("Ranch" "Forced hot air, gas") (values-of 1 'style 'heating))
  (check-equal? '("$1,833" "+10%" "0%") (values-of 1 'payment 'vs-assessed 'vs-zestimate))
  (check-equal? '("?") (values-of 2 'payment))
  (check (file-exists? (houses/store:photo-file 1))))

(test "a later look asks what changes of every home and the rest of none"
  (check-equal? '() (look!))
  (check-equal? '(("priceReduction") ("openHouses"))
    (map (lambda (filters) (vector->list (cdr (assoc "saleShowOnly" filters))))
      (reverse (filter pair? asked)))))

(test "a home new to a later look is asked about with a limit on days listed"
  (override-set! houses/zillow:send
    (service (cons (home 3 "30 N Birch Ln" 200000 '("days" . 1) '("shows" . #("singleStory"))) homes)))
  (check-equal? '() (look!))
  (check-equal? '("yes" "1") (values-of 3 'single-storey 'days))
  (check-equal? "no" (car (values-of 1 'single-storey)))
  (check (exists (lambda (filters)
                   (equal? '(("saleShowOnly" . #("singleStory")) ("daysOnZillow" ("min" . 0) ("max" . 2))) filters))
           asked)))

(test "a basement garage is attached, its area unknown"
  (check-equal? '("attached" "?") (values-of 2 'garage 'garage-area)))

(test "the permits of a home outside the city's zoning are unknown, not none"
  (override-set! houses/zillow:send
    (service (cons (home 4 "40 N Birch Ln" 220000 '("geoRegion" . (("latLong" . (("latitude" . 47.5) ("longitude" . -116.5))))))
               homes)))
  (check-equal? '() (look!))
  (check-equal? '("?" "?") (values-of 4 'zoning 'permits))
  (check-equal? #f (houses/store:home-permits (houses/store:find-home 4)))
  (check-equal? '("-") (values-of 2 'permits)))

;; The month K months before this one, as Zillow dates its history.
(define (months-ago k)
  (let* ([now (current-date)] [month (- (+ (* (date-year now) 12) (date-month now) -1) k)])
    (format "~a-~2,'0d-28" (div month 12) (+ 1 (mod month 12)))))

(test "a Zestimate's year of change is unknown without a month near a year ago"
  (define (year . changes)
    (houses/store:learn! 'zillow
      (list (list 1 'zestimate-history
              (json->string (map (lambda (change) (cons (months-ago (car change)) (cdr change))) changes)))))
    (car (values-of 1 'zestimate-year)))
  (check-equal? "?" (year '(1 . 1) '(2 . 3)))
  (check-equal? "?" (year '(10 . 3) '(14 . 9)))
  (check-equal? "+5%" (year '(1 . 1) '(11 . 5) '(24 . 9)))
  (check-equal? "+7%" (year '(12 . 7) '(13 . 8))))
