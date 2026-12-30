#!tuna
(import (tuna) (test) (test-runner) (houses zillow) (houses-test fixtures) (only (json) string->json))

(define home houses-test/fixtures:home)
(define reply houses-test/fixtures:reply)

(define (says text)
  (lambda (c)
    (let ([said (if (format-condition? c)
                    (apply format (condition-message c) (condition-irritants c))
                    (condition-message c))])
      (let loop ([i 0])
        (and (<= (+ i (string-length text)) (string-length said))
             (or (string=? text (substring said i (+ i (string-length text)))) (loop (+ i 1))))))))

(define (listings homes)
  (let-values ([(listings total shown) (houses/zillow:parse-reply (reply homes (length homes) (length homes)))])
    listings))

(test "a home's facts are read from the reply"
  (let ([it (car (listings (list (home 101 "12 N Birch Ln" 300000))))])
    (check-equal? '(101 "12 N Birch Ln" "Spokane" "WA" "99200" 47.5 -117.5 300000 "active")
      (list (houses/zillow:listing-zpid it) (houses/zillow:listing-address it) (houses/zillow:listing-city it)
            (houses/zillow:listing-state it) (houses/zillow:listing-zip it) (houses/zillow:listing-latitude it)
            (houses/zillow:listing-longitude it) (houses/zillow:listing-price it) (houses/zillow:listing-status it)))
    (check-equal? '(3.0 2.0 1500 6000 "singleFamily" 301000 2000 "Invented Realty")
      (list (houses/zillow:listing-beds it) (houses/zillow:listing-baths it) (houses/zillow:listing-area it)
            (houses/zillow:listing-lot it) (houses/zillow:listing-type it) (houses/zillow:listing-zestimate it)
            (houses/zillow:listing-rent it) (houses/zillow:listing-broker it)))
    (check-equal? "https://photos.example/abc123-small.jpg" (houses/zillow:listing-photo it))
    (check-equal? "https://www.zillow.example/homedetails/101_zpid/" (houses/zillow:listing-url it))))

(test "no bedrooms and no baths are not known, and a studio has no bedroom"
  (let ([facts (lambda (beds baths)
                 (let ([it (car (listings (list (home 101 "12 N Birch Ln" 300000
                                                  (cons "bedroomCount" beds) (cons "bathroomCount" baths)))))])
                   (list (houses/zillow:listing-beds it) (houses/zillow:listing-baths it))))])
    (check-equal? '(#f #f) (facts 0 0.0))
    (check-equal? '(0 1.0) (facts 0 1.0))))

(test "what a home does not say is #f, a lot in acres is in square feet, and a contingency is in the status"
  (let ([it (car (listings
                   (list (home 101 "12 N Birch Ln" 300000
                           '("enrichment" . #f) '("composablePrimaryPhoto" . #f) '("livingAreaSquareFeet" . #f)
                           '("lotArea" . (("size" . 0.5) ("sizeUnits" . "Acres")))
                           `("homeStatus" . (("marketing" . (("status" . "active")))
                                             ("contingencies" . ,(vector "inspection"))))))))])
    (check-equal? '(#f #f #f #f 21780 "active, contingent")
      (list (houses/zillow:listing-zestimate it) (houses/zillow:listing-rent it) (houses/zillow:listing-photo it)
            (houses/zillow:listing-area it) (houses/zillow:listing-lot it) (houses/zillow:listing-status it)))))

(test "an auction has no price and says it is one"
  (let ([it (car (listings
                   (list (home 101 "12 N Birch Ln" 0
                           '("homeStatus" . (("marketing" . (("status" . "active") ("type" . "auction")))))))))])
    (check-equal? '(#f "active, auction") (list (houses/zillow:listing-price it) (houses/zillow:listing-status it)))))

(test "a home without a price has one not known, and the others of the reply are read"
  (check-equal? '(#f 250000)
    (map houses/zillow:listing-price
      (listings (list (home 101 "12 N Birch Ln" 300000 '("price" . #f)) (home 102 "20 N Birch Ln" 250000))))))

(test "a reply that is not the shape expected says so"
  (check-raises (says "not JSON") (houses/zillow:parse-reply "<html>Forbidden</html>"))
  (check-raises (says "no count of homes") (houses/zillow:parse-reply "{\"result\":{}}"))
  (check-raises (says "Invalid request") (houses/zillow:parse-reply "{\"error\":{\"message\":\"Invalid request\"}}"))
  (check-raises (says "region is unknown")
    (houses/zillow:parse-reply "{\"result\":{\"isError\":true,\"content\":[{\"text\":\"region is unknown\"}]}}"))
  (check-raises (says "no zpid") (listings (list (home 101 "12 N Birch Ln" 300000 '("zpid" . #f))))))

(define (homes prices)
  (map (lambda (zpid price) (home zpid (format "~a N Birch Ln" zpid) price)) (map (lambda (i) (+ i 1)) (iota (length prices))) prices))

(define (search lowest highest)
  (houses/zillow:make-search "Spokane, WA" lowest highest '("singleFamily")))

(define (zpids listings)
  (list-sort < (map houses/zillow:listing-zpid listings)))

(define (service homes proc)
  (houses-test/fixtures:search-service homes 4 proc))

(define (fetch search answer)
  (override-set! houses/zillow:send answer)
  (houses/zillow:fetch search))

(test "a search that matches more than a reply holds is asked in price ranges and joined"
  (let* ([prices (map (lambda (i) (+ 100000 (* 10000 (mod (* i 7) 23)))) (iota 23))]
         [ranges '()])
    (let-values ([(listings whole? failure)
                  (fetch (search #f #f)
                    (service (homes prices) (lambda (lowest highest asked) (set! ranges (cons (list lowest highest) ranges)))))])
      (check-equal? (map (lambda (i) (+ i 1)) (iota 23)) (zpids listings))
      (check-equal? #t whole?)
      (check-equal? #f failure)
      (check-equal? '(#f #f) (car (reverse ranges)))
      (check (> (length ranges) 4)))))

(test "every range stays inside the search's prices"
  (let ([ranges '()])
    (let-values ([(listings whole? failure)
                  (fetch (search 150000 250000)
                    (service (homes (map (lambda (i) (+ 100000 (* 10000 i))) (iota 20)))
                      (lambda (lowest highest asked) (set! ranges (cons (list lowest highest) ranges)))))])
      (check-equal? (map (lambda (i) (+ i 6)) (iota 11)) (zpids listings))
      (check-equal? #t whole?)
      (check (for-all (lambda (range) (<= 150000 (car range) (cadr range) 250000)) ranges)))))

(test "more homes at one price than a reply holds are not all of them"
  (let-values ([(listings whole? failure)
                (fetch (search #f #f)
                  (service (homes (append (make-list 9 200000) '(100000 300000))) (lambda (lowest highest asked) (void))))])
    (check-equal? #f whole?)
    (check (for-all (lambda (zpid) (memv zpid (zpids listings))) '(10 11)))))

(test "the request names the region and the kinds of home"
  (let ([body #f])
    (fetch (search #f 425000)
      (lambda (text)
        (set! body (string->json text))
        (values 200 (reply '() 0 0))))
    (let* ([request (cdr (assoc "request" (cdr (assoc "arguments" (cdr (assoc "params" body))))))]
           [filters (cdr (assoc "propertyFiltersRequest" request))])
      (check-equal? '#("singleFamily") (cdr (assoc "homeTypes" filters)))
      (check-equal? '(("max" . 425000)) (cdr (assoc "salePrice" filters)))
      (check-equal? '#((("name" . "Spokane, WA") ("regionDisplayName" . "Spokane")))
        (cdr (assoc "propertySearchRegions" (cdr (assoc "propertySearchRegionFiltersRequest" request))))))))

(test "a refusal stops the search, saying why, and what came is kept"
  (let-values ([(listings whole? failure) (fetch (search #f #f) (lambda (body) (values 403 "Forbidden")))])
    (check-equal? '() listings)
    (check-equal? #f whole?)
    (check-equal? "Zillow refused (HTTP 403)" failure))
  (let ([answer (service (homes (map (lambda (i) (+ 100000 (* 10000 i))) (iota 20))) (lambda (lowest highest asked) (void)))]
        [requests 0])
    (let-values ([(listings whole? failure)
                  (fetch (search #f #f)
                    (lambda (body)
                      (set! requests (+ requests 1))
                      (if (< requests 3) (answer body) (values 429 "Too many"))))])
      (check-equal? 3 requests)
      (check (> (length listings) 0))
      (check-equal? #f whole?)
      (check-equal? "Zillow refused (HTTP 429)" failure))))

(test "a filter is added to the search, and a home's record is kept as it came"
  (let ([body #f])
    (override-set! houses/zillow:send
      (lambda (text)
        (set! body (string->json text))
        (values 200 (reply (list (home 101 "12 N Birch Ln" 300000)) 1 1))))
    (let-values ([(listings whole? failure)
                  (houses/zillow:fetch (search #f 425000) (lambda (n) (void)) (houses/zillow:days-filter 4 7))])
      (let ([filters (cdr (assoc "propertyFiltersRequest" (cdr (assoc "request" (cdr (assoc "arguments" (cdr (assoc "params" body))))))))])
        (check-equal? '(("min" . 4) ("max" . 7)) (cdr (assoc "daysOnZillow" filters))))
      (check-equal? 101 (cdr (assoc "zpid" (string->json (houses/zillow:listing-record (car listings)))))))))

(define (tool-reply structured)
  (string-append "event: message\ndata: "
    "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"structuredContent\":" structured ",\"isError\":false}}\n\n"))

(test "a home's Zestimate history and Zillow's account of it are read from their replies"
  (override-set! houses/zillow:send
    (lambda (body)
      (values 200
        (tool-reply "{\"address\":\"12 N Birch Ln\",\"current_zestimate\":377000,\"percentage_changes\":{\"2025-12-31\":-2.0},\"disclaimer\":\"d\"}"))))
  (check-equal? "{\"2025-12-31\":-2.0}" (houses/zillow:zestimate-history "12 N Birch Ln, Spokane"))
  (override-set! houses/zillow:send
    (lambda (body) (values 200 (tool-reply "{\"result\":\"Comp 1 at: 14 N Birch Ln has 3 bedrooms\"}"))))
  (check-equal? "Comp 1 at: 14 N Birch Ln has 3 bedrooms" (houses/zillow:zestimate-report "12 N Birch Ln, Spokane")))

(test "a home Zillow keeps no Zestimate history of has none, and another error is raised"
  (define (answer text)
    (override-set! houses/zillow:send
      (lambda (body)
        (values 200
          (format "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"content\":[{\"type\":\"text\",\"text\":~s}],\"isError\":true}}" text)))))
  (answer "Zestimate history is not available for the given address: 12 N Birch Ln")
  (check-equal? #f (houses/zillow:zestimate-history "12 N Birch Ln, Spokane"))
  (answer "Too many requests")
  (check-raises (says "Too many requests") (houses/zillow:zestimate-history "12 N Birch Ln, Spokane")))

(test "the ranges of days listed leave no day out, and are a day wide for two weeks"
  (check-equal? 0 (caar houses/zillow:day-bands))
  (for-each
    (lambda (band next) (check-equal? (+ (cdr band) 1) (car next)))
    (reverse (cdr (reverse houses/zillow:day-bands)))
    (cdr houses/zillow:day-bands))
  (check-equal? '(14 . 14) (list-ref houses/zillow:day-bands 14))
  (check-equal? '(366 . #f) (car (reverse houses/zillow:day-bands))))
