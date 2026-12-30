#!tuna
(import (tuna) (test) (test-runner) (tables) (houses county) (houses store) (houses zillow) (houses fields)
        (houses filter) (houses-test fixtures))

(define property houses-test/fixtures:property)
(define dwelling houses-test/fixtures:dwelling)
(define building houses-test/fixtures:building)

;; 1 has a detached garage, 2 both kinds, 3 an attached one, 4 none, and the
;; county does not know 5.
(houses/county:build!
  (houses-test/fixtures:county! (houses-test/fixtures:path "All.ZIP") "2026-12-01"
    (map (lambda (n) (property (format "P~a" n) (format "~a ELM ST" n) "" "Spokane")) '(1 2 3 4))
    (list (dwelling "P1" '(9 . "1960")) (building "P1" "R02" "DETGAR" "576")
          (dwelling "P2" '(9 . "1940") '(7 . "VG")) (building "P2" "R02" "DETGAR" "200") (building "P2" "R03" "ATTGAR" "300")
          (dwelling "P3" '(9 . "1990") '(31 . "Central air") '(7 . "VP")) (building "P3" "R02" "ATTGAR" "400")
          (dwelling "P4" '(9 . "1920")))
    '()
    (list (houses-test/fixtures:value "P1" "2026" "200000"))
    '()
    (list (houses-test/fixtures:sale "P1" "2010-03-02" "90000" "Statutory Warranty Deed")
          (houses-test/fixtures:sale "P1" "2024-03-02" "0" "Quit Claim Deed"))))

(let-values ([(listings total shown)
              (houses/zillow:parse-reply
                (houses-test/fixtures:reply
                  (map (lambda (n price) (houses-test/fixtures:home n (format "~a Elm St" n) price))
                    '(1 2 3 4 5) '(390000 250000 420000 310000 180000))
                  5 5))])
  (houses/store:record-look! (houses/zillow:current-search) listings #t))

(define (field name)
  (find (lambda (field) (eq? (houses/fields:field-name field) name)) (houses/fields:all-fields)))

(define (value name zpid)
  ((houses/fields:field-value (field name)) (houses/store:find-home zpid)))

(define (matching text)
  (map houses/store:home-zpid
    (filter (houses/filter:matcher text (houses/fields:all-fields)) (houses/store:homes))))

(define (ordered sorted name)
  (map houses/store:home-zpid (sorted (houses/store:homes) (field name))))

(define (says text)
  (lambda (c)
    (string=? text (apply format (condition-message c) (condition-irritants c)))))

(test "a field's value is unknown when nobody has said, and none when there is none"
  (check-equal? '(detached both attached none unknown) (map (lambda (zpid) (value 'garage zpid)) '(1 2 3 4 5)))
  (check-equal? '(576 500 400 none unknown) (map (lambda (zpid) (value 'garage-area zpid)) '(1 2 3 4 5)))
  (check-equal? '(1960 unknown) (list (value 'built 1) (value 'built 5)))
  (check-equal? '(none unknown) (list (value 'cooling 1) (value 'cooling 5)))
  (check-equal? '("2010-03-02" 90000 none unknown)
    (list (value 'sold 1) (value 'sold-price 1) (value 'sold 2) (value 'sold 5)))
  (check-equal? '(matched unmatched) (list (value 'county 1) (value 'county 5)))
  (check-equal? '(county county zillow)
    (list (houses/fields:source (field 'garage) (houses/store:find-home 1))
          (houses/fields:source (field 'built) (houses/store:find-home 1))
          (houses/fields:source (field 'price) (houses/store:find-home 1)))))

(test "the user's word on a garage stands over the county's, which can still be read"
  (houses/store:set-garage! 4 'detached)
  (check-equal? 'detached (value 'garage 4))
  (check-equal? 'user (houses/fields:source (field 'garage) (houses/store:find-home 4)))
  (check-equal? 'none (houses/county:facts-garage (houses/store:home-facts (houses/store:find-home 4))))
  (houses/store:set-garage! 4 #f)
  (check-equal? 'none (value 'garage 4)))

(test "a question is a field as soon as it is added"
  (check-equal? 'room-for-a-shop (houses/fields:add-question! "Room for a shop?"))
  (check-equal? "Room for a shop?" (houses/fields:field-label (field 'room-for-a-shop)))
  (check-equal? 'unknown (value 'room-for-a-shop 1))
  (houses/store:answer! 1 'room-for-a-shop 'yes)
  (houses/store:answer! 2 'room-for-a-shop 'no)
  (check-equal? '(yes no) (list (value 'room-for-a-shop 1) (value 'room-for-a-shop 2)))
  (check-raises (says "There is already a column named price") (houses/fields:add-question! "Price?"))
  (check-raises (says "There is already a column named room-for-a-shop") (houses/fields:add-question! "room for a shop"))
  (check-raises (says "A question needs a letter or a digit") (houses/fields:add-question! "??")))

(test "a filter's terms must all hold"
  (houses/store:note! 3 "Big Workshop out back")
  (check-equal? '(1 2 3 4 5) (matching ""))
  (check-equal? '(1 2) (matching "garage:detached"))
  (check-equal? '(2 3) (matching "garage:Attached"))
  (check-equal? '(2) (matching "garage:detached price<300k"))
  (check-equal? '(5) (matching "garage:unknown"))
  (check-equal? '(4) (matching "garage:none"))
  (check-equal? '(3) (matching "workshop"))
  (check-equal? '(3) (matching "3 elm"))
  (check-equal? '(1 2 3 4 5) (matching "spokane"))
  (check-equal? '(1 4) (matching "price>=310000 price<=$390,000"))
  (check-equal? '(1) (matching "built:1960"))
  (check-equal? '(5) (matching "built:unknown"))
  (check-equal? '(1 2 4) (matching "cooling:none"))
  (check-equal? '(3) (matching "cooling:central"))
  (check-equal? '(1) (matching "room-for-a-shop:yes"))
  (check-equal? '(1 4) (matching "built:1920..1960 !garage:both"))
  (check-equal? '(1 3) (matching "built:1920..1990 !built<1950")))

(test "terms take ranges, either of several values, and ! for the others"
  (check-equal? '(1 2 4) (matching "built:..1960"))
  (check-equal? '(1 3) (matching "built:1960.."))
  (check-equal? '(3 4) (matching "garage:none|attached !garage:both"))
  (check-equal? '(1 2 3) (matching "!garage:none|unknown"))
  (check-equal? '(1 3 4 5) (matching "!2"))
  (check-equal? '(2 5) (matching "price=250k|180k|.25m")))

(test "in a column of text : finds what a value holds and = the whole value, quoted over spaces"
  (check-equal? '(2 3) (matching "condition:very"))
  (check-equal? '(1 2 4) (matching "condition:good"))
  (check-equal? '(1 4) (matching "condition=good"))
  (check-equal? '(2) (matching "condition=\"very good\""))
  (check-equal? '(1 3 4 5) (matching "!condition=\"Very Good\""))
  (check-equal? '(1 2 4) (matching "condition=\"very good\"|good"))
  (check-equal? '(1 2 3 4) (matching "heating:gas"))
  (check-equal? '(1 2 3 4) (matching "heating=\"Forced hot air, gas\" elm"))
  (check-equal? '() (matching "heating=gas"))
  (check-equal? '("price<5" "condition=\"very good\"") (houses/filter:terms " price<5  condition=\"very good\" "))
  (check-equal? '("\"very good\"" "good" "\"a|b\"") (map houses/filter:quoted '("very good" "good" "a|b")))
  (check-equal? 7 (houses/filter:word-start "beds:3 condition=\"very g" 23)))

(test "after = the whole values of a column of text are offered"
  (let-values ([(start found)
                (houses/filter:completions "condition=" (houses/fields:all-fields) (houses/store:homes) (lambda (h) #t))])
    (check-equal? '("\"very good\"" "\"very poor\"" "good" "unknown")
      (list-sort string<? (map car found)))))

(test "what may stand at the end of a term is offered, with how many homes each would leave"
  (define (offered word others)
    (let-values ([(start found)
                  (houses/filter:completions word (houses/fields:all-fields) (houses/store:homes)
                    (houses/filter:matcher others (houses/fields:all-fields)))])
      (cons start found)))
  (check (assoc "garage" (cdr (offered "gar" ""))))
  (check-equal? '(7 ("none" . "1") ("attached" . "2") ("detached" . "2") ("both" . "1") ("unknown" . "1"))
    (offered "garage:" ""))
  (check-equal? '(12 ("attached" . "1") ("detached" . "1") ("both" . "1") ("unknown" . "1"))
    (offered "garage:none|" "price<300k"))
  (check-equal? '(8 ("none" . "4") ("attached" . "3")) (cons (car (offered "!garage:" "")) (list-head (cdr (offered "!garage:" "")) 2)))
  (check-equal? '("180k" . "1") (cadr (offered "price:" ""))))

(test "a term that cannot be read is reported"
  (check-raises (says "No column is named garge") (matching "garge:detached"))
  (check-raises (says "garage is never detatched") (matching "garage:detatched"))
  (check-raises (says "price: cheap is not a number") (matching "price<cheap"))
  (check-raises (says "price: needs a value after it") (matching "price:"))
  (check-raises (says "city is not a number to compare") (matching "city<5"))
  (check-raises (says "garage is not a number to compare") (matching "garage<detached")))

(test "homes sort by a field, those without a value after the others either way"
  (check-equal? '(5 2 4 1 3) (ordered houses/filter:sorted 'price))
  (check-equal? '(3 1 4 2 5) (ordered houses/filter:sorted-descending 'price))
  (check-equal? '(4 2 1 3 5) (ordered houses/filter:sorted 'built))
  (check-equal? '(3 1 2 4 5) (ordered houses/filter:sorted-descending 'built))
  (check-equal? '(3 1 2 4 5) (ordered houses/filter:sorted 'garage))
  (check-equal? '(2 1 3 4 5) (ordered houses/filter:sorted-descending 'room-for-a-shop)))

(test "every field has a value for every home"
  (for-each
    (lambda (home)
      (for-each (lambda (field) (check ((houses/fields:field-value field) home))) (houses/fields:all-fields)))
    (houses/store:homes)))
