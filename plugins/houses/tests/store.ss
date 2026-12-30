#!tuna
(import (tuna) (test) (test-runner) (hooks) (houses county) (houses store) (houses zillow) (houses fields)
        (houses text) (houses-test fixtures) (sqlite))

(define changes 0)
(hooks:add! houses/store:changed (lambda () (set! changes (+ changes 1))))

(define search (houses/zillow:make-search "Spokane, WA" #f 425000 '("singleFamily")))

(define (listings . homes)
  (let-values ([(listings total shown)
                (houses/zillow:parse-reply (houses-test/fixtures:reply homes (length homes) (length homes)))])
    listings))

(define (birch price . changes)
  (apply houses-test/fixtures:home 1 "12 N Birch Ln" price changes))

(define (alder price . changes)
  (apply houses-test/fixtures:home 2 "20 N Birch Ln" price changes))

(define (look! whole? . homes)
  (let-values ([(new different gone) (houses/store:record-look! search (apply listings homes) whole?)])
    (list new different gone)))

(define (view zpid)
  (let ([home (houses/store:find-home zpid)])
    (list (houses/store:home-view home) (houses/store:home-decision home) (houses/store:home-changed? home))))

(define (prices zpid)
  (let ([home (houses/store:find-home zpid)])
    (list (houses/store:home-was-price home) (houses/store:home-price home))))

(define (history zpid)
  (map cdr (houses/store:home-history (houses/store:find-home zpid))))

(test "a look saves each home once, and its history only when price or status changes"
  (check-equal? '() (houses/store:homes))
  (check-equal? '(2 0 0) (look! #t (birch 300000) (alder 250000)))
  (check-equal? '(0 0 0) (look! #t (birch 300000) (alder 250000)))
  (check-equal? '((300000 "active")) (history 1))
  (check-equal? '(1 2) (map houses/store:home-zpid (houses/store:homes)))
  (check-equal? '(new new #f) (view 1))
  (check-equal? "12 N Birch Ln" (houses/store:home-address (houses/store:find-home 1)))
  (check-equal? #f (houses/store:find-home 3))
  (test-runner:wait-until (lambda () (> changes 0))))

(test "a rejected home stays rejected until its price or status changes"
  (houses/store:decide! 1 'rejected)
  (check-equal? '(rejected rejected #f) (view 1))
  (check-equal? '(0 0 0) (look! #t (birch 300000) (alder 250000)))
  (check-equal? '(rejected rejected #f) (view 1))
  (check-equal? '(0 1 0) (look! #t (birch 290000) (alder 250000)))
  (check-equal? '(changed rejected #t) (view 1))
  (check-equal? '(300000 290000) (prices 1))
  (check-equal? '((300000 "active") (290000 "active")) (history 1))
  (houses/store:decide! 1 'rejected)
  (check-equal? '(rejected rejected #f) (view 1))
  (look! #t (birch 290000 '("homeStatus" . (("marketing" . (("status" . "pending")))))) (alder 250000))
  (check-equal? '(changed rejected #t) (view 1))
  (check-equal? '("active" "pending")
    (let ([home (houses/store:find-home 1)])
      (list (houses/store:home-was-status home) (houses/store:home-status home)))))

(test "a kept home that changes stays kept and is marked"
  (houses/store:decide! 2 'kept)
  (look! #t (birch 290000) (alder 240000))
  (check-equal? '(kept kept #t) (view 2))
  (check-equal? '(250000 240000) (prices 2)))

(test "undo takes back one decision after another"
  (check-equal? 2 (houses/store:undo!))
  (check-equal? '(new new #t) (view 2))
  (check-equal? 1 (houses/store:undo!))
  (check-equal? 1 (houses/store:undo!))
  (check-equal? #f (houses/store:undo!))
  (check-equal? '(new new) (list (car (view 1)) (cadr (view 1)))))

(test "a home missing from a whole look is not listed, and coming back is a change"
  (check-equal? '(0 0 0) (look! #f (birch 290000)))
  (check-equal? "active" (houses/store:home-status (houses/store:find-home 2)))
  (check-equal? '(0 0 1) (look! #t (birch 290000)))
  (check-equal? "not listed" (houses/store:home-status (houses/store:find-home 2)))
  (check-equal? '(0 0 0) (look! #t (birch 290000)))
  (check-equal? '(0 1 0) (look! #t (birch 290000) (alder 240000)))
  (check-equal? '((250000 "active") (240000 "active") (240000 "not listed") (240000 "active")) (history 2)))

(test "a rejected home that only leaves the market stays rejected"
  (houses/store:decide! 1 'rejected)
  (look! #t (alder 240000))
  (check-equal? "not listed" (houses/store:home-status (houses/store:find-home 1)))
  (check-equal? '(rejected rejected #f) (view 1))
  (look! #t (birch 290000) (alder 240000))
  (check-equal? '(rejected rejected #f) (view 1))
  (look! #t (alder 240000))
  (look! #t (birch 270000) (alder 240000))
  (check-equal? '(changed rejected #t) (view 1))
  (check-equal? '(290000 270000) (prices 1))
  (look! #t (alder 240000))
  (check-equal? 'rejected (car (view 1)))
  (houses/store:decide! 1 'rejected)
  (look! #t (birch 270000) (alder 240000))
  (check-equal? '(rejected rejected #f) (view 1))
  (houses/store:undo!)
  (houses/store:undo!))

(test "an undecided home not listed is gone, and a kept one stays kept"
  (look! #t (birch 290000))
  (check-equal? 'gone (car (view 2)))
  (houses/store:decide! 2 'kept)
  (check-equal? 'kept (car (view 2)))
  (check-equal? "not listed" (houses/store:home-status (houses/store:find-home 2)))
  (houses/store:undo!)
  (check-equal? 'gone (car (view 2)))
  (look! #t (birch 290000) (alder 240000))
  (check-equal? 'new (car (view 2))))

(test "a home the search could not have returned is not missing from it"
  (look! #t (birch 290000) (alder 240000) (houses-test/fixtures:home 3 "1 E Elm St" 500000)
    (houses-test/fixtures:home 4 "3 E Elm St" 200000 '("homeType" . "condo")))
  (check-equal? '(0 0 0) (look! #t (birch 290000) (alder 240000)))
  (check-equal? '("active" "active")
    (map (lambda (zpid) (houses/store:home-status (houses/store:find-home zpid))) '(3 4))))

(test "a home without a price is saved, and getting one is a change"
  (look! #f (houses-test/fixtures:home 5 "5 E Elm St" 0))
  (check-equal? #f (houses/store:home-price (houses/store:find-home 5)))
  (houses/store:decide! 5 'rejected)
  (check-equal? '(0 0 0) (look! #f (houses-test/fixtures:home 5 "5 E Elm St" 0)))
  (check-equal? '(rejected rejected #f) (view 5))
  (check-equal? '(0 1 0) (look! #f (houses-test/fixtures:home 5 "5 E Elm St" 150000)))
  (check-equal? '(changed rejected #t) (view 5))
  (check-equal? '(#f 150000) (prices 5)))

(define (words)
  (let ([home (houses/store:find-home 1)])
    (list (map cadr (houses/store:home-notes home)) (houses/store:home-answers home) (houses/store:home-garage home)
          (map houses/store:question-text (houses/store:questions)) (houses/store:home-decision home))))

(define (county! file date garage)
  (houses-test/fixtures:county! file date
    (list (houses-test/fixtures:property "P1" "12 N BIRCH LN" "" "Spokane"))
    (cons (houses-test/fixtures:dwelling "P1")
      (if garage (list (houses-test/fixtures:building "P1" "R02" garage "400")) '()))
    '() (list (houses-test/fixtures:value "P1" "2026" "200000")) '() '()))

(test "what the user wrote is left by a new county file and by every look"
  (let ([file (houses-test/fixtures:path "All.ZIP")])
    (houses/county:build! (county! file "2026-12-01" "DETGAR"))
    (houses/store:note! 1 "roof looks old")
    (houses/store:note! 1 "ask about the sewer")
    (check-equal? 'workshop (houses/fields:add-question! "Workshop?"))
    (houses/store:answer! 1 'workshop 'no)
    (houses/store:answer! 1 'workshop 'yes)
    (houses/store:set-garage! 1 'both)
    (houses/store:decide! 1 'kept)
    (let ([before (words)])
      (check-equal? '(("roof looks old" "ask about the sewer") ((workshop . yes)) both ("Workshop?") kept) before)
      (houses/county:build! (county! file "2026-12-02" #f))
      (check-equal? before (words))
      (look! #t (birch 280000 '("formattedAddress" . (("line1" . "12 N Birch Lane") ("city" . "Spokane")))))
      (check-equal? before (words))
      (check-equal? 'none (houses/county:facts-garage (houses/store:home-facts (houses/store:find-home 1)))))))

(define (facts-of zpid)
  (list-sort (lambda (a b) (string<? (symbol->string (car a)) (symbol->string (car b))))
    (houses/store:home-learned (houses/store:find-home zpid))))

(define (source-of zpid name)
  (let ([db (sqlite-open (string-append (getenv "HOME") "/.local/share/tuna/houses/houses.sqlite"))])
    (let ([source (sqlite-value db "select source from fact where zpid = ? and name = ?" zpid name)])
      (sqlite-close db)
      source)))

(test "a home listed again forgets when it was listed and what Zillow's filters said of it"
  (houses/store:learn! 'zillow
    (map (lambda (name value) (list 1 name value))
      '(listed-before listed-within listed-asked air-conditioning reduced word-shop drive drive-place photo
        zestimate-report)
      '(100 0 "yes" "no" "no" "yes" 10 "1,2" "https://photos.example/1" "An account")))
  (houses/store:learn! 'city '((1 flood "none")))
  (look! #t (birch 270000) (alder 240000))
  (check-equal? 11 (length (facts-of 1)))
  (look! #t (alder 240000))
  (check-equal? "not listed" (houses/store:home-status (houses/store:find-home 1)))
  (check-equal? "not in the search" (houses/text:status-words "not listed"))
  (check-equal? 11 (length (facts-of 1)))
  (look! #t (birch 270000) (alder 240000))
  (check-equal? '((flood . "none") (photo . "https://photos.example/1") (zestimate-report . "An account")) (facts-of 1)))

(test "each fact keeps its source"
  (check-equal? "city" (source-of 1 "flood"))
  (check-equal? "zillow" (source-of 1 "photo"))
  (check-raises assertion-violation? (houses/store:learn! 'county '((1 flood "none")))))

;; Waits for what was spawned on the main thread so far to run.
(define (settle)
  (let ([ran? #f])
    (spawn-task (lambda (restore) (set! ran? #t)))
    (test-runner:wait-until (lambda () ran?))))

(test "a copied photo is kept without a change of its own, which many at once would repeat"
  (settle)
  (let ([before changes])
    (houses/store:save-photo! 2 "https://photos.example/2" (string->utf8 "a photo"))
    (settle)
    (check-equal? before changes)
    (check-equal? "https://photos.example/2" (hashtable-ref (houses/store:learned 'photo) 2 #f))
    (houses/store:announce!)
    (settle)
    (check-equal? (+ before 1) changes)))

(test "a decision, a note or an answer for a home or question that does not exist is refused"
  (check-raises assertion-violation? (houses/store:decide! 99 'kept))
  (check-raises assertion-violation? (houses/store:decide! 1 'maybe))
  (check-raises assertion-violation? (houses/store:note! 99 "lost"))
  (check-raises assertion-violation? (houses/store:answer! 1 'nothing 'yes))
  (check-raises assertion-violation? (houses/store:set-garage! 1 'carport)))
