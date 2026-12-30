#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (layout) (views) (houses) (houses county) (houses page)
        (houses store) (houses zillow) (houses-test fixtures) (json))

(define (look! . prices)
  (let-values ([(listings total shown)
                (houses/zillow:parse-reply
                  (houses-test/fixtures:reply
                    (map (lambda (zpid line price) (houses-test/fixtures:home zpid line price))
                      '(1 2) '("12 N Birch Ln" "31 E Cedar Rd") prices)
                    2 2))])
    (houses/store:record-look! (houses/zillow:make-search "Spokane, WA" #f 425000 '("singleFamily")) listings #t)))

(define (shown-buffer) (buffers:name (views:buffer (layout:selected-view))))

(define (texts class)
  (map test-user:element-text (test-user:elements (test-user:screen) class)))

(define (text class) (apply string-append (texts class)))

(define (says? class part)
  (let ([text (text class)] [n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length text))
           (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(define (section part)
  (find (lambda (e) (equal? part (test-user:element-attribute e "data-part")))
    (test-user:elements (test-user:screen) "houses-section")))

(define (page-map-labels)
  (let walk ([x (car (test-user:elements (test-user:screen) "houses-page-map"))])
    (cond
      [(not (pair? x)) #f]
      [(eq? (car x) 'tuna-map)
       (map (lambda (point) (vector-ref point 2))
         (vector->list (string->json (test-user:element-attribute x "points"))))]
      [else (exists walk x)])))

(define (buttons)
  (map (lambda (e) (test-user:element-attribute e "title"))
    (test-user:elements (test-user:screen) "ui-button")))

(define (garage-source)
  (test-user:element-attribute
    (find (lambda (e) (says? "houses-fact" (test-user:element-text e))) (test-user:elements (test-user:screen) "houses-fact"))
    "title"))

(look! 200000 400000)
(houses/county:build! (houses-test/fixtures:small-county! (houses-test/fixtures:path "All.ZIP")))

(test "RET goes into the page, which shows the home's price and facts, with the one map beside the list"
  (test-user:show! "|")
  (commands:run houses:houses)
  (test-user:settle)
  (test-user:press! "RET")
  (check-equal? "*House*" (shown-buffer))
  (check (says? "houses-address" "12 N Birch Ln"))
  (check (says? "houses-price" "$200k"))
  (check (says? "houses-facts" "detached, 576 sqft"))
  (check (section "history"))
  (check (not (section "yours")))
  (check-equal? '() (texts "houses-decision"))
  (check-equal? '() (texts "houses-reason"))
  (check-equal? '() (texts "houses-page-map")))

(test "a home the county has no record of says so"
  (test-user:press! "n")
  (check (says? "houses-address" "31 E Cedar Rd"))
  (check (says? "houses-reason" "no record of its matches this address"))
  (test-user:press! "p"))

(test "your garage answer is the garage shown, with what the county says in its tooltip when it differs"
  (houses/store:set-garage! 1 'none)
  (test-user:settle)
  (check-equal? "Your answer; the county says detached" (garage-source)))

(test "your notes stand under Yours"
  (houses/store:note! 1 "Roof looks old")
  (test-user:settle)
  (check (says? "houses-note" "Roof looks old"))
  (check (section "yours")))

(test "the page's buttons name their keys, and k keeps the home and shows the next; a kept home whose price fell says what it was then"
  (check-equal? '(#\k #\x #\e #\b)
    (map (lambda (title) (string-ref title (- (string-length title) 1))) (buttons)))
  (test-user:press! "k")
  (check-equal? 'kept (houses/store:home-decision (houses/store:find-home 1)))
  (check (says? "houses-address" "31 E Cedar Rd"))
  (look! 180000 400000)
  (houses/page:open! (houses/store:find-home 1))
  (test-user:settle)
  (check (says? "houses-price" "$180k"))
  (check (says? "houses-was" "↓ was $200k"))
  (check (says? "houses-decision" "when it was $200k")))

(test "a page with no map beside it holds its own, labelled ? for a price not known"
  (commands:run houses:quit)
  (test-user:show! "|")
  (look! 180000 0)
  (houses/page:open! (houses/store:find-home 2))
  (layout:switch-to-buffer (houses/page:buffer))
  (houses/page:refresh!)
  (test-user:settle)
  (check (says? "houses-price" "Price ?"))
  (check-equal? '("?") (page-map-labels)))
