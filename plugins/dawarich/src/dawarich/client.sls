#!tuna
(plugin (dawarich client))
(import (libcurl) (url) (json)
        (only (datetime) span time-zone local-time-zone current-instant instant->zoned-date-time zoned-date-time->plain-date
          iso8601->instant iso8601->plain-date plain-date->iso8601 plain-date-add plain-date-subtract instant-seconds))

(define-record-type (day %make-day day?)
  (sealed #t)
  (fields date entries
          ;; #f where no trip starts or runs on the day.
          distance unit))

(define-record-type (entry %make-entry entry?)
  (sealed #t)
  (fields kind start end name mode seconds moving-seconds distance
          ;; The date it began, when that was before the day.
          since
          ;; Whether Dawarich doubts that a stop was one, and nobody has confirmed it.
          doubted?
          ;; A stop's (longitude . latitude), or #f.
          position
          ;; A trip's stretches, each a list of (longitude . latitude).
          line))

(define-condition-type &failure &error %make-failure failure?
  (kind failure-kind))

(define (fail kind text)
  "Raises a failure of KIND, a symbol, whose message, TEXT, the page shows."
  (raise (condition (%make-failure kind) (make-who-condition 'dawarich) (make-message-condition text))))

;; The names Dawarich gives a stop it has no place for.
(define %placeholder-names '("Unknown Location" "Suggested place"))

;; A stop is filed under the day it starts, so one that reaches into the day
;; is asked from earlier; a stay of more than these days before it is missed.
(define %days-back 7)

(define %most-bytes (* 64 1024 1024))

(define (%index-of text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (cond
        [(fx> (fx+ i m) n) #f]
        [(string=? (substring text i (fx+ i m)) part) i]
        [else (loop (fx+ i 1))]))))

(define (%without-slashes text)
  (let loop ([n (string-length text)])
    (if (and (fx> n 0) (char=? (string-ref text (fx- n 1)) #\/))
        (loop (fx- n 1))
        (substring text 0 n))))

(define (server-url text)
  "Returns the address TEXT in the form requests take, adding https:// to a bare host, or #f when it is none or names a user, a query or plain HTTP beyond this computer."
  (let* ([u (string->url (if (%index-of text "://") text (string-append "https://" text)))])
    (and u
         (url-host u)
         (let ([host (host->string (url-host u))])
           (and (not (string=? host ""))
                (or (string=? (url-scheme u) "https")
                    ;; Over plain HTTP the key crosses the network as it is, and a
                    ;; proxy would be handed it.
                    (and (string=? (url-scheme u) "http")
                         (member host '("127.0.0.1" "localhost" "[::1]"))
                         (not (exists getenv '("http_proxy" "ALL_PROXY" "all_proxy")))))))
         (string=? "" (url-username u))
         (string=? "" (url-password u))
         (not (url-query u))
         (not (url-fragment u))
         (%without-slashes (url->string u)))))

(define (usable-key? text)
  "Returns whether TEXT can be an API key: visible ASCII, which cannot add a line to a request."
  (and (string? text)
       (fx> (string-length text) 0)
       (for-all (lambda (c) (char<? #\space c #\delete)) (string->list text))))

(define (%host address) (host->string (url-host (string->url address))))

(define (%call-with-server address key procedure)
  "Calls PROCEDURE with a procedure of a path and a query that sends a GET to ADDRESS with KEY and returns the JSON answered and the number of pages."
  (unless (and (string? address) (equal? address (server-url address)))
    (assertion-violation 'dawarich/client "not an address server-url returned"))
  (unless (usable-key? key)
    (assertion-violation 'dawarich/client "not an API key"))
  (let ([client (make-http-client
                  ;; A redirect could lead the key to another host.
                  (http-options [connect-timeout 10000] [idle-timeout 30000] [timeout 120000] [max-redirects 0]))])
    (dynamic-wind
      void
      (lambda () (procedure (lambda (path query) (%get client address key path query))))
      (lambda () (http-client-close! client)))))

(define (%get client address key path query)
  (let* ([url (string-append address path (if (null? query) "" (string-append "?" (alist->form-urlencoded query))))]
         [response
           ;; What the library raises of a request holds its headers, so none of
           ;; it is passed on.
           (guard (c [(http-timeout? c) (fail 'slow (format "Dawarich at ~a did not answer in time" (%host address)))]
                     [(and (http-error? c)
                           (memq (http-error-code c) '(peer-failed-verification ssl-connect-error ssl-cacert-badfile ssl-issuer-error)))
                      (fail 'certificate (format "The certificate of ~a is not trusted" (%host address)))]
                     [(serious-condition? c) (fail 'unreachable (format "Dawarich cannot be reached at ~a" (%host address)))])
             (http-request client "GET" url
               (list (cons "Authorization" (string-append "Bearer " key))
                     '("Accept" . "application/json")
                     '("User-Agent" . "Tuna"))))]
         [status (http-response-status response)])
    (cond
      [(= status 401) (fail 'refused "Dawarich refused the API key")]
      [(memv status '(301 302 303 307 308))
       (fail 'redirect (format "~a redirects elsewhere, which is not followed; give the address Dawarich is at" (%host address)))]
      [(not (= status 200)) (fail 'status (format "Dawarich answered with an error (~a)" status))])
    (let ([body (http-response-body response)])
      (unless (and (bytevector? body) (<= (bytevector-length body) %most-bytes))
        (%fail-damaged))
      (values
        (guard (c [(serious-condition? c) (%fail-damaged)])
          (bytevector->json body))
        (let ([pages (http-response-header response "x-total-pages")])
          (or (and pages (string->number pages 10)) 1))))))

(define (%fail-damaged)
  (fail 'damaged "The answer is not one Dawarich gives"))

(define (%ref object key)
  (cond
    [(and (list? object) (assoc key object)) => (lambda (found) (if (eq? (cdr found) 'null) #f (cdr found)))]
    [else #f]))

(define (%need value test)
  (unless (test value) (%fail-damaged))
  value)

(define (%list value) (vector->list (%need value vector?)))

(define (%object? value) (and (list? value) (for-all pair? value)))

(define (%pages get path query)
  "Returns the answers of all the pages of PATH with QUERY."
  (let next ([page 1])
    (let-values ([(body pages) (get path (cons (cons "page" (number->string page)) query))])
      (cons body (if (< page pages) (next (+ page 1)) '())))))

(define (%date-of time)
  (substring (%need time (lambda (t) (and (string? t) (>= (string-length t) 19) (iso8601->instant t)))) 0 10))

(define (%seconds time) (instant-seconds (iso8601->instant time)))

(define (%midnight? time) (string=? (substring time 11 19) "00:00:00"))

(define (%reaches? end date)
  "Returns whether what ended at END was still going on in DATE."
  (let ([ended (%date-of end)])
    (or (string>? ended date) (and (string=? ended date) (not (%midnight? end))))))

(define (%zone get)
  (let-values ([(body pages) (get "/api/v1/users/me" '())])
    (%need (%ref (%ref (%ref body "user") "settings") "timezone") string?)))

(define (check address key)
  "Asks Dawarich at ADDRESS whether KEY is one of its own, and returns the time zone set there. Raises a failure when it is not. Waits, so call it off the main thread."
  (%call-with-server address key %zone))

(define (today address key)
  "Returns today's date in the time zone set in Dawarich. Waits, so call it off the main thread."
  (%call-with-server address key %today))

(define (%today get)
  (let* ([name (%zone get)]
         ;; A server may name its zone as Rails does, which tzdata does not know.
         [zone (guard (c [#t #f]) (time-zone name))])
    (zoned-date-time->plain-date (instant->zoned-date-time (current-instant) (or zone (local-time-zone))))))

(define (latest-date address key)
  "Returns the latest date that has a trip, or #f when Dawarich has none. Waits, so call it off the main thread."
  (%call-with-server address key %latest-date))

(define (%latest-date get)
  (let next ([page 1])
    (let-values ([(body pages) (get "/api/v1/tracks" (list (cons "page" (number->string page)) (cons "per_page" "50")))])
      ;; Dawarich leaves these out of a day, though it keeps them as tracks.
      (define (phantom? feature)
        (let ([properties (%ref feature "properties")])
          (and (equal? (%ref properties "dominant_mode") "stationary")
               (< (%need (%ref properties "distance") real?) 100))))
      (cond
        [(find (lambda (f) (not (phantom? f))) (%list (%ref body "features")))
         => (lambda (feature)
              (let* ([properties (%ref feature "properties")]
                     [start (%ref properties "start_at")]
                     [end (%ref properties "end_at")]
                     [last (iso8601->plain-date (%date-of end))])
                (if (and (%midnight? end) (string<? (%date-of start) (%date-of end)))
                    (plain-date-subtract last (span [days 1]))
                    last)))]
        [(< page pages) (next (+ page 1))]
        [else #f]))))

(define (fetch-day address key date)
  "Returns the stops and trips of DATE, a plain date, as a day: a date in Dawarich's time zone. Waits, so call it off the main thread."
  (%call-with-server address key
    (lambda (get)
      (guard (c [(failure? c) (raise c)]
                [(serious-condition? c) (%fail-damaged)])
        (%fetch-day get date)))))

(define (%fetch-day get date)
  (let*-values ([(text) (plain-date->iso8601 date)]
                [(timeline pages)
                 (get "/api/v1/timeline"
                   (list (cons "start_at" (string-append (plain-date->iso8601 (plain-date-add date (span [days (- %days-back)]))) "T00:00:00"))
                         (cons "end_at" (string-append text "T23:59:59"))))])
    (let* ([days (%list (%ref timeline "days"))]
           [this (find (lambda (d) (equal? (%ref d "date") text)) days)]
           [visits (apply append
                     (map (lambda (d)
                            (filter (lambda (e)
                                      (and (equal? (%ref e "type") "visit")
                                           (or (eq? d this) (%reaches? (%ref e "ended_at") text))))
                              (%list (%ref d "entries"))))
                       days))]
           [journeys (if this
                         (filter (lambda (e) (equal? (%ref e "type") "journey")) (%list (%ref this "entries")))
                         '())]
           [summary (%ref this "summary")]
           [lines (if (null? journeys) (make-eqv-hashtable) (%lines get text))]
           [places (%visit-places get visits)]
           [entries (append
                      (map (lambda (visit place) (%stop visit place text)) visits places)
                      (map (lambda (journey) (%trip journey (hashtable-ref lines (%ref journey "track_id") '()))) journeys))])
      (%make-day date
        (list-sort (lambda (a b) (< (%seconds (entry-start a)) (%seconds (entry-start b)))) entries)
        (and summary (%need (%ref summary "total_distance") real?))
        (and summary (%need (%ref summary "distance_unit") string?))))))

(define (%name visit)
  (find (lambda (name) (and (string? name) (not (string=? name "")) (not (member name %placeholder-names))))
    (list (%ref visit "name") (%ref (%ref visit "place") "name") (%ref (%ref visit "area") "name"))))

(define (%stop visit position date)
  (let ([start (%ref visit "started_at")] [end (%ref visit "ended_at")])
    (%date-of end)
    (%make-entry 'stop start end
      (%name visit)
      #f
      (* 60 (%need (%ref visit "duration") real?))
      #f #f
      (and (string<? (%date-of start) date) (%date-of start))
      (and (equal? (%ref visit "confidence_band") "low") (not (equal? (%ref visit "status") "confirmed")))
      position '())))

(define (%trip journey line)
  (let ([start (%ref journey "started_at")]
        [end (%ref journey "ended_at")]
        [since (%ref journey "continuation_of_date")])
    (%date-of start)
    (%date-of end)
    (%make-entry 'trip start end #f
      (or (%ref journey "dominant_mode") "unknown")
      ;; A trip that began before the day has the day's share of it.
      (%need (if since (%ref journey "day_duration") (%ref journey "duration")) real?)
      (and (not since) (%ref journey "moving_duration"))
      (%need (if since (%ref journey "day_distance") (%ref journey "distance")) real?)
      since #f #f line)))

(define (%place longitude latitude)
  (%need (cons longitude latitude)
    (lambda (p) (and (real? (car p)) (<= -180 (car p) 180) (real? (cdr p)) (<= -90 (cdr p) 90)))))

(define (%stretch coordinates)
  (map (lambda (c) (%place (vector-ref (%need c vector?) 0) (vector-ref c 1))) (%list coordinates)))

(define (%lines get date)
  "Returns a table of each track of DATE, by its id, to its stretches."
  (let ([table (make-eqv-hashtable)])
    (for-each
      (lambda (body)
        (for-each
          (lambda (feature)
            (let* ([geometry (%ref feature "geometry")]
                   [type (%ref geometry "type")]
                   [coordinates (%ref geometry "coordinates")])
              (hashtable-set! table (%need (%ref (%ref feature "properties") "id") fixnum?)
                (cond
                  [(equal? type "LineString") (list (%stretch coordinates))]
                  [(equal? type "MultiLineString") (map %stretch (%list coordinates))]
                  [else '()]))))
          (%list (%ref body "features"))))
      (%pages get "/api/v1/tracks"
        (list (cons "start_at" (string-append date "T00:00:00"))
              (cons "end_at" (string-append date "T23:59:59"))
              (cons "per_page" "100"))))
    table))

(define (%own-position visit)
  "Returns the position of the place or area of VISIT, or #f."
  (let ([at (or (%ref visit "place") (%ref visit "area"))])
    (and at (%ref at "lng") (%ref at "lat") (%place (%ref at "lng") (%ref at "lat")))))

;; Dawarich gives a stop without a place no position, so it is the mean of
;; the points recorded during it.
(define (%visit-places get visits)
  (let* ([own (map %own-position visits)]
         [spans (fold-right
                  (lambda (visit position rest)
                    (if position
                        rest
                        (cons (vector visit (%seconds (%ref visit "started_at")) (%seconds (%ref visit "ended_at")) 0 0 0) rest)))
                  '() visits own)])
    (unless (null? spans)
      (for-each
        (lambda (body)
          (for-each
            (lambda (point)
              (let ([at (%need (%ref point "timestamp") real?)]
                    [longitude (%coordinate (%ref point "longitude"))]
                    [latitude (%coordinate (%ref point "latitude"))])
                (for-each
                  (lambda (s)
                    (when (<= (vector-ref s 1) at (vector-ref s 2))
                      (vector-set! s 3 (+ (vector-ref s 3) longitude))
                      (vector-set! s 4 (+ (vector-ref s 4) latitude))
                      (vector-set! s 5 (+ (vector-ref s 5) 1))))
                  spans)))
            (%list body)))
        (%pages get "/api/v1/points"
          (list (cons "start_at" (number->string (apply min (map (lambda (s) (vector-ref s 1)) spans))))
                (cons "end_at" (number->string (apply max (map (lambda (s) (vector-ref s 2)) spans))))
                (cons "order" "asc")
                (cons "slim" "true")
                (cons "per_page" "10000")))))
    (map (lambda (visit position)
           (or position
               (let ([s (find (lambda (s) (eq? (vector-ref s 0) visit)) spans)])
                 (and (> (vector-ref s 5) 0)
                      (cons (/ (vector-ref s 3) (vector-ref s 5)) (/ (vector-ref s 4) (vector-ref s 5)))))))
      visits own)))

(define (%coordinate text)
  (%need (and (string? text) (string->number text 10)) real?))
