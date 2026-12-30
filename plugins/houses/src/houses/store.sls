#!tuna
(plugin (houses store))
(import (hooks) (plugins) (sqlite) (only (plugins files) make-folders!) (houses county) (houses zillow))

(hooks:define-hook changed "Called on the main thread after any change to the homes, at most once per batch.")

;; A home as of the last look that returned it, with what the user wrote of
;; it. price and was-price are #f when Zillow gives none. view is new,
;; changed, kept, rejected or gone. changed? says whether price or status, as
;; last listed, differs from was-price and was-status, what they were at the
;; user's last decision, or when the home was first seen. history holds (time price status), notes
;; (time text), answers (question . answer), each oldest first. garage is the
;; user's own answer or #f. facts is the county's facts, or none, ambiguous
;; or no-file. learned maps a fact's name to its value, #f when the source
;; was asked and could not say; the store also keeps each fact's source and
;; when it was learned. permits is a list of (date type category
;; status notes), the latest first, or #f when the city was not asked.
(define-record-type (home %make-home home?)
  (sealed #t)
  (fields zpid region address city state zip latitude longitude price status beds baths area lot type zestimate
          rent photo url broker first-seen last-seen history decision decided-at was-price was-status changed?
          view notes answers garage facts learned permits))

(define-record-type (question %make-question question?)
  (sealed #t)
  (fields name text))

;; What the user wrote and what the sources said are in tables of their own,
;; and no write of a source's touches the user's.
(define %tables
  "create table home (
     zpid integer primary key, region text not null, address text not null, city text not null, state text, zip text,
     latitude real, longitude real, price integer, beds real, baths real, area integer, lot integer,
     type text, zestimate integer, rent integer, photo text, url text, broker text, record text not null,
     first_seen integer not null, last_seen integer not null
   ) strict;
   create table fact (
     zpid integer not null references home, name text not null, value any, source text not null,
     learned integer not null,
     primary key (zpid, name)
   ) strict;
   create table permit (
     parcel text not null, opened text, type text not null, category text, status text, notes text
   ) strict;
   create index permit_parcel on permit (parcel);
   create table permits_asked (parcel text primary key, at integer not null) strict;
   create table observation (
     id integer primary key, zpid integer not null references home, at integer not null, price integer,
     status text not null
   ) strict;
   create index observation_zpid on observation (zpid);
   create table decision (
     id integer primary key, zpid integer not null references home, decision text not null, at integer not null,
     price integer, status text not null, undone integer not null default 0
   ) strict;
   create table note (
     id integer primary key, zpid integer not null references home, at integer not null, text text not null
   ) strict;
   create table question (
     id integer primary key, name text not null unique, text text not null
   ) strict;
   create table answer (
     id integer primary key, zpid integer not null references home, question text not null references question (name),
     answer text not null, at integer not null
   ) strict;
   create table garage (
     id integer primary key, zpid integer not null references home, garage text, at integer not null
   ) strict;
   pragma user_version = 3;")

(define %not-listed "not listed")

(define (%folder) (string-append (plugins:data-folder) "/houses"))
(define (%file) (string-append (%folder) "/houses.sqlite"))

(define %mutex (make-mutex))
(define %ready? #f)
(define %noticed? #f)

(define (%open proc)
  ;; A condition leaves the winder as a value: a guard further out that has
  ;; no clause for it would otherwise enter the body again, the connection
  ;; closed.
  (let ([result
         (let ([db #f])
           (dynamic-wind
             (lambda () (set! db (sqlite-open (%file))))
             (lambda ()
               (guard (c [(not (warning-only? c)) (cons 'raised c)])
                 (sqlite-set-busy-timeout! db 5000)
                 (sqlite-execute db "pragma foreign_keys = on")
                 (cons 'returned (proc db))))
             (lambda () (sqlite-close db))))])
    (if (eq? (car result) 'returned) (cdr result) (raise (cdr result)))))

(define (%set-up!)
  (with-mutex %mutex
    (unless %ready?
      (make-folders! (%folder) #o700)
      (chmod (%folder) #o700)
      (%open
        (lambda (db)
          (sqlite-execute db "pragma journal_mode = wal")
          (sqlite-call-with-transaction db
            (lambda ()
              (let ([version (sqlite-value db "pragma user_version")])
                (cond
                  [(= version 0) (sqlite-execute-script db %tables)]
                  [(not (= version 3))
                   (errorf 'houses "~a was saved by another version of the houses plugin" (%file))]))))))
      (set! %ready? #t))))

;; In a transaction, so that no write comes between one query and the next.
(define (%read proc)
  (%set-up!)
  (%open (lambda (db) (sqlite-call-with-transaction db (lambda () (proc db))))))

(define (announce!)
  "Calls the changed hook on the main thread, for a change the store did not make, such as a new county file."
  (when (with-mutex %mutex (and (not %noticed?) (begin (set! %noticed? #t) #t)))
    (spawn-task
      (lambda (restore)
        (with-mutex %mutex (set! %noticed? #f))
        (changed)))))

(define (%commit proc)
  (%set-up!)
  (with-mutex %mutex
    (%open (lambda (db) (sqlite-call-with-transaction db (lambda () (proc db)))))))

(define (%write proc)
  (let ([result (%commit proc)])
    (announce!)
    result))

(define (%now) (time-second (current-time 'time-utc)))

(define (%current db zpid)
  (or (sqlite-row db "select price, status from observation where zpid = ? order by id desc limit 1" zpid)
      (assertion-violation 'houses/store "no such home" zpid)))

;; A decision keeps what the home was last listed at, so that one that only
;; leaves the market and comes back as it was has not changed.
(define (%listed db zpid)
  (%current db zpid)
  (sqlite-row db "select price, status from observation where zpid = ? and status <> ? order by id desc limit 1"
    zpid %not-listed))

(define (%observe! db zpid at price status)
  (sqlite-execute db "insert into observation (zpid, at, price, status) values (?, ?, ?, ?)" zpid at price status))

;; What Zillow's filters told of a home is of the listing it then had, and
;; most are asked once.
(define %listing-facts
  (append (map car houses/zillow:changing-facts) (map car houses/zillow:listed-facts) (map car houses/zillow:word-facts)
    '(listed-before listed-within listed-asked drive drive-place)))

(define (%forget! db zpid)
  (for-each
    (lambda (name) (sqlite-execute db "delete from fact where zpid = ? and name = ?" zpid (symbol->string name)))
    %listing-facts))

(define (%save! db region at listing)
  (let* ([zpid (houses/zillow:listing-zpid listing)]
         [last (sqlite-row db "select price, status from observation where zpid = ? order by id desc limit 1" zpid)]
         [price (houses/zillow:listing-price listing)]
         [status (houses/zillow:listing-status listing)]
         [real (lambda (v) (and v (inexact v)))]
         [integer (lambda (v) (and v (exact (round v))))])
    (sqlite-execute db
      "insert into home values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
       on conflict (zpid) do update set region = excluded.region, address = excluded.address, city = excluded.city,
         state = excluded.state, zip = excluded.zip, latitude = excluded.latitude, longitude = excluded.longitude,
         price = excluded.price, beds = excluded.beds, baths = excluded.baths, area = excluded.area,
         lot = excluded.lot, type = excluded.type, zestimate = excluded.zestimate, rent = excluded.rent,
         photo = excluded.photo, url = excluded.url, broker = excluded.broker, record = excluded.record,
         last_seen = excluded.last_seen"
      zpid region (houses/zillow:listing-address listing) (houses/zillow:listing-city listing) (houses/zillow:listing-state listing) (houses/zillow:listing-zip listing)
      (real (houses/zillow:listing-latitude listing)) (real (houses/zillow:listing-longitude listing)) price (real (houses/zillow:listing-beds listing))
      (real (houses/zillow:listing-baths listing)) (integer (houses/zillow:listing-area listing)) (houses/zillow:listing-lot listing) (houses/zillow:listing-type listing)
      (integer (houses/zillow:listing-zestimate listing)) (integer (houses/zillow:listing-rent listing)) (houses/zillow:listing-photo listing)
      (houses/zillow:listing-url listing) (houses/zillow:listing-broker listing)
      (houses/zillow:listing-record listing) at at)
    (cond
      [(not last) (%observe! db zpid at price status) 'new]
      [(and (equal? price (vector-ref last 0)) (string=? status (vector-ref last 1))) #f]
      [else
       (when (string=? (vector-ref last 1) %not-listed) (%forget! db zpid))
       (%observe! db zpid at price status)
       'changed])))

;; Only a home the search could have returned is missing from it: one
;; outside its region, types or prices is not known to be gone.
(define (%mark-gone! db search seen at)
  (let ([types (houses/zillow:search-types search)]
        [lowest (houses/zillow:search-lowest search)]
        [highest (houses/zillow:search-highest search)])
    (fold-left
      (lambda (gone row)
        (let* ([zpid (vector-ref row 0)]
               [last (%current db zpid)]
               [price (vector-ref last 0)])
          (if (or (hashtable-contains? seen zpid)
                  (string=? (vector-ref last 1) %not-listed)
                  (not (member (vector-ref row 1) types))
                  (and lowest (or (not price) (< price lowest)))
                  (and highest price (> price highest)))
              gone
              (begin (%observe! db zpid at price %not-listed) (+ gone 1)))))
      0
      (sqlite-rows db "select zpid, type from home where region = ?" (houses/zillow:search-region search)))))

(define (record-look! search listings whole?)
  "Saves what a look for SEARCH returned and returns how many homes are new, how many changed price or status, and how many the search no longer returns. A home is marked so only when WHOLE? says the listings are all the search matches. A home returned again after that forgets what Zillow's filters said of it."
  (let ([tally
         (%write
           (lambda (db)
             (let ([at (%now)]
                   [seen (make-eqv-hashtable)]
                   [new 0]
                   [different 0])
               (for-each
                 (lambda (listing)
                   (hashtable-set! seen (houses/zillow:listing-zpid listing) #t)
                   (case (%save! db (houses/zillow:search-region search) at listing)
                     [(new) (set! new (+ new 1))]
                     [(changed) (set! different (+ different 1))]))
                 listings)
               (list new different (if whole? (%mark-gone! db search seen at) 0)))))])
    (apply values tally)))

(define (%grouped db sql item)
  (let ([table (make-eqv-hashtable)])
    (for-each
      (lambda (row)
        (hashtable-update! table (vector-ref row 0) (lambda (items) (cons (item row) items)) '()))
      (sqlite-rows db sql))
    (lambda (zpid) (reverse (hashtable-ref table zpid '())))))

(define (%permits db)
  (let ([asked (make-hashtable string-hash string=?)])
    (for-each (lambda (row) (hashtable-set! asked (vector-ref row 0) '()))
      (sqlite-rows db "select parcel from permits_asked"))
    (for-each
      (lambda (row)
        (hashtable-update! asked (vector-ref row 0) (lambda (all) (cons (cdr (vector->list row)) all)) '()))
      (sqlite-rows db "select parcel, opened, type, category, status, notes from permit order by opened"))
    (lambda (parcel) (hashtable-ref asked parcel #f))))

(define (%load db lookup where . arguments)
  (define histories
    (%grouped db "select zpid, at, price, status from observation order by id"
      (lambda (row) (list (vector-ref row 1) (vector-ref row 2) (vector-ref row 3)))))
  (define decisions
    (%grouped db "select zpid, decision, at, price, status from decision where undone = 0 order by id"
      (lambda (row) row)))
  (define notes
    (%grouped db "select zpid, at, text from note order by id"
      (lambda (row) (list (vector-ref row 1) (vector-ref row 2)))))
  (define answers
    (%grouped db "select zpid, question, answer from answer order by id"
      (lambda (row) (cons (string->symbol (vector-ref row 1)) (string->symbol (vector-ref row 2))))))
  (define garages
    (%grouped db "select zpid, garage from garage order by id"
      (lambda (row) (and (vector-ref row 1) (string->symbol (vector-ref row 1))))))
  (define learned
    (%grouped db "select zpid, name, value from fact"
      (lambda (row) (cons (string->symbol (vector-ref row 1)) (vector-ref row 2)))))
  (define permits (%permits db))
  (map
    (lambda (row)
      (define (at i) (vector-ref row i))
      (define zpid (at 0))
      (let* ([history (histories zpid)]
             [current (car (reverse history))]
             [gone? (string=? %not-listed (caddr current))]
             [listed (find (lambda (seen) (not (string=? %not-listed (caddr seen)))) (reverse history))]
             [decided (let ([all (decisions zpid)]) (and (pair? all) (car (reverse all))))]
             [decision (if decided (string->symbol (vector-ref decided 1)) 'new)]
             [was-price (if decided (vector-ref decided 3) (cadr (car history)))]
             [was-status (if decided (vector-ref decided 4) (caddr (car history)))]
             [changed? (not (and (equal? was-price (cadr listed)) (string=? was-status (caddr listed))))]
             [latest (fold-left
                       (lambda (all answer) (cons answer (remp (lambda (a) (eq? (car a) (car answer))) all)))
                       '()
                       (answers zpid))]
             [garage (let ([all (garages zpid)]) (and (pair? all) (car (reverse all))))]
             [facts (lookup (at 2) (at 3))])
        (%make-home zpid (at 1) (at 2) (at 3) (at 4) (at 5) (at 6) (at 7) (cadr current) (caddr current) (at 9) (at 10)
          (at 11) (at 12) (at 13) (at 14) (at 15) (at 16) (at 17) (at 18) (at 19) (at 20) history decision
          (and decided (vector-ref decided 2)) was-price was-status changed?
          (cond
            [(and gone? (eq? decision 'new)) 'gone]
            [(and (not gone?) changed? (eq? decision 'rejected)) 'changed]
            [else decision])
          (notes zpid) (reverse latest) garage facts (learned zpid)
          (and (houses/county:facts? facts) (permits (houses/county:facts-parcel facts))))))
    (apply sqlite-rows db
      (string-append "select zpid, region, address, city, state, zip, latitude, longitude, price, beds, baths, area,
                        lot, type, zestimate, rent, photo, url, broker, first_seen, last_seen
                      from home " where " order by zpid")
      arguments)))

(define (home-place home)
  "Returns HOME's longitude and latitude as a pair, or #f."
  (and (home-latitude home) (home-longitude home) (cons (home-longitude home) (home-latitude home))))

(define (homes)
  "Returns every home ever seen, with the county's facts."
  (houses/county:call-with-lookup
    (lambda (lookup)
      (%read (lambda (db) (%load db lookup ""))))))

(define (find-home zpid)
  "Returns the home of ZPID, or #f."
  (houses/county:call-with-lookup
    (lambda (lookup)
      (let ([found (%read (lambda (db) (%load db lookup "where zpid = ?" zpid)))])
        (and (pair? found) (car found))))))

(define (learned name)
  "Returns a table from a home's zpid to the value of its fact NAME, for the homes the fact was asked for."
  (%read
    (lambda (db)
      (let ([table (make-eqv-hashtable)])
        (for-each (lambda (row) (hashtable-set! table (vector-ref row 0) (vector-ref row 1)))
          (sqlite-rows db "select zpid, value from fact where name = ?" (symbol->string name)))
        table))))

(define (%record! db source facts)
  (let ([at (%now)])
    (for-each
      (lambda (fact)
        (sqlite-execute db "insert or replace into fact (zpid, name, value, source, learned) values (?, ?, ?, ?, ?)"
          (car fact) (symbol->string (cadr fact)) (caddr fact) (symbol->string source) at))
      facts)))

(define (learn! source facts)
  "Records facts SOURCE, zillow or city, told, a list of (zpid name value), each value a string, an exact integer or #f when the source could not say."
  (unless (memq source '(zillow city))
    (assertion-violation 'houses/store:learn! "not zillow or city" source))
  (%write (lambda (db) (%record! db source facts))))

(define (save-permits! parcels permits)
  "Records the city's permits of PARCELS, each of PERMITS a list of (parcel date type category status notes)."
  (%write
    (lambda (db)
      (let ([at (%now)])
        (for-each
          (lambda (parcel)
            (sqlite-execute db "delete from permit where parcel = ?" parcel)
            (sqlite-execute db "insert or replace into permits_asked (parcel, at) values (?, ?)" parcel at))
          parcels)
        (for-each
          (lambda (permit)
            (apply sqlite-execute db "insert into permit (parcel, opened, type, category, status, notes) values (?, ?, ?, ?, ?, ?)"
              permit))
          permits)))))

(define (photo-file zpid)
  "Returns where the copy of the photo of the home of ZPID is kept."
  (string-append (%folder) "/photos/" (number->string zpid) ".jpg"))

(define (save-photo! zpid url bytes)
  "Keeps BYTES, the photo at URL, as the copy of the home of ZPID. Many are copied at a time, so the changed hook is not called; announce! calls it."
  (%set-up!)
  (make-folders! (path-parent (photo-file zpid)) #o700)
  (let ([part (string-append (photo-file zpid) ".part")])
    (call-with-port (open-file-output-port part (file-options no-fail))
      (lambda (out) (put-bytevector out bytes)))
    (rename-file part (photo-file zpid)))
  (%commit (lambda (db) (%record! db 'zillow (list (list zpid 'photo url))))))

(define (decide! zpid decision)
  "Records the user's decision on the home of ZPID: new, kept or rejected."
  (unless (memq decision '(new kept rejected))
    (assertion-violation 'houses/store:decide! "not new, kept or rejected" decision))
  (%write
    (lambda (db)
      (let ([listed (%listed db zpid)])
        (sqlite-execute db "insert into decision (zpid, decision, at, price, status) values (?, ?, ?, ?, ?)"
          zpid (symbol->string decision) (%now) (vector-ref listed 0) (vector-ref listed 1))))))

(define (undo!)
  "Takes back the user's last decision not yet taken back, and returns the zpid of its home, or #f when there is none."
  (%write
    (lambda (db)
      (let ([last (sqlite-row db "select id, zpid from decision where undone = 0 order by id desc limit 1")])
        (and last
             (begin
               (sqlite-execute db "update decision set undone = 1 where id = ?" (vector-ref last 0))
               (vector-ref last 1)))))))

(define (note! zpid text)
  "Adds a note of the user's to the home of ZPID."
  (unless (string? text) (assertion-violation 'houses/store:note! "not a string" text))
  (%write
    (lambda (db)
      (%current db zpid)
      (sqlite-execute db "insert into note (zpid, at, text) values (?, ?, ?)" zpid (%now) text))))

(define (questions)
  "Returns the user's questions, the oldest first."
  (%read
    (lambda (db)
      (map (lambda (row) (%make-question (string->symbol (vector-ref row 0)) (vector-ref row 1)))
        (sqlite-rows db "select name, text from question order by id")))))

(define (save-question! name text)
  "Adds a question under NAME. houses/fields:add-question! is what makes a name."
  (%write
    (lambda (db)
      (sqlite-execute db "insert into question (name, text) values (?, ?)" (symbol->string name) text))))

(define (answer! zpid name answer)
  "Records the user's answer, yes, no or unknown, to the question NAME for the home of ZPID."
  (unless (memq answer '(yes no unknown))
    (assertion-violation 'houses/store:answer! "not yes, no or unknown" answer))
  (%write
    (lambda (db)
      (%current db zpid)
      (unless (sqlite-row db "select 1 from question where name = ?" (symbol->string name))
        (assertion-violation 'houses/store:answer! "no such question" name))
      (sqlite-execute db "insert into answer (zpid, question, answer, at) values (?, ?, ?, ?)"
        zpid (symbol->string name) (symbol->string answer) (%now)))))

(define (set-garage! zpid garage)
  "Records the user's own answer to what garage the home of ZPID has, none, attached, detached or both, which stands over the county's; #f takes it back."
  (unless (memq garage '(#f none attached detached both))
    (assertion-violation 'houses/store:set-garage! "not none, attached, detached, both or #f" garage))
  (%write
    (lambda (db)
      (%current db zpid)
      (sqlite-execute db "insert into garage (zpid, garage, at) values (?, ?, ?)"
        zpid (and garage (symbol->string garage)) (%now)))))
