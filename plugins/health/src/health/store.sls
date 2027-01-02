#!tuna
(plugin (health store))
(import (health days) (on-thread) (hooks) (plugins) (sqlite) (digest) (json)
        (only (datetime) time-zone local-time-zone make-instant instant->zoned-date-time zoned-date-time-offset))

;; Every time is in milliseconds since 1970 UTC.

(define %self (current-owner))

(hooks:define-hook changed "Called on the main thread after a delivery or a change to the paired phones.")

(define-record-type (%sample %make-sample sample?)
  (sealed #t)
  (fields type uid start end zone app number second low high unit label fields children combine? supersedes?))

(define %sample-options '(end zone app number second low high unit label fields children combine supersedes))

(define (sample type uid start options)
  "Makes a record of TYPE that its source calls UID, at START. OPTIONS is an association list: end, the zone and app as strings; number, second, low and high as reals; unit and label as strings; fields, an association list kept as JSON; children, a list of records that are exactly this one's; combine, to add this bucket to one stored by the same phone; supersedes, to drop the older records of this type and phone that it overlaps."
  (unless (and (string? type) (string? uid) (fixnum? start))
    (assertion-violation 'health/store:sample "not a type, an id and a time" type uid start))
  (for-each (lambda (o)
              (unless (memq (car o) %sample-options) (assertion-violation 'health/store:sample "not an option" (car o))))
    options)
  (let ([ref (lambda (name) (cond [(assq name options) => cdr] [else #f]))])
    (%make-sample type uid start (ref 'end) (ref 'zone) (ref 'app) (ref 'number) (ref 'second) (ref 'low) (ref 'high)
      (ref 'unit) (ref 'label) (or (ref 'fields) '()) (ref 'children) (ref 'combine) (ref 'supersedes))))

(define-record-type (%delivery %make-delivery delivery?)
  (sealed #t)
  (fields (immutable built delivery-built) (immutable sequence delivery-sequence) (immutable device delivery-device)
          (immutable samples delivery-samples) (immutable deletions delivery-deletions) (immutable totals delivery-totals)
          (immutable keep? delivery-keep?) (immutable answer delivery-answer)))

(define (delivery built sequence device samples deletions totals)
  "Makes what one payload holds. BUILT is when the sender built it and SEQUENCE its number or #f; DELETIONS is a list of (type . uid) and TOTALS a list of (type date number unit), DATE being YYYY-MM-DD."
  (unless (and (fixnum? built) (or (not sequence) (fixnum? sequence)) (list? samples) (for-all sample? samples)
               (list? deletions) (list? totals))
    (assertion-violation 'health/store:delivery "not the parts of a delivery"))
  (%make-delivery built sequence device samples deletions totals #t #f))

(define (test-delivery device answer)
  "Makes a delivery that holds no data and is not kept. ANSWER is called with the phone's secret and the request's signature and returns the body of the reply."
  (unless (procedure? answer) (assertion-violation 'health/store:test-delivery "not a procedure" answer))
  (%make-delivery 0 #f device '() '() '() #f answer))

(define-record-type (%phone %make-phone phone?)
  (sealed #t)
  (fields (immutable id phone-id) (immutable source phone-source) (immutable secret phone-secret)
          (immutable device phone-device) (immutable created phone-created) (immutable seen phone-seen)))

(define-record-type (%kind %make-kind kind?)
  (sealed #t)
  (fields (immutable name kind-name) (immutable unit kind-unit) (immutable count kind-count) (immutable time kind-time)
          (immutable number kind-number) (immutable second kind-second) (immutable label kind-label)
          (immutable total-date kind-total-date) (immutable total kind-total)))

(define %version 2)

(define %schema
  "create table phone (
     id integer primary key autoincrement, source text not null, secret text, device text,
     created integer not null, seen integer
   ) strict;
   create table type (
     id integer primary key, name text not null unique, unit text, child integer not null default 0,
     count integer not null default 0, newest integer, number real, second real, label integer
   ) strict;
   create table label (id integer primary key, text text not null unique) strict;
   create table payload (
     id integer primary key, hash blob not null unique, phone integer not null references phone,
     received integer not null, built integer not null, sequence integer, body blob not null
   ) strict;
   create table record (
     type integer not null, start integer not null, uid blob not null, ended integer,
     number real, second real, low real, high real, zone integer, app integer, label integer, parent blob,
     payload integer not null, fields text,
     primary key (type, start, uid)
   ) strict, without rowid;
   create unique index record_uid on record (uid, type);
   create index record_parent on record (parent) where parent is not null;
   create table deleted (
     uid blob not null, type integer not null, phone integer not null, sequence integer, built integer not null,
     primary key (uid, type)
   ) strict, without rowid;
   create table total (
     type integer not null, date text not null, phone integer not null, number real not null,
     sequence integer, built integer not null,
     primary key (type, date, phone)
   ) strict, without rowid;
   create table hour (
     type integer not null, hour integer not null, n integer not null, sum real, low real, high real,
     first integer not null, second_sum real, second_n integer not null,
     primary key (type, hour)
   ) strict, without rowid;
   -- A day's figures, one row for each app or device that recorded in it, so
   -- that a day with no total from a phone is added up from one of them.
   create table day (
     type integer not null, day integer not null, app integer not null, n integer not null, nn integer not null,
     sum real, low real, high real, second_sum real, second_n integer not null,
     primary key (type, day, app)
   ) strict, without rowid;")

(define %hour-ms 3600000)

(define (%folder) (string-append (plugins:data-folder) "/health"))

(define (%database) (string-append (%folder) "/health.sqlite"))

(define %setup-mutex (make-mutex))
;; Held around each write, so this Tuna's writers never wait inside SQLite.
(define %write-mutex (make-mutex))
(define %ready? #f)

(define (%make-folder! path)
  (unless (file-directory? path)
    (%make-folder! (path-parent path))
    (guard (c [(file-directory? path) (void)])
      (mkdir path #o700))))

;; A condition leaves the winder as a value: a guard further out that has no
;; clause for it would otherwise enter the body again, the connection closed.
(define (%with-database proc)
  (let ([result
         (let ([db #f])
           (dynamic-wind
             (lambda () (set! db (sqlite-open (%database) (sqlite-open-options read-write))))
             (lambda ()
               (guard (c [(not (warning-only? c)) (cons 'raised c)])
                 (sqlite-set-busy-timeout! db 5000)
                 (call-with-values (lambda () (proc db)) (lambda results (cons 'returned results)))))
             (lambda () (sqlite-close db))))])
    (if (eq? (car result) 'returned)
        (apply values (cdr result))
        (raise (cdr result)))))

(define (%write db thunk)
  (with-mutex %write-mutex
    (sqlite-call-with-transaction db thunk (sqlite-transaction-mode immediate))))

(define %zones (make-hashtable string-hash string=?))
(define %zones-mutex (make-mutex))

(define (%zone-named name)
  (with-mutex %zones-mutex
    (or (hashtable-ref %zones name #f)
        (let ([zone (guard (c [#t 'unknown]) (time-zone name))])
          (hashtable-set! %zones name zone)
          zone))))

(define (%fixed-offset text)
  "Returns the milliseconds ahead of UTC that TEXT gives as Z, +02:00 or -0700, or #f, as for a zone's name."
  (let ([n (string-length text)])
    (cond
      [(string=? text "Z") 0]
      [else
       (and (>= n 5) (memv (string-ref text 0) '(#\+ #\-))
         (let ([hours (string->number (substring text 1 3) 10)]
               [minutes (string->number (substring text (- n 2) n) 10)])
           (and (fixnum? hours) (fixnum? minutes)
                (* (if (char=? (string-ref text 0) #\-) -1 1) (+ (* 60 hours) minutes) 60000))))])))

(define (%offset ms zone)
  "Returns how far the clock of ZONE stood ahead of UTC at MS, in milliseconds; a record that names no zone is told by this computer's."
  (or (and zone (%fixed-offset zone))
      (let* ([named (and zone (%zone-named zone))]
             ;; Chez's time-utc->date faults when two threads ask for local
             ;; time at once, and records are read on several.
             [zone (if (and named (not (eq? named 'unknown))) named (local-time-zone))])
        (* 1000 (zoned-date-time-offset (instant->zoned-date-time (make-instant (div ms 1000) 0) zone))))))

(define (%local-day ms zone) (div (+ ms (%offset ms zone)) ms-a-day))

(define (%zone-texts db)
  (let ([texts (make-eqv-hashtable)])
    (for-each (lambda (row) (hashtable-set! texts (vector-ref row 0) (vector-ref row 1)))
      (sqlite-rows db "select id, text from label"))
    texts))

;; Zones are at most this far from UTC, and a night is shorter than this.
(define %zone-reach (* 14 %hour-ms))
(define %night-reach (* 48 %hour-ms))

;; A night belongs to the day it ends.
(define (%night? db type)
  (and (sqlite-row db "select 1 from type where id = ? and name = 'sleep'" type) #t))

(define (%summarise-days! db type first last texts)
  (let* ([night? (%night? db type)]
         [rows (sqlite-rows db
                 (string-append
                   "select " (if night? "coalesce(ended, start)" "start") " / 900000, zone, coalesce(app, 0),
                      count(*), count(number), sum(number), min(coalesce(low, number)), max(coalesce(high, number)),
                      sum(second), count(second)
                      from record where type = ? and start >= ? and start < ? group by 1, 2, 3")
                 type (- (* first ms-a-day) %zone-reach (if night? %night-reach 0)) (+ (* (+ last 1) ms-a-day) %zone-reach))]
         [days (make-hashtable equal-hash equal?)])
    (for-each
      (lambda (row)
        (let ([day (%local-day (* 900000 (vector-ref row 0))
                     (and (vector-ref row 1) (hashtable-ref texts (vector-ref row 1) #f)))])
          (when (<= first day last)
            (let* ([key (cons day (vector-ref row 2))]
                   [sum (vector-ref row 5)] [low (vector-ref row 6)] [high (vector-ref row 7)]
                   [so-far (or (hashtable-ref days key #f) (vector 0 0 #f #f #f #f 0))]
                   [add (lambda (a b) (if (and a b) (+ a b) (or a b)))])
              (vector-set! so-far 0 (+ (vector-ref so-far 0) (vector-ref row 3)))
              (vector-set! so-far 1 (+ (vector-ref so-far 1) (vector-ref row 4)))
              (vector-set! so-far 2 (add (vector-ref so-far 2) sum))
              (vector-set! so-far 3 (if (and low (vector-ref so-far 3)) (min low (vector-ref so-far 3)) (or low (vector-ref so-far 3))))
              (vector-set! so-far 4 (if (and high (vector-ref so-far 4)) (max high (vector-ref so-far 4)) (or high (vector-ref so-far 4))))
              (vector-set! so-far 5 (add (vector-ref so-far 5) (vector-ref row 8)))
              (vector-set! so-far 6 (+ (vector-ref so-far 6) (vector-ref row 9)))
              (hashtable-set! days key so-far)))))
      rows)
    (sqlite-execute db "delete from day where type = ? and day >= ? and day <= ?" type first last)
    (let-values ([(keys values) (hashtable-entries days)])
      (vector-for-each
        (lambda (key v)
          (sqlite-execute db "insert into day values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)" type (car key) (cdr key)
            (vector-ref v 0) (vector-ref v 1) (vector-ref v 2) (vector-ref v 3) (vector-ref v 4) (vector-ref v 5) (vector-ref v 6)))
        keys values))))

(define (%make-tables! db)
  (sqlite-execute db "create table if not exists shape (version integer not null) strict")
  (let ([shape (sqlite-row db "select version from shape")])
    (cond
      [(not shape)
       (sqlite-execute-script db %schema)
       (sqlite-execute db "insert into shape values (?)" %version)]
      [(> (vector-ref shape 0) %version)
       (errorf 'health "The health data was written by a newer version of the health plugin")]
      [(< (vector-ref shape 0) %version)
       (errorf 'health "The health data in ~a has an older layout, which this version of the health plugin cannot read"
         (%database))])))

(define (%set-up!)
  (with-mutex %setup-mutex
    (unless %ready?
      (%make-folder! (%folder))
      (chmod (%folder) #o700)
      (unless (file-exists? (%database))
        (close-port (open-file-output-port (%database)
                      (file-options no-fail no-truncate perm-no-group-read perm-no-group-write
                                    perm-no-other-read perm-no-other-write))))
      (%with-database
        (lambda (db)
          (sqlite-execute db "pragma journal_mode = wal")
          (%write db (lambda () (%make-tables! db)))))
      (set! %ready? #t))))

(define (%with proc)
  (%set-up!)
  (%with-database proc))

;; For what the user interface asks on the main thread.
(define (%call proc) (on-thread:call (lambda () (%with proc))))

(define (%tell!) (call-as-owner %self (lambda () (spawn-task (lambda (restore) (changed))))))

(define (%now-ms)
  (let ([t (current-time 'time-utc)])
    (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))

;; A uuid takes 17 bytes and not 36, as each is kept twice and a watch makes
;; millions. The first byte says how to write it again: 0 for any other id,
;; 1 for a lower-case uuid, 2 for an upper-case one. What follows a uuid,
;; as the sample number in "uuid#123", stays as text.

(define (%hex-value c)
  (cond
    [(char<=? #\0 c #\9) (fx- (char->integer c) 48)]
    [(char<=? #\a c #\f) (fx- (char->integer c) 87)]
    [(char<=? #\A c #\F) (fx- (char->integer c) 55)]
    [else #f]))

(define (%uuid-case s)
  (and (fx>= (string-length s) 36)
       (or (fx= (string-length s) 36) (char=? (string-ref s 36) #\#))
       (let loop ([i 0] [lower? #f] [upper? #f])
         (cond
           [(fx= i 36) (and (not (and lower? upper?)) (if upper? 2 1))]
           [(memv i '(8 13 18 23)) (and (char=? (string-ref s i) #\-) (loop (fx+ i 1) lower? upper?))]
           [else
            (let ([c (string-ref s i)])
              (and (%hex-value c)
                   (loop (fx+ i 1) (or lower? (and (char-lower-case? c) #t)) (or upper? (and (char-upper-case? c) #t)))))]))))

(define (%join . parts)
  (let ([out (make-bytevector (fold-left (lambda (n p) (fx+ n (bytevector-length p))) 0 parts))])
    (fold-left (lambda (at p) (bytevector-copy! p 0 out at (bytevector-length p)) (fx+ at (bytevector-length p))) 0 parts)
    out))

(define (%key uid)
  (let ([letters (%uuid-case uid)])
    (if letters
        (let ([out (make-bytevector 17)])
          (bytevector-u8-set! out 0 letters)
          (let loop ([i 0] [j 1])
            (when (fx< i 36)
              (if (char=? (string-ref uid i) #\-)
                  (loop (fx+ i 1) j)
                  (begin
                    (bytevector-u8-set! out j
                      (fx+ (fx* 16 (%hex-value (string-ref uid i))) (%hex-value (string-ref uid (fx+ i 1)))))
                    (loop (fx+ i 2) (fx+ j 1))))))
          (%join out (string->utf8 (substring uid 36 (string-length uid)))))
        (%join (bytevector 0) (string->utf8 uid)))))

;; Where a payload stands among its phone's: the order in which the phone
;; built them, which is not the order they arrive in.
(define-record-type (%order %make-order %order?)
  (sealed #t)
  (fields phone sequence built))

(define (%older? a b)
  (if (and (eqv? (%order-phone a) (%order-phone b)) (%order-sequence a) (%order-sequence b))
      (< (%order-sequence a) (%order-sequence b))
      (< (%order-built a) (%order-built b))))

(define-record-type (%writer %make-writer %writer?)
  (sealed #t)
  (fields db order payload sent types labels hours dirty days))

(define (%new-writer db order payload)
  (%make-writer db order payload (make-hashtable equal-hash equal?)
    (make-hashtable string-hash string=?) (make-hashtable string-hash string=?)
    (make-hashtable equal-hash equal?) (make-eqv-hashtable) (make-hashtable equal-hash equal?)))

(define (%type-id w name unit child?)
  (let ([db (%writer-db w)] [types (%writer-types w)])
    (let ([id (or (hashtable-ref types name #f)
                  (let ([row (sqlite-row db "select id from type where name = ?" name)])
                    (if row
                        (vector-ref row 0)
                        (begin
                          (sqlite-execute db "insert into type (name, child) values (?, ?)" name (if child? 1 0))
                          (sqlite-last-insert-rowid db)))))])
      (hashtable-set! types name id)
      (when child? (sqlite-execute db "update type set child = 1 where id = ? and child = 0" id))
      (when unit (sqlite-execute db "update type set unit = ? where id = ? and unit is null" unit id))
      id)))

(define (%label-id w text)
  (and text
       (let ([db (%writer-db w)] [labels (%writer-labels w)])
         (or (hashtable-ref labels text #f)
             (begin
               (sqlite-execute db "insert or ignore into label (text) values (?)" text)
               (let ([id (vector-ref (sqlite-row db "select id from label where text = ?" text) 0)])
                 (hashtable-set! labels text id)
                 id))))))

(define (%dirty! w type start)
  (hashtable-set! (%writer-dirty w) type #t)
  (hashtable-set! (%writer-hours w) (cons type (div start %hour-ms)) #t)
  (hashtable-set! (%writer-days w) (cons type (div start ms-a-day)) #t))

(define %record-columns
  "select r.type, r.start, r.uid, r.ended, r.number, r.second, r.low, r.high, r.zone, r.app, r.label, r.parent, r.fields,
     p.phone, p.sequence, p.built, r.payload
     from record r join payload p on p.id = r.payload ")

(define (%row-order row) (%make-order (vector-ref row 13) (vector-ref row 14) (vector-ref row 15)))

(define (%record w type uid-key)
  (sqlite-row (%writer-db w) (string-append %record-columns "where r.uid = ? and r.type = ?") uid-key type))

(define (%remove! w row)
  (let ([type (vector-ref row 0)] [start (vector-ref row 1)] [uid (vector-ref row 2)])
    (sqlite-execute (%writer-db w) "delete from record where type = ? and start = ? and uid = ?" type start uid)
    (%dirty! w type start)))

;; What a newer payload stored stays.
(define (%remove-unless-newer! w row)
  (unless (%older? (%writer-order w) (%row-order row))
    (%remove! w row)))

(define (%children w parent-key)
  (sqlite-rows (%writer-db w) (string-append %record-columns "where r.parent = ?") parent-key))

(define (%remove-with-children! w row)
  (for-each (lambda (child) (%remove-unless-newer! w child)) (%children w (vector-ref row 2)))
  (%remove! w row))

(define (%deleted-after? w type uid)
  (let ([row (sqlite-row (%writer-db w) "select phone, sequence, built from deleted where uid = ? and type = ?" (%key uid) type)])
    (and row (%older? (%writer-order w) (%make-order (vector-ref row 0) (vector-ref row 1) (vector-ref row 2))))))

;; A record of its own records, as a night of its stages, goes with the last
;; of them: it would else still say how long it was.
(define (%remove-emptied! w key)
  (when (null? (%children w key))
    (for-each
      (lambda (row)
        (unless (%older? (%writer-order w) (%row-order row))
          (%remove! w row)
          (%bury! w (vector-ref row 0) key)))
      (sqlite-rows (%writer-db w) (string-append %record-columns "where r.uid = ? and r.parent is null") key))))

(define (%bury! w type-id key)
  "Keeps the record KEY of the type TYPE-ID deleted against payloads older than this one."
  (let* ([db (%writer-db w)] [o (%writer-order w)]
         [old (sqlite-row db "select phone, sequence, built from deleted where uid = ? and type = ?" key type-id)])
    (unless (and old (%older? o (%make-order (vector-ref old 0) (vector-ref old 1) (vector-ref old 2))))
      (sqlite-execute db "insert or replace into deleted values (?, ?, ?, ?, ?)"
        key type-id (%order-phone o) (%order-sequence o) (%order-built o)))))

;; A record of samples is deleted as a whole, under the id its samples'
;; ids start with.
(define (%record-uid uid)
  (let loop ([i 0])
    (cond
      [(fx= i (string-length uid)) #f]
      [(char=? (string-ref uid i) #\#) (substring uid 0 i)]
      [else (loop (fx+ i 1))])))

(define (%delete! w type uid)
  (let ([db (%writer-db w)] [type-id (%type-id w type #f #f)] [key (%key uid)])
    (let* ([own (%record w type-id key)]
           [samples (sqlite-rows db (string-append %record-columns "where r.uid >= ? and r.uid < ? and r.type = ?")
                      (%join key (string->utf8 "#")) (%join key (string->utf8 "$")) type-id)]
           [rows (append (if own (list own) '()) samples (%children w key))])
      (for-each (lambda (row) (%remove-unless-newer! w row)) rows)
      (for-each (lambda (row) (when (vector-ref row 11) (%remove-emptied! w (vector-ref row 11)))) rows))
    (%bury! w type-id key)))

;; The number of a bucket is its total, or its mean where it has a lowest
;; and highest value; its second number counts its samples.
(define (%combine s old)
  (let* ([a (vector-ref old 4)] [n (or (vector-ref old 5) 0)]
         [b (%sample-number s)] [m (or (%sample-second s) 0)]
         [low (vector-ref old 6)] [high (vector-ref old 7)])
    (values
      (cond
        [(not (and a b)) (or b a)]
        [(not (%sample-low s)) (+ a b)]
        [(= 0 (+ n m)) b]
        [else (/ (+ (* a n) (* b m)) (+ n m))])
      (+ n m)
      (if (and low (%sample-low s)) (min low (%sample-low s)) (or (%sample-low s) low))
      (if (and high (%sample-high s)) (max high (%sample-high s)) (or (%sample-high s) high)))))

(define (%supersede! w s type)
  (let ([o (%writer-order w)] [start (%sample-start s)] [end (%sample-end s)])
    (when end
      (for-each
        (lambda (row)
          (when (and (not (hashtable-contains? (%writer-sent w) (vector-ref row 2)))
                     (eqv? (vector-ref row 13) (%order-phone o))
                     (not (%older? o (%row-order row)))
                     (vector-ref row 3) (> (vector-ref row 3) start))
            (%remove-with-children! w row)))
        ;; Nights and periods are far shorter than this.
        (sqlite-rows (%writer-db w) (string-append %record-columns "where r.type = ? and r.start >= ? and r.start < ?")
          type (- start (* 31 24 %hour-ms)) end)))))

(define (%real v) (and v (inexact v)))

(define (%put! w s parent-key)
  (let* ([db (%writer-db w)] [o (%writer-order w)]
         [uid (%sample-uid s)]
         [type (%type-id w (%sample-type s) (%sample-unit s) parent-key)]
         [key (%key uid)]
         [whole (%record-uid uid)])
    (unless (or (%deleted-after? w type uid) (and whole (%deleted-after? w type whole)))
      (let* ([old (%record w type key)]
             ;; A phone paired again sends what it sent before, which must
             ;; take the place of what is stored and not add to it.
             [own? (and old (eqv? (vector-ref old 13) (%order-phone o)))]
             [combining? (and own? (%sample-combine? s))]
             [complete? (and own? (let ([l (vector-ref old 10)]) (and l (eqv? l (%label-id w "complete")))))])
        (unless (if combining?
                    (and complete? (%older? o (%row-order old)))
                    (and old (%older? o (%row-order old))))
          (let-values ([(number second low high)
                        (if combining?
                            (%combine s old)
                            (values (%sample-number s) (%sample-second s) (%sample-low s) (%sample-high s)))])
            (when (%sample-supersedes? s) (%supersede! w s type))
            (let ([row (vector type (%sample-start s) key (%sample-end s) (%real number) (%real second) (%real low) (%real high)
                         (or (%label-id w (%sample-zone s)) (and old (vector-ref old 8)))
                         (%label-id w (%sample-app s))
                         (if complete? (vector-ref old 10) (%label-id w (%sample-label s)))
                         parent-key
                         (and (pair? (%sample-fields s)) (json->string (%sample-fields s))))])
              (unless (and old (let same? ([i 0]) (or (fx= i 13) (and (equal? (vector-ref row i) (vector-ref old i)) (same? (fx+ i 1))))))
                (when old (%remove! w old))
                (apply sqlite-execute db
                  "insert or replace into record
                     (type, start, uid, ended, number, second, low, high, zone, app, label, parent, fields, payload)
                     values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
                  (append (vector->list row)
                    (list (if (and combining? (%older? o (%row-order old))) (vector-ref old 16) (%writer-payload w)))))
                (%dirty! w type (%sample-start s))))
            ;; A night renamed by its source takes its stages with it, and
            ;; the old one then goes.
            (let ([was (and old (vector-ref old 11))])
              (when (and was parent-key (not (equal? was parent-key)))
                (unless (hashtable-contains? (%writer-sent w) was)
                  (for-each (lambda (parent)
                              (unless (%older? o (%row-order parent)) (%remove-with-children! w parent)))
                    (sqlite-rows db (string-append %record-columns "where r.uid = ? and r.parent is null") was)))))
            (when (%sample-children s)
              (let ([kept (map (lambda (child) (%put! w child key)) (%sample-children s))])
                (for-each (lambda (child)
                            (unless (member (vector-ref child 2) kept) (%remove-unless-newer! w child)))
                  (%children w key))
                ;; An old payload may bring back a night whose stages are
                ;; all deleted.
                (when (pair? kept) (%remove-emptied! w key))))))))
    key))

(define (%total! w type date number unit)
  (let* ([db (%writer-db w)] [o (%writer-order w)] [id (%type-id w type unit #f)]
         [old (sqlite-row db "select phone, sequence, built from total where type = ? and date = ? and phone = ?"
                id date (%order-phone o))])
    (unless (and old (%older? o (%make-order (vector-ref old 0) (vector-ref old 1) (vector-ref old 2))))
      (sqlite-execute db "insert or replace into total values (?, ?, ?, ?, ?, ?)"
        id date (%order-phone o) (inexact number) (%order-sequence o) (%order-built o)))))

(define (%roll-up! w)
  (let ([db (%writer-db w)])
    (vector-for-each
      (lambda (at)
        (let ([type (car at)] [hour (cdr at)])
          (sqlite-execute db "delete from hour where type = ? and hour = ?" type hour)
          (sqlite-execute db
            "insert into hour select ?1, ?2, count(*), sum(number), min(coalesce(low, number)),
               max(coalesce(high, number)), min(start), sum(second), count(second)
               from record where type = ?1 and start >= ?3 and start < ?4 having count(*) > 0"
            type hour (* hour %hour-ms) (* (+ hour 1) %hour-ms))))
      (hashtable-keys (%writer-hours w)))
    (vector-for-each
      (lambda (type)
        (let ([newest (sqlite-row db "select start, number, second, label from record where type = ? order by start desc limit 1" type)])
          (sqlite-execute db
            "update type set count = coalesce((select sum(n) from hour where type = ?1), 0),
               newest = ?2, number = ?3, second = ?4, label = ?5 where id = ?1"
            type (and newest (vector-ref newest 0)) (and newest (vector-ref newest 1))
            (and newest (vector-ref newest 2)) (and newest (vector-ref newest 3)))))
      (hashtable-keys (%writer-dirty w)))))

(define (%runs days)
  (let loop ([rest (list-sort < days)] [runs '()])
    (cond
      [(null? rest) runs]
      [(and (pair? runs) (<= (car rest) (+ (cdar runs) 1)))
       (loop (cdr rest) (cons (cons (caar runs) (max (car rest) (cdar runs))) (cdr runs)))]
      [else (loop (cdr rest) (cons (cons (car rest) (car rest)) runs))])))

;; A record counts towards a day near the one it starts in in UTC: the day
;; its own clock gives it, or for a night the day it ends.
(define (%roll-up-days! w)
  (let ([db (%writer-db w)] [texts (%zone-texts (%writer-db w))] [types (make-eqv-hashtable)])
    (vector-for-each
      (lambda (at) (hashtable-update! types (car at) (lambda (days) (cons* (- (cdr at) 1) (cdr at) (+ (cdr at) 1) (+ (cdr at) 2) days)) '()))
      (hashtable-keys (%writer-days w)))
    (vector-for-each
      (lambda (type)
        (unless (sqlite-row db "select 1 from type where id = ? and child = 1" type)
          (for-each (lambda (run) (%summarise-days! db type (car run) (cdr run) texts))
            (%runs (hashtable-ref types type '())))))
      (hashtable-keys types))))

(define (%store! db phone body d)
  (let ([now (%now-ms)])
    (sqlite-execute db "update phone set seen = ?, device = coalesce(?, device) where id = ?" now (delivery-device d) phone)
    (when (delivery-keep? d)
      (let ([hash (digest sha256 body)])
        (unless (sqlite-row db "select 1 from payload where hash = ?" hash)
          (sqlite-execute db "insert into payload (hash, phone, received, built, sequence, body) values (?, ?, ?, ?, ?, ?)"
            hash phone now (delivery-built d) (delivery-sequence d)
            (parameterize ([compress-format 'gzip]) (bytevector-compress body)))
          (let ([w (%new-writer db (%make-order phone (delivery-sequence d) (delivery-built d)) (sqlite-last-insert-rowid db))])
            (for-each (lambda (s) (hashtable-set! (%writer-sent w) (%key (%sample-uid s)) #t)) (delivery-samples d))
            ;; Deletions first: old apps could name one and send it again
            ;; in the same payload.
            (for-each (lambda (gone) (%delete! w (car gone) (cdr gone))) (delivery-deletions d))
            (for-each (lambda (s) (%put! w s #f)) (delivery-samples d))
            (for-each (lambda (total) (apply %total! w total)) (delivery-totals d))
            (%roll-up! w)
            (%roll-up-days! w)))))))

(define (deliver! phone body d)
  "Stores the delivery D, read from the bytes BODY that the phone with id PHONE sent, and returns once it is committed. Call it off the main thread."
  (unless (and (fixnum? phone) (bytevector? body) (delivery? d))
    (assertion-violation 'health/store:deliver! "not a phone's id, its bytes and their delivery"))
  (%with (lambda (db) (%write db (lambda () (%store! db phone body d)))))
  (%tell!))

(define (%select-phones db where . arguments)
  (map (lambda (row) (apply %make-phone (vector->list row)))
    (apply sqlite-rows db
      (string-append "select id, source, secret, device, created, seen from phone where secret is not null " where " order by id")
      arguments)))

(define (paired?)
  "Returns whether any phone is paired, without making the database."
  (and (file-exists? (%database))
       (%with (lambda (db) (pair? (%select-phones db ""))))))

(define (source-phones source)
  "Returns the phones paired with SOURCE, on the calling thread."
  (%with (lambda (db) (%select-phones db "and source = ?" source))))

(define (phones)
  "Returns the paired phones, oldest first."
  (%call (lambda (db) (%select-phones db ""))))

;; Someone may have to type it, so it is short and has no two letters that
;; look alike: 100 bits.
(define (%secret)
  (let ([bytes (call-with-port (open-file-input-port "/dev/urandom")
                 (lambda (port) (get-bytevector-n port 20)))])
    (list->string
      (map (lambda (byte) (string-ref "abcdefghijkmnpqrstuvwxyz23456789" (fxand byte 31)))
        (bytevector->u8-list bytes)))))

(define (pair! source)
  "Makes a phone for SOURCE with a secret of its own, and returns it."
  (unless (string? source) (assertion-violation 'health/store:pair! "not a source's path" source))
  (let ([secret (%secret)])
    (let ([phone (%call
                   (lambda (db)
                     (%write db
                       (lambda ()
                         (sqlite-execute db "insert into phone (source, secret, created) values (?, ?, ?)" source secret (%now-ms))
                         (car (%select-phones db "and id = ?" (sqlite-last-insert-rowid db)))))))])
      (%tell!)
      phone)))

(define (withdraw! id)
  "Takes away the secret of the phone with id ID. Its records stay."
  (unless (fixnum? id) (assertion-violation 'health/store:withdraw! "not a phone's id" id))
  (%call (lambda (db) (%write db (lambda () (sqlite-execute db "update phone set secret = null where id = ?" id)))))
  (%tell!))

;; The figure of each type and date: the largest a paired phone gave, else
;; the largest a withdrawn one did.
(define %figures
  "(select t.type as type, t.date as date,
      coalesce(max(case when p.secret is not null then t.number end), max(t.number)) as number
      from total t join phone p on p.id = t.phone group by t.type, t.date)")

(define (types)
  "Returns a kind for each type there is data for, by name: its unit, its count of records, the time, number, second number and label of the newest, and the date and figure of the newest day total."
  (%call
    (lambda (db)
      (let ([totals (make-eqv-hashtable)])
        (for-each (lambda (row) (hashtable-set! totals (vector-ref row 0) (cons (vector-ref row 1) (vector-ref row 2))))
          (sqlite-rows db (string-append "select t.type, t.date, t.number from " %figures " t
                                            where t.date = (select max(date) from total where type = t.type)")))
        (map (lambda (row)
               (let ([total (hashtable-ref totals (vector-ref row 0) '(#f . #f))])
                 (%make-kind (vector-ref row 1) (vector-ref row 2) (vector-ref row 3) (vector-ref row 4)
                   (vector-ref row 5) (vector-ref row 6) (vector-ref row 7) (car total) (cdr total))))
          (sqlite-rows db "select t.id, t.name, t.unit, t.count, t.newest, t.number, t.second, l.text
                             from type t left join label l on l.id = t.label
                             where t.child = 0 and (t.count > 0 or exists (select 1 from total where type = t.id))
                             order by t.name"))))))

(define (%type db name)
  (let ([row (sqlite-row db "select id from type where name = ?" name)])
    (and row (vector-ref row 0))))

(define (%raw-point row)
  (vector (vector-ref row 0) 1 (vector-ref row 1) (or (vector-ref row 2) (vector-ref row 1))
    (or (vector-ref row 3) (vector-ref row 1)) (vector-ref row 4)))

;; Hours that lie whole between FROM and TO are read from the sums kept for
;; them, and only their edges from the records, once a point is an hour or
;; longer.
(define (%thinned db type from to n)
  (let* ([width (div (+ (- to from) (- n 1)) n)]
         [first (div (+ from (- %hour-ms 1)) %hour-ms)]
         [last (div to %hour-ms)]
         [rolled? (and (>= width %hour-ms) (< first last))])
    (sqlite-rows db
      "select min(t), sum(n), sum(s) / sum(n), min(lo), max(hi), sum(ss) / sum(sn) from (
         select first as t, n, sum as s, low as lo, high as hi, second_sum as ss, second_n as sn
           from hour where type = ?1 and hour >= ?4 and hour < ?5
         union all
         select start, 1, number, coalesce(low, number), coalesce(high, number), second, second is not null
           from record where type = ?1 and start >= ?2 and start < ?6
         union all
         select start, 1, number, coalesce(low, number), coalesce(high, number), second, second is not null
           from record where type = ?1 and start >= ?7 and start < ?3
       ) group by (t - ?2) / ?8 order by 1"
      type from to (if rolled? first 0) (if rolled? last 0)
      (if rolled? (* first %hour-ms) to) (if rolled? (* last %hour-ms) to) width)))

(define (series type from to n)
  "Returns the values of TYPE from FROM up to TO in at most N points, oldest first, each a vector of its time, how many records it stands for, their mean, lowest and highest number, and their mean second number. A figure none of them has is #f."
  (unless (and (string? type) (fixnum? from) (fixnum? to) (< from to) (fixnum? n) (> n 0))
    (assertion-violation 'health/store:series "not a type, two times and a count of points" type from to n))
  (%call
    (lambda (db)
      (let ([id (%type db type)])
        (if (not id)
            '()
            (let ([rows (sqlite-rows db
                          "select start, number, low, high, second from record
                             where type = ? and start >= ? and start < ? order by start limit ?"
                          id from to (+ n 1))])
              (if (<= (length rows) n)
                  (map %raw-point rows)
                  (%thinned db id from to n))))))))

(define (day-totals type from to)
  "Returns the day totals of TYPE from the date FROM to the date TO, both YYYY-MM-DD and included, oldest first, as (date . number) pairs: the phone's own figures, the largest where several paired phones gave one, and a withdrawn phone's only where no paired one gave any."
  (unless (and (string? type) (string? from) (string? to))
    (assertion-violation 'health/store:day-totals "not a type and two dates" type from to))
  (%call
    (lambda (db)
      (map (lambda (row) (cons (vector-ref row 0) (vector-ref row 1)))
        (sqlite-rows db (string-append "select date, number from " %figures " where type = ? and date between ? and ? order by date")
          (or (%type db type) 0) from to)))))

(define (%day-of-date text) (or (string->day text) 0))

(define (days)
  "Returns, for each type there is data for, its name, its unit and its days, oldest first, each a vector of the day, how many records it holds, the largest sum any one app or device gives, the lowest and highest number, the mean number and second number, and the phone's own total. A figure there is none of is #f."
  (%call
    (lambda (db)
      (let ([types (sqlite-rows db "select id, name, unit from type where child = 0 order by name")]
            [totals (make-eqv-hashtable)])
        (for-each
          (lambda (row)
            (hashtable-update! totals (vector-ref row 0)
              (lambda (all) (cons (cons (%day-of-date (vector-ref row 1)) (vector-ref row 2)) all)) '()))
          (sqlite-rows db (string-append "select type, date, number from " %figures " order by type, date desc")))
        (filter values
          (map (lambda (type)
                 (let ([rows (sqlite-rows db
                               "select day, sum(n), max(sum), min(low), max(high), sum(sum) / nullif(sum(nn), 0),
                                  sum(second_sum) / nullif(sum(second_n), 0) from day where type = ? group by day order by day"
                               (vector-ref type 0))])
                   (let merge ([rows rows] [totals (hashtable-ref totals (vector-ref type 0) '())] [out '()])
                     (cond
                       [(and (null? rows) (null? totals))
                        (and (pair? out) (list (vector-ref type 1) (vector-ref type 2) (reverse! out)))]
                       [(and (pair? totals) (or (null? rows) (< (car (car totals)) (vector-ref (car rows) 0))))
                        (merge rows (cdr totals) (cons (vector (car (car totals)) 0 #f #f #f #f #f (cdr (car totals))) out))]
                       [else
                        (let* ([row (car rows)]
                               [total? (and (pair? totals) (= (car (car totals)) (vector-ref row 0)))])
                          (merge (cdr rows) (if total? (cdr totals) totals)
                            (cons (vector (vector-ref row 0) (vector-ref row 1) (vector-ref row 2) (vector-ref row 3)
                                    (vector-ref row 4) (vector-ref row 5) (vector-ref row 6) (and total? (cdr (car totals))))
                              out)))]))))
            types))))))

(define (hours type first last)
  "Returns the hours of TYPE from the day FIRST to the day LAST, each a vector of the day, the hour of it by the record's own clock, the app or device, how many records, their sum, lowest, highest and mean number and mean second number."
  (unless (and (string? type) (fixnum? first) (fixnum? last))
    (assertion-violation 'health/store:hours "not a type and two days" type first last))
  (%call
    (lambda (db)
      (let ([id (%type db type)])
        (if (not id)
            '()
            (let ([texts (%zone-texts db)] [hours (make-hashtable equal-hash equal?)])
              (for-each
                (lambda (row)
                  (let* ([ms (* 900000 (vector-ref row 0))]
                         [local (+ ms (%offset ms (and (vector-ref row 1) (hashtable-ref texts (vector-ref row 1) #f))))]
                         [day (div local ms-a-day)])
                    (when (<= first day last)
                      (let* ([key (vector day (div (mod local ms-a-day) %hour-ms) (vector-ref row 2))]
                             [so-far (or (hashtable-ref hours key #f) (vector 0 #f #f #f #f 0 #f))]
                             [add (lambda (a b) (if (and a b) (+ a b) (or a b)))])
                        (vector-set! so-far 0 (+ (vector-ref so-far 0) (vector-ref row 3)))
                        (vector-set! so-far 1 (add (vector-ref so-far 1) (vector-ref row 4)))
                        (vector-set! so-far 2 (let ([a (vector-ref so-far 2)] [b (vector-ref row 5)]) (if (and a b) (min a b) (or a b))))
                        (vector-set! so-far 3 (let ([a (vector-ref so-far 3)] [b (vector-ref row 6)]) (if (and a b) (max a b) (or a b))))
                        (vector-set! so-far 4 (add (vector-ref so-far 4) (vector-ref row 7)))
                        (vector-set! so-far 5 (+ (vector-ref so-far 5) (vector-ref row 8)))
                        (hashtable-set! hours key so-far)))))
                (sqlite-rows db
                  "select start / 900000, zone, coalesce(app, 0), count(*), sum(number), min(coalesce(low, number)),
                     max(coalesce(high, number)), sum(second), count(second)
                     from record where type = ? and start >= ? and start < ? group by 1, 2, 3"
                  id (- (* first ms-a-day) %zone-reach) (+ (* (+ last 1) ms-a-day) %zone-reach)))
              (let-values ([(keys values) (hashtable-entries hours)])
                (list-sort (lambda (a b) (or (< (vector-ref a 0) (vector-ref b 0))
                                             (and (= (vector-ref a 0) (vector-ref b 0)) (< (vector-ref a 1) (vector-ref b 1)))))
                  (map (lambda (key v)
                         (let ([n (vector-ref v 0)] [sum (vector-ref v 1)] [second-n (vector-ref v 5)])
                           (vector (vector-ref key 0) (vector-ref key 1) (vector-ref key 2) n sum (vector-ref v 2) (vector-ref v 3)
                             (and sum (/ sum n)) (and (> second-n 0) (/ (vector-ref v 4) second-n)))))
                    (vector->list keys) (vector->list values))))))))))

;; A record of a range is a vector of its day, start, end, offset from UTC,
;; number, second number, label, app, fields as JSON and children.
(define %record-select
  "select r.start, r.ended, z.text, r.number, r.second, l.text, a.text, r.fields, r.uid, r.parent
     from record r left join label z on z.id = r.zone left join label l on l.id = r.label left join label a on a.id = r.app
     where r.type = ? and r.start >= ? and r.start < ? order by r.start")

(define (records type first last)
  "Returns the records of TYPE that belong to the days FIRST to LAST, oldest first: a night's by the day it ends, any other by the day it starts. Each is a vector of its day, start, end or #f, offset of its clock from UTC, number, second number, label, app, fields as JSON and the list of its own records, as the stages of a night, in the same form."
  (unless (and (string? type) (fixnum? first) (fixnum? last))
    (assertion-violation 'health/store:records "not a type and two days" type first last))
  (%call
    (lambda (db)
      (let ([id (%type db type)])
        (if (not id)
            '()
            (let* ([night? (%night? db id)]
                   [from (- (* first ms-a-day) %zone-reach (if night? %night-reach 0))]
                   [to (+ (* (+ last 1) ms-a-day) %zone-reach)]
                   [children (make-hashtable equal-hash equal?)]
                   [record (lambda (row own)
                             (let* ([start (vector-ref row 0)] [end (vector-ref row 1)]
                                    [at (if night? (or end start) start)]
                                    [offset (%offset at (vector-ref row 2))])
                               (vector (div (+ at offset) ms-a-day) start end offset (vector-ref row 3) (vector-ref row 4)
                                 (vector-ref row 5) (vector-ref row 6) (vector-ref row 7) own)))])
              (for-each
                (lambda (child)
                  (for-each
                    (lambda (row)
                      (when (vector-ref row 9)
                        (hashtable-update! children (vector-ref row 9) (lambda (all) (cons (record row '()) all)) '())))
                    (sqlite-rows db %record-select (vector-ref child 0) (- from %night-reach) (+ to %night-reach))))
                (sqlite-rows db "select id from type where child = 1"))
              (filter values
                (map (lambda (row)
                       (let ([r (record row (reverse (hashtable-ref children (vector-ref row 8) '())))])
                         (and (<= first (vector-ref r 0) last) r)))
                  (sqlite-rows db %record-select id from to)))))))))
