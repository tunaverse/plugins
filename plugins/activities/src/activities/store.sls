#!tuna
(plugin (activities store))
(import (tables) (hooks) (plugins) (activities on-thread) (rename (activities figures) (no-times figures:no-times)) (sqlite) (digest) (only (host) host-sync-file!)
        (only (datetime) make-instant instant->zoned-date-time fixed-time-zone local-time-zone))

(tables:define-table formats
  "Maps an extension in lower case, without its dot, to the file-format that reads such files.")

(define-record-type (%file-format %make-file-format file-format?)
  (sealed #t)
  (fields read version))

(define (file-format read version)
  (unless (procedure? read) (assertion-violation 'activities/store:file-format "not a procedure" read))
  (unless (and (fixnum? version) (fx> version 0))
    (assertion-violation 'activities/store:file-format "not a positive fixnum" version))
  (%make-file-format read version))

(define (extension path)
  (unless (string? path) (assertion-violation 'activities/store:extension "not a string" path))
  (let* ([name (string-downcase (path-last path))]
         [name (if (string=? (path-extension name) "gz") (path-root name) name)]
         [extension (path-extension name)])
    (and (not (string=? extension "")) extension)))

(define no-times figures:no-times)

(define-enumeration rate (speed pace pace-100 pace-500) rates)
(define-enumeration cadence (turns steps strokes) cadences)

(define-record-type (%sport-kind %make-sport-kind sport-kind?)
  (sealed #t)
  (fields (immutable label sport-kind-label) (immutable noun sport-kind-noun)
          (immutable rate sport-kind-rate) (immutable cadence sport-kind-cadence)))

(define (sport-kind label noun its-rate its-cadence)
  (unless (and (string? label) (string? noun))
    (assertion-violation 'activities/store:sport-kind "not two strings" label noun))
  (unless (enum-set-member? its-rate (enum-set-universe (rates)))
    (assertion-violation 'activities/store:sport-kind "not a rate" its-rate))
  (unless (enum-set-member? its-cadence (enum-set-universe (cadences)))
    (assertion-violation 'activities/store:sport-kind "not a cadence" its-cadence))
  (%make-sport-kind label noun its-rate its-cadence))

(define-record-type (%series-kind %make-series-kind series-kind?)
  (sealed #t)
  (fields (immutable label series-kind-label) (immutable unit series-kind-unit)))

(define (series-kind label unit)
  (unless (or (not label) (string? label))
    (assertion-violation 'activities/store:series-kind "neither a string nor #f" label))
  (unless (symbol? unit) (assertion-violation 'activities/store:series-kind "not a symbol" unit))
  (%make-series-kind label unit))

(define-record-type (%figure-kind %make-figure-kind figure-kind?)
  (sealed #t)
  (fields (immutable label figure-kind-label) (immutable unit figure-kind-unit)))

(define (figure-kind label unit)
  (unless (string? label) (assertion-violation 'activities/store:figure-kind "not a string" label))
  (unless (symbol? unit) (assertion-violation 'activities/store:figure-kind "not a symbol" unit))
  (%make-figure-kind label unit))

(tables:define-table sports "Maps a sport to the sport-kind that says how it is named and shown.")
(tables:define-table series-kinds "Maps a series' name to the series-kind that says how it is shown.")
(tables:define-table figure-kinds "Maps a figure's name to the figure-kind that says how it is shown.")

(define (word-sport word)
  (unless (string? word) (assertion-violation 'activities/store:word-sport "not a string" word))
  (cond
    [(assoc (string-downcase word)
       '(("running" . running) ("run" . running) ("trail_run" . trail-running)
         ("cycling" . cycling) ("biking" . cycling) ("ride" . cycling)
         ("mountain_bike" . mountain-biking) ("gravel" . gravel-cycling)
         ("walking" . walking) ("hiking" . hiking)
         ("swimming" . open-water-swimming) ("rowing" . rowing)))
     => cdr]
    [else 'other]))

(hooks:define-hook changed
  "Called after a change to the activities with the ids of those added, deleted, renamed, given notes or read again.")

(define-record-type (%activity %make-activity activity?)
  (sealed #t)
  (fields (immutable id activity-id) (immutable sport activity-sport) (immutable start activity-start)
          (immutable zone activity-zone) (immutable name activity-name) (immutable notes activity-notes)
          (immutable device activity-device) (immutable file activity-file) (immutable format activity-format)
          (immutable hash activity-hash) (immutable place activity-place) (immutable rules %activity-rules)
          (immutable reader %activity-reader)
          (immutable figures %activity-figures)))

(define-record-type (%outcome %make-outcome outcome?)
  (sealed #t)
  (fields (immutable status outcome-status) (immutable activities outcome-activities)
          (immutable overlaps outcome-overlaps) (immutable reason outcome-reason)))

(define (%check-activity who a)
  (unless (activity? a) (assertion-violation who "not an activity" a)))

(define (%zone-seconds zone)
  (let ([minutes (+ (* 60 (string->number (substring zone 1 3))) (string->number (substring zone 4 6)))])
    (* 60 (if (char=? (string-ref zone 0) #\-) (- minutes) minutes))))

(define (activity-local-start a)
  (%check-activity 'activities/store:activity-local-start a)
  (let ([ms (exact (round (* 1000 (activity-start a))))])
    (instant->zoned-date-time
      (make-instant (div ms 1000) (* (mod ms 1000) 1000000))
      (if (activity-zone a) (fixed-time-zone (%zone-seconds (activity-zone a))) (local-time-zone)))))

(define (activity-versions a)
  "Returns the versions of the rules and of the format's reader that read A, a pair; with its hash they tell its samples."
  (%check-activity 'activities/store:activity-versions a)
  (cons (%activity-rules a) (%activity-reader a)))

(define (figure a name)
  (%check-activity 'activities/store:figure a)
  (unless (symbol? name) (assertion-violation 'activities/store:figure "not a symbol" name))
  (cond [(assq name (%activity-figures a)) => cdr] [else #f]))

(define (unread reason)
  (unless (string? reason) (assertion-violation 'activities/store:unread "not a string" reason))
  (%make-outcome 'unread '() '() reason))

(define %kept-shape 1)
(define %derived-shape 1)

(define %kept-tables
  "create table original (
     hash text primary key, format text not null, name text not null, imported integer not null,
     rules integer not null, reader integer not null, failure text
   ) strict, without rowid;
   create table entry (
     id integer primary key autoincrement,
     original text not null references original, place integer not null,
     name text, notes text, deleted integer not null default 0,
     unique (original, place)
   ) strict;")

(define %derived-tables
  "create table activity (
     id integer primary key references entry,
     sport text not null, start integer not null, zone text, name text, device text
   ) strict;
   create index activity_start on activity (start);
   create table figure (
     activity integer not null references activity on delete cascade,
     lap integer not null, name text not null, value real not null,
     primary key (activity, lap, name)
   ) strict, without rowid;
   create table series (
     activity integer not null references activity on delete cascade,
     name text not null, samples blob not null,
     primary key (activity, name)
   ) strict;")

(define %week-ms (* 7 24 60 60 1000))
(define %most-bytes (* 256 1024 1024))

(define %setup-mutex (make-mutex))
;; Held around each write, so this Tuna's writers never wait inside SQLite.
(define %write-mutex (make-mutex))
(define %ready? #f)

(define (%folder) (string-append (plugins:data-folder) "/activities"))
(define (%database) (string-append (%folder) "/activities.sqlite"))
(define (%originals) (string-append (%folder) "/originals"))
(define (%original hash format) (string-append (%originals) "/" hash "." format))

(define (activity-path a)
  "Returns the path of the file kept for A, just as it was imported."
  (%check-activity 'activities/store:activity-path a)
  (%original (activity-hash a) (activity-format a)))

(define %private
  (file-options no-fail perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))

(define (%make-folder! folder)
  (unless (file-directory? folder)
    (%make-folder! (path-parent folder))
    (guard (c [(file-directory? folder) (void)])
      (mkdir folder #o700))
    (%sync-folder! (path-parent folder))))

(define %open
  (begin
    (load-shared-object #f)
    (foreign-procedure (__varargs_after 2) "open" (string int int) int)))

(define %close (foreign-procedure "close" (int) int))

;; Some file systems cannot flush a folder; the files are flushed anyway.
(define (%sync-folder! folder)
  (let ([fd (%open folder 0 0)])
    (when (fx>= fd 0)
      (host-sync-file! fd)
      (%close fd))))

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
                 (sqlite-execute db "pragma foreign_keys = on")
                 (call-with-values (lambda () (proc db)) (lambda results (cons 'returned results)))))
             (lambda () (sqlite-close db))))])
    (cond
      [(eq? (car result) 'returned) (apply values (cdr result))]
      [(sqlite-busy-error? (cdr result))
       (errorf 'activities "The activities are in use by another Tuna; try again")]
      [(and (sqlite-error? (cdr result)) (eqv? %full (sqlite-error-code (cdr result))))
       (errorf 'activities "the activities cannot be written: the disk is full")]
      [(and (sqlite-error? (cdr result)) (eqv? %no-room-to-open (sqlite-error-code (cdr result))))
       (errorf 'activities "the activities cannot be opened: the disk is full")]
      [else (raise (cdr result))])))

(define %full 13)

;; SQLITE_IOERR_SHMSIZE. Opening a database whose log is empty writes a small
;; file beside it, and SQLite calls a full disk there an I/O error.
(define %no-room-to-open 4874)

(define (%make-tables! db)
  (sqlite-execute db "create table if not exists shape (kept integer not null, derived integer not null) strict")
  (let ([shape (sqlite-row db "select kept, derived from shape")])
    (cond
      [(not shape)
       (sqlite-execute-script db %kept-tables)
       (sqlite-execute-script db %derived-tables)
       (sqlite-execute db "insert into shape values (?, ?)" %kept-shape %derived-shape)]
      [(> (vector-ref shape 0) %kept-shape)
       (errorf 'activities "The activities were written by a newer version of the activities plugin")]
      [(not (= (vector-ref shape 1) %derived-shape))
       (sqlite-execute-script db "drop table if exists series; drop table if exists figure; drop table if exists activity;")
       (sqlite-execute-script db %derived-tables)
       (sqlite-execute db "update original set rules = 0")
       (sqlite-execute db "update shape set derived = ?" %derived-shape)])))

(define (%delete-old-temporaries!)
  (let ([a-day-ago (- (time-second (current-time 'time-utc)) 86400)])
    (for-each
      (lambda (name)
        (let ([path (string-append (%originals) "/" name)])
          (when (and (string=? (path-extension name) "new")
                     (< (time-second (file-modification-time path)) a-day-ago))
            (delete-file path))))
      (directory-list (%originals)))))

;; The first operation makes everything before any other opens the database,
;; so no two threads switch its journal at once.
(define (%set-up!)
  (with-mutex %setup-mutex
    (unless %ready?
      (%make-folder! (%originals))
      (chmod (%folder) #o700)
      (unless (file-exists? (%database))
        (close-port (open-file-output-port (%database)
                      (file-options no-fail no-truncate perm-no-group-read perm-no-group-write
                                    perm-no-other-read perm-no-other-write))))
      (%with-database
        (lambda (db)
          (sqlite-execute db "pragma journal_mode = wal")
          (sqlite-call-with-transaction db (lambda () (%make-tables! db))
            (sqlite-transaction-mode immediate))))
      (%delete-old-temporaries!)
      (set! %ready? #t))))

;; A run of imports keeps one for all its files, since closing the last
;; connection writes the log back.
(define (call-with-connection proc)
  "Calls PROC with a connection on the calling thread, and returns its values."
  (%set-up!)
  (%with-database proc))

(define (%transaction db thunk)
  (with-mutex %write-mutex
    (sqlite-call-with-transaction db thunk (sqlite-transaction-mode immediate))))

(define (%call thunk) (activities/on-thread:call (lambda () (call-with-connection thunk))))

(define (%spawn-changed! ids)
  (spawn-task (lambda (restore) (changed ids))))

(define %columns
  "select a.id, a.sport, a.start, a.zone, coalesce(e.name, a.name), e.notes, a.device, o.name, o.format, o.hash,
          e.place, o.rules, o.reader
     from activity a join entry e on e.id = a.id join original o on o.hash = e.original ")

(define (%seconds ms)
  (if (= 0 (mod ms 1000)) (div ms 1000) (/ ms 1000.0)))

(define (%select db where . arguments)
  (let ([figures (make-eqv-hashtable)])
    (for-each
      (lambda (row)
        (hashtable-update! figures (vector-ref row 0)
          (lambda (more) (cons (cons (string->symbol (vector-ref row 1)) (vector-ref row 2)) more))
          '()))
      (apply sqlite-rows db
        (string-append "select activity, name, value from figure where lap = 0 and activity in
                          (select a.id from activity a join entry e on e.id = a.id " where ")")
        arguments))
    (map (lambda (row)
           (%make-activity (vector-ref row 0) (string->symbol (vector-ref row 1)) (%seconds (vector-ref row 2))
             (vector-ref row 3) (vector-ref row 4) (vector-ref row 5) (vector-ref row 6) (vector-ref row 7)
             (vector-ref row 8) (vector-ref row 9) (vector-ref row 10) (vector-ref row 11) (vector-ref row 12)
             (hashtable-ref figures (vector-ref row 0) '())))
      (apply sqlite-rows db (string-append %columns where " order by a.start desc, a.id desc") arguments))))

(define (%by-id db id)
  (let ([found (%select db "where a.id = ?" id)])
    (and (pair? found) (car found))))

(define (%span-ms a)
  (let ([start (exact (round (* 1000 (activity-start a))))] [elapsed (or (figure a 'elapsed-time) 0)])
    (values start (exact (round (* 1000 elapsed))))))

(define (overlap? a b)
  "Returns whether A and B, of different files, share at least half of the shorter one's time."
  (%check-activity 'activities/store:overlap? a)
  (%check-activity 'activities/store:overlap? b)
  (let-values ([(a-start a-long) (%span-ms a)] [(b-start b-long) (%span-ms b)])
    (let ([shared (- (min (+ a-start a-long) (+ b-start b-long)) (max a-start b-start))])
      (and (> shared 0) (>= (* 2 shared) (min a-long b-long)) (not (string=? (activity-hash a) (activity-hash b)))))))

(define (%overlapping db a)
  (let-values ([(start long) (%span-ms a)])
    (filter (lambda (other) (overlap? a other))
      (%select db "where e.original <> ? and a.start between ? and ?" (activity-hash a) (- start %week-ms) (+ start long)))))

(define activities
  (case-lambda
    [() (%call (lambda (db) (%select db "")))]
    [(from to)
     (unless (and (real? from) (real? to))
       (assertion-violation 'activities/store:activities "not two times in seconds" from to))
     (%call
       (lambda (db)
         (%select db "where a.start >= ? and a.start < ?"
           (exact (ceiling (* 1000 from))) (exact (ceiling (* 1000 to))))))]))

(define (activity id)
  (unless (fixnum? id) (assertion-violation 'activities/store:activity "not an id" id))
  (%call (lambda (db) (%by-id db id))))

(define (laps a)
  (%check-activity 'activities/store:laps a)
  (%call
    (lambda (db)
      (let loop ([rows (sqlite-rows db "select lap, name, value from figure where activity = ? and lap > 0
                                          order by lap desc, name desc" (activity-id a))]
                 [number #f] [lap '()] [later '()])
        (cond
          [(null? rows) (if number (cons lap later) later)]
          [else
           (let* ([row (car rows)] [pair (cons (string->symbol (vector-ref row 1)) (vector-ref row 2))])
             (if (eqv? (vector-ref row 0) number)
                 (loop (cdr rows) number (cons pair lap) later)
                 (loop (cdr rows) (vector-ref row 0) (list pair) (if number (cons lap later) later))))])))))

;; Only blobs the store wrote are uncompressed: bytevector-uncompress
;; believes the size in the header of whatever it is given.
(define (%decode blob)
  (let* ([bytes (bytevector-uncompress blob)]
         [n (fxquotient (bytevector-length bytes) 8)]
         [out (make-flvector n)])
    (do ([i 0 (fx+ i 1)]) ((fx= i n) out)
      (flvector-set! out i (bytevector-ieee-double-ref bytes (fx* 8 i) (endianness little))))))

(define (%encode samples)
  (let ([bytes (make-bytevector (fx* 8 (flvector-length samples)))])
    (do ([i 0 (fx+ i 1)]) ((fx= i (flvector-length samples)))
      (bytevector-ieee-double-set! bytes (fx* 8 i) (flvector-ref samples i) (endianness little)))
    (parameterize ([compress-format 'gzip])
      (bytevector-compress bytes))))

(define (%samples db a names)
  (if (null? names)
      (map (lambda (row) (cons (string->symbol (vector-ref row 0)) (%decode (vector-ref row 1))))
        (sqlite-rows db "select name, samples from series where activity = ? order by name" (activity-id a)))
      (filter values
        (map (lambda (name)
               (let ([row (sqlite-row db "select samples from series where activity = ? and name = ?"
                            (activity-id a) (symbol->string name))])
                 (and row (cons name (%decode (vector-ref row 0))))))
          names))))

(define (%check-names who names) (unless (for-all symbol? names) (assertion-violation who "not symbols" names)))

(define (samples a . names)
  (%check-activity 'activities/store:samples a)
  (%check-names 'activities/store:samples names)
  (%call (lambda (db) (%samples db a names))))

(define (map-samples proc activities . names)
  "Returns PROC's value for each of ACTIVITIES and its series of NAMES, an association list, calling it on a thread of its own."
  (unless (procedure? proc) (assertion-violation 'activities/store:map-samples "not a procedure" proc))
  (for-each (lambda (a) (%check-activity 'activities/store:map-samples a)) activities)
  (%check-names 'activities/store:map-samples names)
  (%call (lambda (db) (map (lambda (a) (proc a (%samples db a names))) activities))))

(define (overlapping a)
  (%check-activity 'activities/store:overlapping a)
  (%call (lambda (db) (%overlapping db a))))

(define (%set-text! who column a text)
  (%check-activity who a)
  (unless (or (not text) (string? text)) (assertion-violation who "neither a string nor #f" text))
  (%call
    (lambda (db)
      (%transaction db
        (lambda ()
          (sqlite-execute db (string-append "update entry set " column " = ? where id = ?") text (activity-id a))))))
  (%spawn-changed! (list (activity-id a))))

(define (rename! a text) (%set-text! 'activities/store:rename! "name" a text))

(define (set-notes! a text) (%set-text! 'activities/store:set-notes! "notes" a text))

(define (delete! a)
  (%check-activity 'activities/store:delete! a)
  (%call
    (lambda (db)
      (%transaction db
        (lambda ()
          (sqlite-execute db "delete from activity where id = ?" (activity-id a))
          (sqlite-execute db "update entry set deleted = 1 where id = ?" (activity-id a))))))
  (%spawn-changed! (list (activity-id a))))

(define (%message-text c)
  (let ([message (condition-message c)]
        [irritants (if (irritants-condition? c) (condition-irritants c) '())])
    (cond
      [(format-condition? c) (apply format message irritants)]
      [(null? irritants) message]
      [else (format "~a: ~{~s~^ ~}" message irritants)])))

;; A plugin may raise what cannot be shown as it stands: a circle, a message
;; that is no string, too few irritants for its format.
(define (raised-reason v)
  "Returns why V was raised, as text."
  (parameterize ([print-graph #t] [print-length 10] [print-level 4])
    (or (and (message-condition? v)
             (guard (c [#t #f])
               (let ([text (%message-text v)]) (and (string? text) text))))
        (format "~s" v))))

(define (%attempt thunk)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (unread (raised-reason c))])
    (thunk)))

(define (%read-bytes path)
  (let ([port (open-file-input-port path)])
    (dynamic-wind
      void
      (lambda ()
        ;; Also LZ4, which no format starts with.
        (port-file-compressed! port)
        (let-values ([(out take) (open-bytevector-output-port)])
          (let ([chunk (make-bytevector 1048576)])
            (let loop ([total 0])
              ;; Chez's own message for damaged gzip says "success".
              (let ([n (guard (c [(i/o-read-error? c) (errorf #f "reading it failed, as damaged gzip does")])
                         (get-bytevector-n! port chunk 0 (bytevector-length chunk)))])
                (if (eof-object? n)
                    (take)
                    (let ([total (+ total n)])
                      (when (> total %most-bytes) (errorf #f "larger than 256 MB"))
                      (put-bytevector out chunk 0 n)
                      (loop total))))))))
      (lambda () (close-port port)))))

(define (%hex bytes)
  (let-values ([(out take) (open-string-output-port)])
    (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bytes)) (take))
      (let ([byte (bytevector-u8-ref bytes i)])
        (put-char out (string-ref "0123456789abcdef" (fxsrl byte 4)))
        (put-char out (string-ref "0123456789abcdef" (fxand byte 15)))))))

(define (%hash bytes) (and (bytevector? bytes) (%hex (digest sha256 bytes))))

;; Chez's message names the path or the port; its last irritant is what the
;; system said.
(define (%system-reason c)
  (let ([irritants (if (irritants-condition? c) (condition-irritants c) '())])
    (if (and (pair? irritants) (string? (car (last-pair irritants))))
        (string-downcase (car (last-pair irritants)))
        (raised-reason c))))

;; The data reaches the disk before the name does, and the name before the
;; rows that need it, so no crash leaves a row without its file.
(define (%keep! bytes hash format)
  (let ([temporary (string-append (%originals) "/" hash "." (number->string (get-process-id)) "."
                     (number->string (get-thread-id)) ".new")])
    (guard (c [(i/o-error? c)
               (delete-file temporary)
               (errorf 'activities "an original cannot be written: ~a" (%system-reason c))]
              [#t (delete-file temporary) (raise c)])
      (let ([port (open-file-output-port temporary %private)])
        (dynamic-wind
          void
          (lambda ()
            (put-bytevector port bytes)
            (flush-output-port port)
            (unless (eqv? 0 (host-sync-file! (port-file-descriptor port)))
              (errorf 'activities "cannot write ~a to disk" hash)))
          ;; A port whose flush failed keeps its buffer and its descriptor.
          (lambda () (clear-output-port port) (close-port port))))
      (rename-file temporary (%original hash format)))
    (%sync-folder! (%originals))))

(define (%with-blobs recordings)
  (map (lambda (d)
         (cons d (map (lambda (s) (cons (car s) (%encode (cdr s)))) (derived-series d))))
    recordings))

;; A guard further out leaves the database's dynamic-wind to try its
;; clauses even for a warning none of them takes, which would close the
;; connection under the reader.
(define (%read-quietly reader bytes)
  (with-exception-handler
    (lambda (c)
      (if (warning-only? c)
          (spawn-task (lambda (restore) (report c)))
          (raise-continuable c)))
    (lambda () ((%file-format-read reader) bytes))))

(define (%recordings reader bytes)
  (unless (file-format? reader) (errorf #f "the format of this file is not a file-format"))
  (%with-blobs (derive-recordings (%read-quietly reader bytes))))

(define (%write-recordings! db hash recordings)
  (sqlite-execute db "delete from activity where id in (select id from entry where original = ?)" hash)
  (fold-left
    (lambda (ids recording)
      (let* ([d (car recording)]
             [entry (sqlite-row db "select id, deleted from entry where original = ? and place = ?" hash (derived-place d))]
             [id (if entry
                     (vector-ref entry 0)
                     (begin
                       (sqlite-execute db "insert into entry (original, place) values (?, ?)" hash (derived-place d))
                       (sqlite-last-insert-rowid db)))])
        (cond
          [(and entry (eqv? (vector-ref entry 1) 1)) ids]
          [else
           (sqlite-execute db "insert into activity (id, sport, start, zone, name, device) values (?, ?, ?, ?, ?, ?)"
             id (symbol->string (derived-sport d)) (exact (round (* 1000 (derived-start d))))
             (derived-zone d) (derived-name d) (derived-device d))
           (let ([figure! (lambda (lap p)
                            (sqlite-execute db "insert into figure values (?, ?, ?, ?)"
                              id lap (symbol->string (car p)) (inexact (cdr p))))])
             (for-each (lambda (p) (figure! 0 p)) (derived-figures d))
             (fold-left (lambda (lap figures) (for-each (lambda (p) (figure! lap p)) figures) (+ lap 1))
               1 (derived-laps d)))
           (for-each
             (lambda (s)
               (sqlite-execute db "insert into series values (?, ?, ?)" id (symbol->string (car s)) (cdr s)))
             (cdr recording))
           (cons id ids)])))
    '() recordings))

(define (%of-original db hash)
  (%select db "where e.original = ?" hash))

(define (%ids-of-original db hash)
  (map (lambda (row) (vector-ref row 0))
    (sqlite-rows db "select a.id from activity a join entry e on e.id = a.id where e.original = ?" hash)))

;; Naming a file is how the user brings back what was deleted of it.
(define (%known db hash named?)
  (let ([row (sqlite-row db "select count(e.id), coalesce(sum(e.deleted), 0) from original o
                               left join entry e on e.original = o.hash where o.hash = ? group by o.hash" hash)])
    (and row
         (let ([total (vector-ref row 0)] [deleted (vector-ref row 1)])
           (cond
             [(and named? (> deleted 0)) #f]
             [(and (> total 0) (= deleted total)) (%make-outcome 'deleted '() '() #f)]
             [else (%make-outcome 'known (%of-original db hash) '() #f)])))))

(define (%kept-whole? hash format)
  (let ([path (%original hash format)])
    (and (file-exists? path) (equal? hash (%hash (call-with-port (open-file-input-port path) get-bytevector-all))))))

;; Naming a file again is also how the user mends its kept copy, which is
;; then read again.
(define (%mend! db hash bytes)
  (let ([format (vector-ref (sqlite-row db "select format from original where hash = ?" hash) 0)])
    (unless (%kept-whole? hash format)
      (%keep! bytes hash format)
      (%transaction db (lambda () (sqlite-execute db "update original set rules = 0 where hash = ?" hash))))))

(define (%import db path formats named?)
  (let* ([found (and (file-exists? path) (file-regular? path) (assoc (extension path) formats))]
         [bytes (cond
                  [(not (file-exists? path)) (unread "no such file")]
                  [(not (file-regular? path)) (unread "not a file")]
                  [(not found) (unread "no format reads it")]
                  [else (%attempt (lambda () (%read-bytes path)))])])
    (if (outcome? bytes)
        bytes
        (let ([hash (%hash bytes)])
          (or (let ([known (%known db hash named?)])
                (when (and known named?) (%mend! db hash bytes))
                known)
              (let ([recordings (%attempt (lambda () (%recordings (cdr found) bytes)))])
                (if (outcome? recordings)
                    recordings
                    (%store! db path hash (car found) (cdr found) bytes recordings named?))))))))

(define (%store! db path hash format reader bytes recordings named?)
  (%keep! bytes hash format)
  (let* ([before '()]
         [written
          (%transaction db
            (lambda ()
              ;; Another writer may have imported it since.
              (or (%known db hash named?)
                  (begin
                    (set! before (%ids-of-original db hash))
                    (when named? (sqlite-execute db "update entry set deleted = 0 where original = ?" hash))
                    (sqlite-execute db
                      "insert into original (hash, format, name, imported, rules, reader) values (?, ?, ?, ?, ?, ?)
                         on conflict (hash) do update
                         set format = excluded.format, rules = excluded.rules, reader = excluded.reader, failure = null"
                      hash format (path-last path) (* 1000 (time-second (current-time 'time-utc)))
                      rules-version (%file-format-version reader))
                    (%write-recordings! db hash recordings)))))])
    (if (outcome? written)
        written
        (let* ([added (map (lambda (id) (%by-id db id)) (reverse written))]
               [overlaps (apply append (map (lambda (a) (%overlapping db a)) added))])
          (%spawn-changed! (%union before written))
          (%make-outcome 'added added overlaps #f)))))

(define (%union ids others)
  (append ids (filter (lambda (id) (not (memv id ids))) others)))

(define (import-into! db path formats)
  "Imports the file at PATH on the connection DB, as for a walked folder: what was deleted stays deleted. FORMATS is the entries of activities/store:formats."
  (unless (string? path) (assertion-violation 'activities/store:import-into! "not a string" path))
  (%import db path formats #f))

(define (import-file! path)
  (unless (string? path) (assertion-violation 'activities/store:import-file! "not a string" path))
  (let ([entries (tables:entries formats)])
    (%call (lambda (db) (%import db path entries #t)))))

(define (%loaded format formats)
  (let ([found (assoc format formats)])
    (and found (file-format? (cdr found)) (cdr found))))

(define (stale-originals db formats)
  "Returns the hashes of the originals that the rules in force, or their loaded format, have not read, and of those whose activities were dropped and whose format is not loaded."
  (filter values
    (map (lambda (row)
           (let ([reader (%loaded (vector-ref row 1) formats)] [rules (vector-ref row 2)])
             (and (if reader
                      (or (not (= rules rules-version)) (not (= (vector-ref row 3) (%file-format-version reader))))
                      ;; Rules 0 marks derived tables made anew, which left
                      ;; this original with no activity to show.
                      (and (= rules 0) (= (vector-ref row 4) 1)))
                  (vector-ref row 0))))
      (sqlite-rows db "select hash, format, rules, reader,
                         exists (select 1 from entry e where e.original = hash and not e.deleted)
                         from original order by imported, hash"))))

(define (read-again! db hash formats)
  "Reads the kept file of HASH again, replacing its activities, or keeping them when it cannot be read; returns its file's name and an outcome."
  (let* ([row (sqlite-row db "select format, name from original where hash = ?" hash)]
         [reader (%loaded (vector-ref row 0) formats)])
    (values (vector-ref row 1)
      (if reader
          (%read-kept! db hash reader (%original hash (vector-ref row 0)))
          (unread "no format reads it")))))

(define (%read-kept! db hash reader path)
  (let ([recordings
         (%attempt
           (lambda ()
             (unless (file-exists? path) (errorf #f "the kept file is gone"))
             (let ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)])
               (unless (equal? hash (%hash bytes)) (errorf #f "the kept file is damaged"))
               (%recordings reader bytes))))])
    (let ([before (%ids-of-original db hash)])
      (%transaction db
        (lambda ()
          (sqlite-execute db "update original set rules = ?, reader = ?, failure = ? where hash = ?"
            rules-version (%file-format-version reader) (and (outcome? recordings) (outcome-reason recordings)) hash)
          (unless (outcome? recordings) (%write-recordings! db hash recordings))))
      (cond
        [(outcome? recordings) recordings]
        [else
         (%spawn-changed! (%union before (%ids-of-original db hash)))
         (%make-outcome 'added (%of-original db hash) '() #f)]))))

(for-each
  (lambda (entry)
    (tables:set! sports (car entry) (apply %make-sport-kind (cdr entry))))
  `((running "Run" "run" ,(rate pace) ,(cadence steps))
    (trail-running "Trail run" "run" ,(rate pace) ,(cadence steps))
    (track-running "Track run" "run" ,(rate pace) ,(cadence steps))
    (treadmill-running "Treadmill run" "run" ,(rate pace) ,(cadence steps))
    (cycling "Ride" "ride" ,(rate speed) ,(cadence turns))
    (mountain-biking "Mountain bike ride" "ride" ,(rate speed) ,(cadence turns))
    (gravel-cycling "Gravel ride" "ride" ,(rate speed) ,(cadence turns))
    (indoor-cycling "Indoor ride" "ride" ,(rate speed) ,(cadence turns))
    (virtual-cycling "Virtual ride" "ride" ,(rate speed) ,(cadence turns))
    (walking "Walk" "walk" ,(rate pace) ,(cadence steps))
    (hiking "Hike" "hike" ,(rate pace) ,(cadence steps))
    (pool-swimming "Pool swim" "swim" ,(rate pace-100) ,(cadence strokes))
    (open-water-swimming "Open water swim" "swim" ,(rate pace-100) ,(cadence strokes))
    (rowing "Row" "row" ,(rate pace-500) ,(cadence strokes))
    (indoor-rowing "Indoor row" "row" ,(rate pace-500) ,(cadence strokes))
    (strength "Strength" "strength session" ,(rate speed) ,(cadence turns))
    (yoga "Yoga" "yoga session" ,(rate speed) ,(cadence turns))
    (other "Activity" "activity" ,(rate speed) ,(cadence turns))))

(for-each
  (lambda (entry) (tables:set! series-kinds (car entry) (apply %make-series-kind (cdr entry))))
  '((time #f second)
    (latitude #f degree)
    (longitude #f degree)
    (stretch #f one)
    (altitude "Elevation" metre)
    (distance "Distance" metre)
    (speed "Speed" metre-per-second)
    (heart-rate "Heart rate" beat-per-minute)
    (cadence "Cadence" turn-per-minute)
    (power "Power" watt)
    (temperature "Temperature" celsius)))

(for-each
  (lambda (entry) (tables:set! figure-kinds (car entry) (apply %make-figure-kind (cdr entry))))
  '((elapsed-time "Elapsed time" second)
    (timer-time "Timer time" second)
    (moving-time "Moving time" second)
    (distance "Distance" metre)
    (average-speed "Average speed" metre-per-second)
    (climb "Climb" metre)
    (descent "Descent" metre)
    (highest "Highest" metre)
    (lowest "Lowest" metre)
    (average-heart-rate "Average heart rate" beat-per-minute)
    (average-cadence "Average cadence" turn-per-minute)
    (average-power "Average power" watt)
    (weighted-power "Weighted power" watt)
    (energy "Energy" joule)))
