#!tuna
(plugin (activities store))
(import (tables) (hooks) (plugins) (activities on-thread) (rename (activities figures) (no-times figures:no-times)) (activities matching) (sqlite) (digest) (only (host) host-sync-file!)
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
  "Called after a change to the activities with the ids of every one added, gone or changed: by an import, a file read again, a rename, notes, a deletion, a join, a split, a choice of recording or of the order of sources.")

(hooks:define-hook split
  "Called after a recording is split off an activity, with the id of the activity and that of the one the recording makes, before activities/store:changed.")

;; An activity is a workout: one recording, or several that are of it, judged
;; by the main one. MEMBERS are its recordings' ids, hashes and places, the
;; one the id is named after first, and EARLIER the hashes and places of the
;; files they were read from before.
(define-record-type (%activity %make-activity activity?)
  (sealed #t)
  (fields (immutable id activity-id) (immutable sport activity-sport) (immutable start activity-start)
          (immutable zone activity-zone) (immutable name activity-name) (immutable notes activity-notes)
          (immutable device activity-device) (immutable file activity-file) (immutable format activity-format)
          (immutable hash activity-hash) (immutable place activity-place) (immutable figures %activity-figures)
          (immutable members %activity-members) (immutable earlier %activity-earlier) (immutable samples-key activity-samples-key)))

(define-record-type (%recording %make-recording recording?)
  (sealed #t)
  (fields (immutable id recording-id) (immutable file recording-file) (immutable format recording-format)
          (immutable hash recording-hash) (immutable place recording-place) (immutable device recording-device)
          (immutable start recording-start) (immutable zone %recording-zone) (immutable figures %recording-figures) (immutable series recording-series)
          (immutable main? recording-main?) (immutable lent recording-lent) (immutable given recording-given)))

(define-record-type (%outcome %make-outcome outcome?)
  (sealed #t)
  (fields (immutable status outcome-status) (immutable activities outcome-activities)
          (immutable recordings outcome-recordings) (immutable reason outcome-reason)))

(define (%check-activity who a)
  (unless (activity? a) (assertion-violation who "not an activity" a)))

(define (%zone-seconds zone)
  (let ([minutes (+ (* 60 (string->number (substring zone 1 3))) (string->number (substring zone 4 6)))])
    (* 60 (if (char=? (string-ref zone 0) #\-) (- minutes) minutes))))

(define (%local seconds zone)
  (let ([ms (exact (round (* 1000 seconds)))])
    (instant->zoned-date-time
      (make-instant (div ms 1000) (* (mod ms 1000) 1000000))
      (if zone (fixed-time-zone (%zone-seconds zone)) (local-time-zone)))))

(define (activity-local-start a)
  (%check-activity 'activities/store:activity-local-start a)
  (%local (activity-start a) (activity-zone a)))

(define (recording-local-start r)
  (%check-recording 'activities/store:recording-local-start r)
  (%local (recording-start r) (%recording-zone r)))

(define (activity-recording-ids a)
  "Returns the ids of the recordings of A, the one A's id is named after first."
  (%check-activity 'activities/store:activity-recording-ids a)
  (map car (%activity-members a)))

(define (activity-keys a)
  "Returns the hash and the place of each recording of A, in pairs, the one A's id is named after first, then those of the files its recordings were read from before."
  (%check-activity 'activities/store:activity-keys a)
  (append (map cdr (%activity-members a)) (%activity-earlier a)))

(define (figure a name)
  (%check-activity 'activities/store:figure a)
  (unless (symbol? name) (assertion-violation 'activities/store:figure "not a symbol" name))
  (cond [(assq name (%activity-figures a)) => cdr] [else #f]))

(define (%check-recording who r)
  (unless (recording? r) (assertion-violation who "not a recording" r)))

(define (recording-figure r name)
  (%check-recording 'activities/store:recording-figure r)
  (unless (symbol? name) (assertion-violation 'activities/store:recording-figure "not a symbol" name))
  (cond [(assq name (%recording-figures r)) => cdr] [else #f]))

(define (unread reason)
  (unless (string? reason) (assertion-violation 'activities/store:unread "not a string" reason))
  (%make-outcome 'unread '() '() reason))

(define %kept-shape 2)
(define %derived-shape 2)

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

;; What keeping shape 2 adds to shape 1. WORKOUT is the one the user's join,
;; split, choice or deletion put a recording in, else matching decides; START,
;; LENGTH and SPORT are a deleted one's, so that what matches it stays away.
;; A source's own title, description and figures cannot be read from a file
;; again.
(define %kept-additions
  "alter table entry add column workout integer;
   alter table entry add column chosen integer not null default 0;
   alter table entry add column start integer;
   alter table entry add column length integer;
   alter table entry add column sport text;
   create index entry_deleted on entry (start) where deleted = 1;
   create table given (
     entry integer primary key references entry, giver text not null, title text, description text, figures text not null
   ) strict;
   create table source (name text primary key, rank integer not null) strict, without rowid;")

(define %derived-indexes
  "create index activity_workout on activity (workout);
   create index activity_others on activity (workout) where main = 0;
   create index activity_length on activity (length);
   create table borrowed_series (
     activity integer not null references activity on delete cascade,
     name text not null, samples blob not null,
     primary key (activity, name)
   ) strict;
   create table lender (
     activity integer not null references activity on delete cascade,
     name text not null, donor integer not null,
     primary key (activity, name, donor)
   ) strict, without rowid;
   create table borrowed_figure (
     activity integer not null references activity on delete cascade,
     lap integer not null, name text not null, value real not null,
     primary key (activity, lap, name)
   ) strict, without rowid;")

;; A row of activity is a recording: WORKOUT is the id of its activity, and
;; MAIN marks the one that is judged by.
(define %derived-tables
  "create table activity (
     id integer primary key references entry,
     sport text not null, start integer not null, zone text, name text, device text,
     length integer not null default 0, workout integer not null default 0, main integer not null default 1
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

(define (%upgrade-kept! db)
  (sqlite-execute-script db %kept-additions)
  ;; Read again, those deleted tell the times that keep their matches away.
  (sqlite-execute db "update original set rules = 0 where hash in (select original from entry where deleted = 1)"))

(define (%make-derived! db)
  (sqlite-execute-script db %derived-tables)
  (sqlite-execute-script db %derived-indexes))

;; Shape 1 has what matching asks, so its workouts are made where they are,
;; and none is missing until its file is read again.
(define (%upgrade-derived! db)
  (sqlite-execute-script db
    "alter table activity add column length integer not null default 0;
     alter table activity add column workout integer not null default 0;
     alter table activity add column main integer not null default 1;
     update activity set workout = id, length = coalesce(
       (select cast(round(value * 1000) as integer) from figure
          where activity = activity.id and lap = 0 and name = 'elapsed-time'), 0);")
  (sqlite-execute-script db %derived-indexes)
  (%regroup! db (%component db (%column db "select id from activity"))))

(define (%make-tables! db)
  (sqlite-execute db "create table if not exists shape (kept integer not null, derived integer not null) strict")
  ;; A file a recording was read from before, which stays kept and is not
  ;; read again.
  (sqlite-execute db "create table if not exists earlier (
                        entry integer not null references entry, original text not null references original,
                        place integer not null, primary key (entry, original)) strict, without rowid")
  (let ([shape (sqlite-row db "select kept, derived from shape")])
    (cond
      [(not shape)
       (sqlite-execute-script db %kept-tables)
       (sqlite-execute-script db %kept-additions)
       (%make-derived! db)
       (sqlite-execute db "insert into shape values (?, ?)" %kept-shape %derived-shape)]
      [(> (vector-ref shape 0) %kept-shape)
       (errorf 'activities "The activities were written by a newer version of the activities plugin")]
      [else
       (when (= (vector-ref shape 0) 1) (%upgrade-kept! db))
       (case (vector-ref shape 1)
         [(2) (void)]
         [(1) (%upgrade-derived! db)]
         [else
          (sqlite-execute-script db
            "drop table if exists borrowed_series; drop table if exists lender; drop table if exists borrowed_figure;
             drop table if exists series; drop table if exists figure; drop table if exists activity;")
          (%make-derived! db)
          (sqlite-execute db "update original set rules = 0")])
       (sqlite-execute db "update shape set kept = ?, derived = ?" %kept-shape %derived-shape)])))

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
  (unless (null? ids) (spawn-task (lambda (restore) (changed ids)))))

(define (%column db query . arguments)
  (map (lambda (row) (vector-ref row 0)) (apply sqlite-rows db query arguments)))

(define (%seconds ms)
  (if (= 0 (mod ms 1000)) (div ms 1000) (/ ms 1000.0)))

(define (%marks ids)
  (if (null? (cdr ids)) "?" (string-append "?," (%marks (cdr ids)))))

;; ---- matching

(define %candidate-columns
  "select a.id, a.sport, a.start, a.length, e.original, e.place, o.format, a.device, e.workout, e.chosen, a.workout
     from activity a join entry e on e.id = a.id join original o on o.hash = e.original ")

(define (%row->candidate row)
  (make-candidate (vector-ref row 0) (string->symbol (vector-ref row 1)) (vector-ref row 2) (vector-ref row 3)
    (vector-ref row 4) (vector-ref row 5) (vector-ref row 6) (vector-ref row 7) (vector-ref row 8)
    (eqv? 1 (vector-ref row 9)) '()))

(define (%candidate db id)
  (let ([row (sqlite-row db (string-append %candidate-columns "where a.id = ?") id)])
    (and row (%row->candidate row))))

;; The recordings that start early enough and end late enough to share time
;; with START and LENGTH.
(define (%near db start length)
  (let ([most (vector-ref (sqlite-row db "select coalesce(max(length), 0) from activity where length <= ?" longest) 0)])
    (map %row->candidate
      (sqlite-rows db (string-append %candidate-columns "where a.start between ? and ? and a.start + a.length > ?")
        (- start most) (+ start length) start))))

;; The recordings that may be grouped otherwise when one of SEEDS changes:
;; those that match it, share its activity or were put where it was, and so
;; on from those.
(define (%component db seeds)
  (let ([seen (make-eqv-hashtable)])
    (let loop ([queue seeds] [out '()])
      (cond
        [(null? queue) out]
        [(hashtable-ref seen (car queue) #f) (loop (cdr queue) out)]
        [else
         (hashtable-set! seen (car queue) #t)
         (let ([row (sqlite-row db (string-append %candidate-columns "where a.id = ?") (car queue))])
           (if (not row)
               (loop (cdr queue) out)
               (let* ([c (%row->candidate row)]
                      [fixed (candidate-fixed c)]
                      [linked (append
                                (map candidate-id
                                  (filter (lambda (other) (matches? c other))
                                    (%near db (candidate-start c) (candidate-length c))))
                                (%column db "select id from activity where workout = ?" (vector-ref row 10))
                                (if fixed
                                    (%column db "select a.id from activity a join entry e on e.id = a.id where e.workout = ?" fixed)
                                    '()))])
                 (loop (append linked (cdr queue)) (cons (car queue) out)))))]))))

(define (%source-ranks db)
  (let ([ranks (make-hashtable string-hash string=?)])
    (for-each (lambda (row) (hashtable-set! ranks (vector-ref row 0) (vector-ref row 1)))
      (sqlite-rows db "select name, rank from source"))
    (let ([last (hashtable-size ranks)])
      (lambda (device) (or (and device (hashtable-ref ranks device #f)) last)))))

(define (%with-series! db c)
  (candidate-series-set! c (map string->symbol (%column db "select name from series where activity = ?" (candidate-id c))))
  c)

(define (%ordered db members)
  (main-order (map (lambda (c) (%with-series! db c)) members) (%source-ranks db)))

;; Puts the recordings IDS, which are all that may be grouped with each
;; other, in their activities, and fills each activity's main recording.
(define (%regroup! db ids)
  (for-each
    (lambda (members)
      (let* ([n (number members)]
             [order (if (null? (cdr members)) members (%ordered db members))]
             [main (if (null? (cdr members)) (car members) (main-of order))])
        (for-each
          (lambda (c)
            (let ([id (candidate-id c)])
              (sqlite-execute db "update activity set workout = ?, main = ? where id = ?" n (if (eq? c main) 1 0) id)
              (sqlite-execute db "delete from borrowed_series where activity = ?" id)
              (sqlite-execute db "delete from lender where activity = ?" id)
              (sqlite-execute db "delete from borrowed_figure where activity = ?" id)))
          members)
        (unless (null? (cdr members))
          (%borrow! db main (remq main order)))))
    (group (filter values (map (lambda (id) (%candidate db id)) ids)))))

;; What tells whether the activities of IDS are as they were.
(define (%signatures db ids)
  (let ([out (make-eqv-hashtable)])
    (%sign! db ids out)
    out))

(define (%sign! db ids out)
  (for-each
    (lambda (id)
      (let ([row (sqlite-row db "select workout from activity where id = ?" id)])
        (when (and row (not (hashtable-contains? out (vector-ref row 0))))
          (let ([n (vector-ref row 0)])
            (hashtable-set! out n
              (list (sqlite-rows db "select id, main from activity where workout = ? order by id" n)
                    (sqlite-rows db "select l.name, l.donor from lender l join activity a on a.id = l.activity
                                       where a.workout = ? order by l.name, l.donor" n)))))))
    ids))

(define (%workouts-of db ids)
  (filter values
    (map (lambda (id)
           (let ([row (sqlite-row db "select workout from activity where id = ?" id)])
             (and row (vector-ref row 0))))
      ids)))

(define (%id-set ids)
  (let ([out (make-eqv-hashtable)])
    (for-each (lambda (id) (hashtable-set! out id #t)) ids)
    out))

(define (%union ids others)
  (let ([seen (%id-set ids)])
    (fold-left
      (lambda (out id)
        (if (hashtable-contains? seen id)
            out
            (begin (hashtable-set! seen id #t) (cons id out))))
      ids others)))

;; The activities whose signature differs between BEFORE and AFTER.
(define (%differing before after)
  (filter (lambda (n) (not (equal? (hashtable-ref before n #f) (hashtable-ref after n #f))))
    (%union (vector->list (hashtable-keys before)) (vector->list (hashtable-keys after)))))

;; Calls MUTATE!, which changes the recordings of SEEDS or adds some and
;; returns the ids of all it touched, groups again, and returns the ids of the
;; activities that appeared, vanished or changed.
(define (%regrouping db seeds mutate!)
  (let* ([before-ids (%component db seeds)]
         [before (%signatures db before-ids)]
         [touched-before (%workouts-of db seeds)]
         [touched (mutate!)])
    (let* ([known (append before-ids touched)]
           [ids (%component db known)])
      ;; An activity that a new recording takes in is found only now, and is
      ;; still as it was.
      (%sign! db (let ([known (%id-set known)]) (remp (lambda (id) (hashtable-contains? known id)) ids)) before)
      (%regroup! db ids)
      (%union (%union (%union '() touched-before) (%workouts-of db touched))
        (%differing before (%signatures db ids))))))

;; ---- what a main recording lacks

;; The figures that are worked out from each series, and so follow it.
(define %rests-on
  '((heart-rate average-heart-rate) (cadence average-cadence) (power average-power weighted-power)
    (altitude climb descent highest lowest) (distance distance average-speed moving-time)))

;; Those a main recording has from its own times, which the borrowed distance
;; tells better.
(define %told-by-distance '(average-speed moving-time))

(define (%series db id)
  (map (lambda (row) (cons (string->symbol (vector-ref row 0)) (%decode (vector-ref row 1))))
    (sqlite-rows db "select name, samples from series where activity = ? order by name" id)))

;; DONOR's clock ahead of MAIN's, in seconds.
(define (%offset main donor)
  (inexact (/ (- (candidate-start donor) (candidate-start main)) 1000)))

;; The samples of DONOR's SERIES within MAIN's time, each as its time on
;; MAIN's clock, its stretch and DONOR.
(define (%donor-times main donor series)
  (let ([offset (%offset main donor)]
        [time (cdr (assq 'time series))]
        [stretch (cdr (assq 'stretch series))]
        [length (/ (candidate-length main) 1000.0)])
    (let loop ([i (- (flvector-length time) 1)] [out '()])
      (if (< i 0)
          out
          (let ([t (fl+ (flvector-ref time i) offset)])
            (loop (- i 1)
              (if (<= 0 t length) (cons (vector t (flvector-ref stretch i) donor) out) out)))))))

;; The first and last time of each stretch of SAMPLES, which are in order.
(define (%spans samples)
  (map (lambda (span) (cons (vector-ref span 1) (vector-ref span 2)))
    (fold-left
      (lambda (spans s)
        (let ([stretch (vector-ref s 1)] [t (vector-ref s 0)])
          (if (and (pair? spans) (fl= (vector-ref (car spans) 0) stretch))
              (begin (vector-set! (car spans) 2 t) spans)
              (cons (vector stretch t t) spans))))
      '() samples)))

;; A main recording with no samples takes its times from those that have
;; some, each where no earlier one was recording. A stretch ends where the
;; recording it comes from changes.
(define (%borrowed-times main donors)
  (let loop ([rest donors] [spans '()] [kept '()])
    (if (pair? rest)
        (let* ([its (%donor-times main (car (car rest)) (cdr (car rest)))]
               [free (remp (lambda (s)
                             (exists (lambda (span) (fl<= (car span) (vector-ref s 0) (cdr span))) spans))
                       its)])
          (loop (cdr rest) (append (%spans its) spans) (append kept free)))
        (and (pair? kept)
             (let* ([all (list->vector (list-sort (lambda (a b) (fl< (vector-ref a 0) (vector-ref b 0))) kept))]
                    [n (vector-length all)]
                    [time (make-flvector n)]
                    [stretch (make-flvector n 0.0)])
               (do ([i 0 (fx+ i 1)]) ((fx= i n))
                 (let ([s (vector-ref all i)])
                   (flvector-set! time i (vector-ref s 0))
                   (when (fx> i 0)
                     (let* ([before (vector-ref all (fx- i 1))]
                            [same? (and (eq? (vector-ref s 2) (vector-ref before 2)) (fl= (vector-ref s 1) (vector-ref before 1)))])
                       (flvector-set! stretch i (fl+ (flvector-ref stretch (fx- i 1)) (if same? 0.0 1.0)))))))
               (list (cons 'time time) (cons 'stretch stretch)))))))

(define (%some-known? v)
  (let loop ([i 0])
    (and (fx< i (flvector-length v))
         (or (not (flnan? (flvector-ref v i))) (loop (fx+ i 1))))))

;; A distance counts from where the main recording's time begins, and goes on
;; from where it was when another recording takes over, as each counts from
;; its own start. FROM tells which one each of VALUES is of.
(define (%one-distance! values from)
  (let loop ([i 0] [last 0.0] [shift 0.0] [current #f])
    (when (fx< i (flvector-length values))
      (let ([lender (vector-ref from i)])
        (if lender
            (let* ([shift (if (eqv? lender current) shift (fl- last (flvector-ref values i)))]
                   [value (fl+ (flvector-ref values i) shift)])
              (flvector-set! values i value)
              (loop (fx+ i 1) value shift lender))
            (loop (fx+ i 1) last shift current))))))

;; The series NAME at TIMES, on MAIN's clock, each sample from the first of
;; DONORS that recorded then, followed by the ids of those any came from, or
;; #f when none did.
(define (%borrowed main times name donors)
  (let* ([n (flvector-length times)]
         [values (make-flvector n +nan.0)]
         [from (make-vector n #f)])
    (for-each
      (lambda (d)
        (cond
          [(assq name (cdr d)) =>
           (lambda (own)
             (let ([theirs (line-up times (fl- 0.0 (%offset main (car d)))
                             (cdr (assq 'time (cdr d))) (cdr (assq 'stretch (cdr d))) (cdr own)
                             (and (memq name '(latitude longitude distance altitude)) #t))])
               (do ([i 0 (fx+ i 1)]) ((fx= i n))
                 (when (and (not (vector-ref from i)) (not (flnan? (flvector-ref theirs i))))
                   (vector-set! from i (candidate-id (car d)))
                   (flvector-set! values i (flvector-ref theirs i))))))]))
      donors)
    (and (%some-known? values)
         (begin
           (when (eq? name 'distance) (%one-distance! values from))
           (cons values
             (filter (lambda (id) (and (memv id (vector->list from)) #t))
               (map (lambda (d) (candidate-id (car d))) donors)))))))

(define (%borrow! db main donors)
  (let* ([own (%series db (candidate-id main))]
         [theirs (filter (lambda (d) (pair? (cdr d))) (map (lambda (c) (cons c (%series db (candidate-id c)))) donors))]
         [axis (cond
                 [(assq 'time own) (filter (lambda (s) (memq (car s) '(time stretch))) own)]
                 [(null? theirs) #f]
                 [else (%borrowed-times main theirs)])]
         [wanted (fold-left
                   (lambda (names d)
                     (fold-left (lambda (names s)
                                  (if (or (memq (car s) '(time stretch)) (assq (car s) own) (memq (car s) names))
                                      names
                                      (cons (car s) names)))
                       names (cdr d)))
                   '() theirs)])
    (when axis
      (let* ([times (cdr (assq 'time axis))]
             [borrowed
              (filter values
                (map (lambda (name)
                       (let ([found (%borrowed main times name theirs)])
                         (and found (cons name found))))
                  (reverse wanted)))])
        (unless (null? borrowed)
          (let ([keep! (lambda (name samples lenders)
                         (sqlite-execute db "insert into borrowed_series values (?, ?, ?)"
                           (candidate-id main) (symbol->string name) (%encode samples))
                         (for-each (lambda (donor)
                                     (sqlite-execute db "insert into lender values (?, ?, ?)"
                                       (candidate-id main) (symbol->string name) donor))
                           lenders))])
            (unless (assq 'time own)
              (let ([lenders (map (lambda (d) (candidate-id (car d))) theirs)])
                (for-each (lambda (s) (keep! (car s) (cdr s) lenders)) axis)))
            (for-each (lambda (b) (keep! (car b) (cadr b) (cddr b))) borrowed))
          (%borrowed-figures! db main
            (append axis (remp (lambda (s) (memq (car s) '(time stretch))) own)
              (map (lambda (b) (cons (car b) (cadr b))) borrowed))
            (map car borrowed)))))))

;; The figures that rest on the series NAMES, worked out by the rules from the
;; SERIES as filled, for the whole and for each of the main recording's laps.
(define (%borrowed-figures! db main series names)
  (let* ([id (candidate-id main)]
         [laps (let loop ([rows (sqlite-rows db "select lap, name, value from figure where activity = ? and lap > 0
                                                   and name in ('start', 'elapsed-time', 'timer-time') order by lap desc" id)]
                          [number #f] [lap '()] [later '()])
                 (cond
                   [(null? rows) (if number (cons lap later) later)]
                   [else
                    (let* ([row (car rows)] [pair (cons (string->symbol (vector-ref row 1)) (vector-ref row 2))])
                      (if (eqv? (vector-ref row 0) number)
                          (loop (cdr rows) number (cons pair lap) later)
                          (loop (cdr rows) (vector-ref row 0) (list pair) (if number (cons lap later) later))))]))]
         [derived (guard (c [(not (or (cancelled? c) (warning-only? c))) (report c) #f])
                    (car (derive-recordings
                           (list `((sport . ,(candidate-sport main)) (start . 0)
                                   (series ,@(map (lambda (s) (cons (car s) (%vector (cdr s)))) series))
                                   (laps ,@laps))))))]
         [resting (apply append (map (lambda (name) (cond [(assq name %rests-on) => cdr] [else '()])) names))])
    (when derived
      (for-each
        (lambda (lap figures)
          (let ([own (map string->symbol (%column db "select name from figure where activity = ? and lap = ?" id lap))])
            (for-each
              (lambda (p)
                (when (and (memq (car p) resting) (or (not (memq (car p) own)) (memq (car p) %told-by-distance)))
                  (sqlite-execute db "insert into borrowed_figure values (?, ?, ?, ?)"
                    id lap (symbol->string (car p)) (inexact (cdr p)))))
              figures)))
        (iota (+ 1 (length (derived-laps derived))))
        (cons (derived-figures derived) (derived-laps derived))))))

(define (%vector v)
  (let ([out (make-vector (flvector-length v))])
    (do ([i 0 (fx+ i 1)]) ((fx= i (flvector-length v)) out)
      (vector-set! out i (flvector-ref v i)))))

;; ---- reading activities

(define %activity-columns
  "select a.workout, a.sport, a.start, a.zone, a.name, a.device, o.name, o.format, o.hash, e.place, o.rules, o.reader,
          a.id, e.name, e.notes, g.title
     from activity a join entry e on e.id = a.id join original o on o.hash = e.original
     left join given g on g.entry = a.id ")

(define %other-columns
  "select a.workout, a.id, e.name, e.notes, o.hash, e.place, a.name, g.title, a.main
     from activity a join entry e on e.id = a.id join original o on o.hash = e.original
     left join given g on g.entry = a.id ")

;; Past this many a query for all that have several recordings costs less than
;; one for each.
(define %one-by-one 50)

(define (%grouped rows key)
  (let ([out (make-eqv-hashtable)])
    (for-each (lambda (row) (hashtable-update! out (vector-ref row key) (lambda (more) (cons row more)) '()))
      (reverse rows))
    out))

;; The recordings of each of WORKOUTS besides its main one.
(define (%others db workouts)
  (%grouped
    (if (< (length workouts) %one-by-one)
        (apply append
          (map (lambda (n) (sqlite-rows db (string-append %other-columns "where a.main = 0 and a.workout = ? order by a.id") n))
            workouts))
        (sqlite-rows db (string-append %other-columns "where a.main = 0 order by a.id")))
    0))

(define (%donors db ids)
  (let ([query "select l.activity, l.name, o.hash, e.place, o.rules, o.reader from lender l
                  join entry e on e.id = l.donor join original o on o.hash = e.original "])
    (%grouped
      (if (< (length ids) %one-by-one)
          (apply append
            (map (lambda (id) (sqlite-rows db (string-append query "where l.activity = ? order by l.name, l.donor") id)) ids))
          (sqlite-rows db (string-append query "order by l.name, l.donor")))
      0)))

;; What the user wrote on deleted recordings of an activity is still of it.
(define (%deleted-texts db)
  (%grouped
    (sqlite-rows db "select workout, id, name, notes from entry
                       where deleted = 1 and workout is not null and (name is not null or notes is not null) order by id")
    0))

(define (%first-given texts) (find values texts))

;; The notes of each recording, one after another, so that joining loses none.
(define (%joined-notes notes)
  (let ([notes (filter values notes)])
    (and (pair? notes)
         (fold-left (lambda (all one) (string-append all "\n\n" one)) (car notes) (cdr notes)))))

;; The hashes and places of the files each recording was read from before.
(define (%earlier db)
  (%grouped (sqlite-rows db "select entry, original, place from earlier order by entry, original") 0))

(define (%row->activity row others deleted donors figures earlier)
  (let* ([n (vector-ref row 0)] [id (vector-ref row 12)]
         [main (vector id (vector-ref row 13) (vector-ref row 14) (vector-ref row 8) (vector-ref row 9))]
         [members (cons main (map (lambda (o) (vector (vector-ref o 1) (vector-ref o 2) (vector-ref o 3) (vector-ref o 4) (vector-ref o 5)))
                               others))]
         ;; The recording the id is named after first, as its texts come.
         [first? (lambda (m) (eqv? (vector-ref m 0) n))]
         [texts (append (map (lambda (m) (vector (vector-ref m 0) (vector-ref m 1) (vector-ref m 2))) members)
                  (map (lambda (d) (vector (vector-ref d 1) (vector-ref d 2) (vector-ref d 3))) deleted))]
         ;; The title an activity has stays when another recording joins it.
         [titles (list-sort (lambda (a b) (and (not (eqv? (car b) n)) (or (eqv? (car a) n) (< (car a) (car b)))))
                   (cons (cons id (or (vector-ref row 15) (vector-ref row 4)))
                     (map (lambda (o) (cons (vector-ref o 1) (or (vector-ref o 7) (vector-ref o 6)))) others)))]
         [texts (let-values ([(own rest) (partition first? (list-sort (lambda (a b) (< (vector-ref a 0) (vector-ref b 0))) texts))])
                  (append own rest))])
    (let-values ([(own rest) (partition first? members)])
      (%make-activity n (string->symbol (vector-ref row 1)) (%seconds (vector-ref row 2)) (vector-ref row 3)
        (or (%first-given (map (lambda (t) (vector-ref t 1)) texts))
            (%first-given (map cdr titles)))
        (%joined-notes (map (lambda (t) (vector-ref t 2)) texts))
        (vector-ref row 5) (vector-ref row 6) (vector-ref row 7) (vector-ref row 8) (vector-ref row 9)
        figures
        (map (lambda (m) (cons (vector-ref m 0) (cons (vector-ref m 3) (vector-ref m 4))))
          (append own (list-sort (lambda (a b) (< (vector-ref a 0) (vector-ref b 0))) rest)))
        (apply append
          (map (lambda (m)
                 (map (lambda (e) (cons (vector-ref e 1) (vector-ref e 2))) (hashtable-ref earlier (vector-ref m 0) '())))
            members))
        (format "~s" (list (vector-ref row 8) (vector-ref row 9) (vector-ref row 10) (vector-ref row 11)
                       (map (lambda (d) (cdr (vector->list d))) donors)))))))

;; WHERE chooses among the main recordings.
(define (%select db where . arguments)
  (let ([figures (make-eqv-hashtable)])
    (define (read! table add)
      (for-each add
        (apply sqlite-rows db
          (string-append "select activity, name, value from " table " where lap = 0 and activity in
                            (select a.id from activity a join entry e on e.id = a.id " where ")")
          arguments)))
    (read! "figure"
      (lambda (row)
        (hashtable-update! figures (vector-ref row 0)
          (lambda (more) (cons (cons (string->symbol (vector-ref row 1)) (vector-ref row 2)) more))
          '())))
    (read! "borrowed_figure"
      (lambda (row)
        (let ([name (string->symbol (vector-ref row 1))])
          (hashtable-update! figures (vector-ref row 0)
            (lambda (more) (cons (cons name (vector-ref row 2)) (remp (lambda (p) (eq? (car p) name)) more)))
            '()))))
    (let* ([rows (apply sqlite-rows db (string-append %activity-columns where " order by a.start desc, a.workout desc") arguments)]
           [others (%others db (map (lambda (row) (vector-ref row 0)) rows))]
           [donors (%donors db (map (lambda (row) (vector-ref row 12)) rows))]
           [deleted (%deleted-texts db)]
           [earlier (%earlier db)])
      (map (lambda (row)
             (%row->activity row
               (hashtable-ref others (vector-ref row 0) '())
               (hashtable-ref deleted (vector-ref row 0) '())
               (hashtable-ref donors (vector-ref row 12) '())
               (hashtable-ref figures (vector-ref row 12) '())
               earlier))
        rows))))

(define (%by-id db id)
  (let ([found (%select db "where a.main = 1 and a.workout = ?" id)])
    (and (pair? found) (car found))))

(define activities
  (case-lambda
    [() (%call (lambda (db) (%select db "where a.main = 1")))]
    [(from to)
     (unless (and (real? from) (real? to))
       (assertion-violation 'activities/store:activities "not two times in seconds" from to))
     (%call
       (lambda (db)
         (%select db "where a.main = 1 and a.start >= ? and a.start < ?"
           (exact (ceiling (* 1000 from))) (exact (ceiling (* 1000 to))))))]))

(define (activity id)
  (unless (fixnum? id) (assertion-violation 'activities/store:activity "not an id" id))
  (%call (lambda (db) (%by-id db id))))

(define (nearest a count)
  "Returns up to COUNT other activities, those that start nearest to A first."
  (%check-activity 'activities/store:nearest a)
  (unless (and (fixnum? count) (fx> count 0)) (assertion-violation 'activities/store:nearest "not a positive count" count))
  (let* ([start (exact (round (* 1000 (activity-start a))))]
         [found (%call
                  (lambda (db)
                    (%select db "where a.main = 1 and a.workout in
                                   (select workout from activity where main = 1 and workout <> ? order by abs(start - ?), id limit ?)"
                      (activity-id a) start count)))]
         [apart (lambda (b) (abs (- (activity-start b) (activity-start a))))])
    (list-sort (lambda (x y) (< (apart x) (apart y))) found)))

(define (%main-id db a)
  (let ([row (sqlite-row db "select id from activity where workout = ? and main = 1" (activity-id a))])
    (and row (vector-ref row 0))))

(define (%lap-rows rows)
  (let loop ([rows rows] [number #f] [lap '()] [later '()])
    (cond
      [(null? rows) (if number (cons lap later) later)]
      [else
       (let* ([row (car rows)] [pair (cons (string->symbol (vector-ref row 1)) (vector-ref row 2))])
         (if (eqv? (vector-ref row 0) number)
             (loop (cdr rows) number (cons pair lap) later)
             (loop (cdr rows) (vector-ref row 0) (list pair) (if number (cons lap later) later))))])))

(define (laps a)
  (%check-activity 'activities/store:laps a)
  (%call
    (lambda (db)
      (let ([id (%main-id db a)])
        (%lap-rows
          (sqlite-rows db "select lap, name, value from figure f where activity = ? and lap > 0 and not exists
                             (select 1 from borrowed_figure b where b.activity = f.activity and b.lap = f.lap and b.name = f.name)
                           union all select lap, name, value from borrowed_figure where activity = ? and lap > 0
                           order by 1 desc, 2 desc" id id))))))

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

;; A borrowed series is one the main recording lacks, so the two never share a
;; name.
(define (%samples db a names)
  (let ([id (%main-id db a)]
        [query (lambda (where) (string-append "select name, samples from series where activity = ?" where
                                 " union all select name, samples from borrowed_series where activity = ?" where))]
        [series (lambda (row) (cons (string->symbol (vector-ref row 0)) (%decode (vector-ref row 1))))])
    (if (null? names)
        (map series (sqlite-rows db (string-append (query "") " order by 1") id id))
        (filter values
          (map (lambda (name)
                 (let ([row (sqlite-row db (query " and name = ?") id (symbol->string name) id (symbol->string name))])
                   (and row (series row))))
            names)))))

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

(define (%given db id)
  (let ([row (sqlite-row db "select giver, title, description, figures from given where entry = ?" id)])
    (and row
         `((giver . ,(vector-ref row 0)) (title . ,(vector-ref row 1)) (description . ,(vector-ref row 2))
           (figures . ,(read (open-input-string (vector-ref row 3))))))))

(define (recordings a)
  "Returns the recordings of A, the main one first and then in the order in which one lends what the main one lacks."
  (%check-activity 'activities/store:recordings a)
  (%call
    (lambda (db)
      (let* ([candidates (map %row->candidate
                           (sqlite-rows db (string-append %candidate-columns "where a.workout = ? order by a.id") (activity-id a)))]
             [main (%main-id db a)]
             [order (let-values ([(main others) (partition (lambda (c) (eqv? (candidate-id c) main)) (%ordered db candidates))])
                      (append main others))])
        (map (lambda (c)
               (let ([row (sqlite-row db "select o.name, o.format, o.hash, e.place, a.device, a.start, a.zone
                                            from activity a join entry e on e.id = a.id join original o on o.hash = e.original
                                            where a.id = ?" (candidate-id c))])
                 (%make-recording (candidate-id c) (vector-ref row 0) (vector-ref row 1) (vector-ref row 2) (vector-ref row 3)
                   (vector-ref row 4) (%seconds (vector-ref row 5)) (vector-ref row 6)
                   (map (lambda (row) (cons (string->symbol (vector-ref row 0)) (vector-ref row 1)))
                     (sqlite-rows db "select name, value from figure where activity = ? and lap = 0" (candidate-id c)))
                   (candidate-series c)
                   (eqv? (candidate-id c) main)
                   (map string->symbol
                     (%column db "select name from lender where activity = ? and donor = ?
                                    and name not in ('time', 'stretch') order by name" main (candidate-id c)))
                   (%given db (candidate-id c)))))
          order)))))

;; ---- what the user decides

;; The recordings whose texts are the activity N's, the one it is named after
;; first.
(define (%entries db n)
  (let ([ids (list-sort < (%column db "select id from activity where workout = ?
                                         union select id from entry where deleted = 1 and workout = ?" n n))])
    (if (memv n ids) (cons n (remv n ids)) ids)))

(define (%members db n)
  (%column db "select id from activity where workout = ? order by id" n))

(define (%write-change! a change)
  (%spawn-changed!
    (%call
      (lambda (db)
        (%transaction db (lambda () (change db (activity-id a))))))))

(define (%set-text! who column a text)
  (%check-activity who a)
  (unless (or (not text) (string? text)) (assertion-violation who "neither a string nor #f" text))
  (%write-change! a
    (lambda (db n)
      (let ([ids (%entries db n)])
        (cond
          [(null? ids) '()]
          [else
           (sqlite-execute db (string-append "update entry set " column " = ? where id = ?") text (car ids))
           (for-each (lambda (id) (sqlite-execute db (string-append "update entry set " column " = null where id = ?") id))
             (cdr ids))
           (list n)])))))

(define (rename! a text) (%set-text! 'activities/store:rename! "name" a text))

(define (set-notes! a text) (%set-text! 'activities/store:set-notes! "notes" a text))

(define (delete! a)
  (%check-activity 'activities/store:delete! a)
  (%write-change! a
    (lambda (db n)
      (let ([ids (%members db n)])
        (%union (list n)
          (%regrouping db ids
            (lambda ()
              (for-each
                (lambda (id)
                  (sqlite-execute db "update entry set deleted = 1, workout = ?, chosen = 0,
                                        (start, length, sport) = (select start, length, sport from activity where id = ?)
                                        where id = ?" n id id)
                  (sqlite-execute db "delete from activity where id = ?" id))
                ids)
              '())))))))

(define (join! a b)
  "Puts the recordings of B in A, which keeps its id, for good: no import or reading takes them apart."
  (%check-activity 'activities/store:join! a)
  (%check-activity 'activities/store:join! b)
  (when (eqv? (activity-id a) (activity-id b))
    (assertion-violation 'activities/store:join! "one activity, not two" a b))
  (%write-change! a
    (lambda (db n)
      (let ([ours (%members db n)] [theirs (%members db (activity-id b))])
        (when (or (null? ours) (null? theirs)) (errorf 'activities "This activity is no longer here"))
        (%union (list n (activity-id b))
          (%regrouping db (append ours theirs)
            (lambda ()
              (let ([chosen? (exists (lambda (id) (eqv? 1 (vector-ref (sqlite-row db "select chosen from entry where id = ?" id) 0))) ours)])
                (for-each
                  (lambda (id)
                    (sqlite-execute db "update entry set workout = ? where id = ?" n id)
                    (when (and chosen? (memv id theirs))
                      (sqlite-execute db "update entry set chosen = 0 where id = ?" id)))
                  (append ours theirs)))
              (sqlite-execute db "update entry set workout = ? where deleted = 1 and workout = ?" n (activity-id b))
              (append ours theirs))))))))

(define (%check-member db who n id)
  (let ([ids (%members db n)])
    (unless (memv id ids) (errorf 'activities "This recording is no longer of this activity"))
    ids))

;; An id that no recording will have and no activity has.
(define (%new-number! db)
  (sqlite-execute db "update sqlite_sequence set seq = seq + 1 where name = 'entry'")
  (vector-ref (sqlite-row db "select seq from sqlite_sequence where name = 'entry'") 0))

(define (%free-number db id n)
  (if (or (eqv? id n)
          (sqlite-row db "select 1 from entry where workout = ?1 and id <> ?1" id)
          (sqlite-row db "select 1 from activity where workout = ?1 and id <> ?1" id))
      (%new-number! db)
      id))

;; A text the recording split off holds goes with it only when the activity
;; keeps one of its own.
(define (%leave-text! db column id heir rest)
  (let ([text (vector-ref (sqlite-row db (string-append "select " column " from entry where id = ?") id) 0)])
    (when (and text
               (not (exists (lambda (other) (vector-ref (sqlite-row db (string-append "select " column " from entry where id = ?") other) 0))
                      rest)))
      (sqlite-execute db (string-append "update entry set " column " = ? where id = ?") text heir)
      (sqlite-execute db (string-append "update entry set " column " = null where id = ?") id))))

;; Returns the new activity's id and the ids of those changed.
(define (%split! db n id)
  (let* ([members (%check-member db 'split! n id)]
         [staying (remv id members)]
         [rest (remv id (%entries db n))])
    (when (null? staying) (errorf 'activities "This activity has one recording"))
    (let* ([heir (if (memv n staying) n (car staying))]
           [number (%free-number db id n)]
           [changed (%regrouping db members
                      (lambda ()
                        (%leave-text! db "name" id heir rest)
                        (%leave-text! db "notes" id heir rest)
                        (for-each (lambda (other) (sqlite-execute db "update entry set workout = ? where id = ?" n other)) rest)
                        (sqlite-execute db "update entry set workout = ?, chosen = 0 where id = ?" number id)
                        members))])
      (cons number (%union changed (list n number))))))

(define (split! a id)
  "Makes of the recording ID of A an activity of its own, for good, and returns its id. A keeps its id and what the user wrote."
  (%check-activity 'activities/store:split! a)
  (unless (fixnum? id) (assertion-violation 'activities/store:split! "not a recording's id" id))
  (let* ([from (activity-id a)]
         [done (%call (lambda (db) (%transaction db (lambda () (%split! db from id)))))]
         [number (car done)])
    (spawn-task
      (lambda (restore)
        (split from number)
        (changed (cdr done))))
    number))

(define (choose-main! a id)
  "Has A judged by its recording ID, for good."
  (%check-activity 'activities/store:choose-main! a)
  (unless (fixnum? id) (assertion-violation 'activities/store:choose-main! "not a recording's id" id))
  (%write-change! a
    (lambda (db n)
      (let ([ids (%check-member db 'choose-main! n id)])
        (%union (list n)
          (%regrouping db ids
            (lambda ()
              (for-each (lambda (other) (sqlite-execute db "update entry set chosen = ? where id = ?" (if (eqv? other id) 1 0) other))
                ids)
              ids)))))))

(define (source-order)
  "Returns the sources the user ordered, the first preferred first."
  (%call (lambda (db) (%column db "select name from source order by rank"))))

(define (sources)
  "Returns the sources of the recordings, those the user ordered first."
  (%call
    (lambda (db)
      (let ([ordered (%column db "select name from source order by rank")])
        (append ordered
          (filter (lambda (name) (not (member name ordered)))
            (%column db "select distinct device from activity where device is not null order by device")))))))

;; The order changes which recording an activity is judged by, and nothing of
;; which are its recordings.
(define (%order-sources! order)
  (%spawn-changed!
    (%call
      (lambda (db)
        (%transaction db
          (lambda ()
            (let* ([ids (%column db "select id from activity where workout in (select workout from activity where main = 0)")]
                   [before (%signatures db ids)])
              (sqlite-execute db "delete from source")
              (for-each (lambda (name rank) (sqlite-execute db "insert into source values (?, ?)" name rank))
                order (iota (length order)))
              (%regroup! db ids)
              (%differing before (%signatures db ids)))))))))

(define (prefer-source! name)
  "Puts the source NAME before the others, so that its recording is preferred where the user chose none."
  (unless (string? name) (assertion-violation 'activities/store:prefer-source! "not a string" name))
  (%order-sources! (cons name (remove name (source-order)))))

(define (clear-source-order!) (%order-sources! '()))

(define (%check-text who text)
  (unless (or (not text) (string? text)) (assertion-violation who "neither a string nor #f" text)))

(define (set-given! id giver title description figures)
  "Keeps what GIVER, the source of the recording ID, says of it, in place of what was given before: TITLE and DESCRIPTION, strings or #f, and FIGURES, an association list from a figure's name to its value as text. Kept apart from what the user wrote."
  (unless (fixnum? id) (assertion-violation 'activities/store:set-given! "not a recording's id" id))
  (unless (string? giver) (assertion-violation 'activities/store:set-given! "not a string" giver))
  (%check-text 'activities/store:set-given! title)
  (%check-text 'activities/store:set-given! description)
  (unless (and (list? figures) (for-all (lambda (p) (and (pair? p) (string? (car p)) (string? (cdr p)))) figures))
    (assertion-violation 'activities/store:set-given! "not an association list from strings to strings" figures))
  (%spawn-changed!
    (%call
      (lambda (db)
        (%transaction db
          (lambda ()
            (unless (sqlite-row db "select 1 from entry where id = ?" id)
              (assertion-violation 'activities/store:set-given! "no recording of this id" id))
            (let* ([new (vector giver title description (format "~s" figures))]
                   [old (sqlite-row db "select giver, title, description, figures from given where entry = ?" id)])
              (cond
                [(equal? old new) '()]
                [else
                 (sqlite-execute db "insert or replace into given values (?, ?, ?, ?, ?)"
                   id giver title description (vector-ref new 3))
                 (%workouts-of db (list id))]))))))))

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
(define (%temporary name)
  (string-append (%originals) "/" name "." (number->string (get-process-id)) "." (number->string (get-thread-id)) ".new"))

(define (%keep! bytes hash format)
  (let ([temporary (%temporary hash)])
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

(define (%start-ms d) (exact (round (* 1000 (derived-start d)))))

(define (%length-ms d) (exact (round (* 1000 (cdr (assq 'elapsed-time (derived-figures d)))))))

;; Whether D, a new recording of the file HASH, is of a deleted activity and
;; of none that is here.
(define (%of-deleted? db hash d)
  (let ([new (make-candidate 0 (derived-sport d) (%start-ms d) (%length-ms d) hash (derived-place d) "" #f #f #f '())])
    (define (matched? c) (and (not (string=? (candidate-original c) hash)) (matches? new c)))
    (and (not (exists matched? (%near db (candidate-start new) (candidate-length new))))
         (exists matched?
           (map (lambda (row)
                  (make-candidate (vector-ref row 0) (string->symbol (vector-ref row 1)) (vector-ref row 2) (vector-ref row 3)
                    (vector-ref row 4) 0 "" #f #f #f '()))
             (sqlite-rows db "select id, sport, start, length, original from entry
                                where deleted = 1 and start between ? and ? and sport is not null"
               (- (candidate-start new) longest) (+ (candidate-start new) (candidate-length new))))))))

;; Writes the activities of the file HASH and returns the ids of its
;; recordings that are not deleted. Unless the user NAMED the file, a new
;; recording of a deleted activity is deleted too.
(define (%write-recordings! db hash recordings named?)
  (sqlite-execute db "delete from activity where id in (select id from entry where original = ?)" hash)
  (fold-left
    (lambda (ids recording)
      (let* ([d (car recording)]
             [entry (sqlite-row db "select id, deleted from entry where original = ? and place = ?" hash (derived-place d))]
             [away? (if entry (eqv? (vector-ref entry 1) 1) (and (not named?) (%of-deleted? db hash d)))]
             [id (if entry
                     (vector-ref entry 0)
                     (begin
                       (sqlite-execute db "insert into entry (original, place) values (?, ?)" hash (derived-place d))
                       (sqlite-last-insert-rowid db)))])
        (cond
          [away?
           (sqlite-execute db "update entry set deleted = 1, start = ?, length = ?, sport = ? where id = ?"
             (%start-ms d) (%length-ms d) (symbol->string (derived-sport d)) id)
           ids]
          [else
           (sqlite-execute db "insert into activity (id, sport, start, zone, name, device, length, workout)
                                 values (?, ?, ?, ?, ?, ?, ?, coalesce((select workout from entry where id = ?), ?))"
             id (symbol->string (derived-sport d)) (%start-ms d) (derived-zone d) (derived-name d) (derived-device d)
             (%length-ms d) id id)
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

;; The activities that hold recordings of the file HASH, in the order of those
;; in the file.
(define (%of-original db hash)
  (let* ([found (%select db "where a.main = 1 and a.workout in
                               (select b.workout from activity b join entry f on f.id = b.id where f.original = ?)" hash)]
         [at (make-eqv-hashtable)])
    (fold-left (lambda (i id) (hashtable-set! at id i) (+ i 1)) 0 (%entries-of-original db hash))
    (let ([first (lambda (a)
                   (fold-left (lambda (least member) (min least (hashtable-ref at (car member) least)))
                     (hashtable-size at) (%activity-members a)))])
      (map cdr (list-sort (lambda (a b) (< (car a) (car b))) (map (lambda (a) (cons (first a) a)) found))))))

(define (%entries-of-original db hash)
  (%column db "select id from entry where original = ? order by place" hash))

(define (%ids-of-original db hash)
  (%column db "select a.id from activity a join entry e on e.id = a.id where e.original = ?" hash))

;; Naming a file is how the user brings back what was deleted of it.
(define (%known db hash named?)
  (let ([row (sqlite-row db "select count(e.id), coalesce(sum(e.deleted), 0) from original o
                               left join entry e on e.original = o.hash where o.hash = ? group by o.hash" hash)])
    (and row
         (let ([total (vector-ref row 0)] [deleted (vector-ref row 1)])
           (cond
             [(and named? (> deleted 0)) #f]
             [(and (> total 0) (= deleted total)) (%make-outcome 'deleted '() (%entries-of-original db hash) #f)]
             [else (%make-outcome 'known (%of-original db hash) (%entries-of-original db hash) #f)])))))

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

;; A database of shape 1 kept no times of what was deleted: they are read
;; before an import that must stay away from it.
(define (%time-deleted! db formats)
  (for-each (lambda (hash) (read-again! db hash formats))
    (%column db "select distinct original from entry where deleted = 1 and start is null")))

;; BYTES is the file's content, or an outcome that says why there is none.
(define (%import db name bytes formats named?)
  (if (outcome? bytes)
      bytes
      (let ([found (assoc (extension name) formats)] [hash (%hash bytes)])
        (or (let ([known (%known db hash named?)])
              (when (and known named?) (%mend! db hash bytes))
              known)
            (let ([recordings (%attempt (lambda () (%recordings (cdr found) bytes)))])
              (unless named? (%time-deleted! db formats))
              (if (outcome? recordings)
                  recordings
                  (%store! db name hash (car found) (cdr found) bytes recordings named?)))))))

(define (%file-bytes path formats)
  (cond
    [(not (file-exists? path)) (unread "no such file")]
    [(not (file-regular? path)) (unread "not a file")]
    [(not (assoc (extension path) formats)) (unread "no format reads it")]
    [else (%attempt (lambda () (%read-bytes path)))]))

(define (%store! db path hash format reader bytes recordings named?)
  (%keep! bytes hash format)
  (let* ([written '()]
         [ids '()]
         [known
          (%transaction db
            (lambda ()
              ;; Another writer may have imported it since.
              (or (%known db hash named?)
                  (begin
                    (set! ids
                      (%regrouping db (%ids-of-original db hash)
                        (lambda ()
                          (when named? (sqlite-execute db "update entry set deleted = 0 where original = ?" hash))
                          (sqlite-execute db
                            "insert into original (hash, format, name, imported, rules, reader) values (?, ?, ?, ?, ?, ?)
                               on conflict (hash) do update
                               set format = excluded.format, rules = excluded.rules, reader = excluded.reader, failure = null"
                            hash format (path-last path) (* 1000 (time-second (current-time 'time-utc)))
                            rules-version (%file-format-version reader))
                          (set! written (%write-recordings! db hash recordings named?))
                          written)))
                    #f))))])
    (or known
        (begin
          (%spawn-changed! ids)
          (%make-outcome (if (null? written) 'deleted 'added) (%of-original db hash) (%entries-of-original db hash) #f)))))

(define (import-into! db path formats)
  "Imports the file at PATH on the connection DB, as for a walked folder: what was deleted stays deleted. FORMATS is the entries of activities/store:formats."
  (unless (string? path) (assertion-violation 'activities/store:import-into! "not a string" path))
  (%import db path (%file-bytes path formats) formats #f))

(define (import-file! path)
  (unless (string? path) (assertion-violation 'activities/store:import-file! "not a string" path))
  (let ([entries (tables:entries formats)])
    (%call (lambda (db) (%import db path (%file-bytes path entries) entries #t)))))

(define (%gzip? bytes)
  (and (>= (bytevector-length bytes) 2) (= (bytevector-u8-ref bytes 0) #x1f) (= (bytevector-u8-ref bytes 1) #x8b)))

;; Chez decompresses gzip from a file's port only.
(define (%gunzipped bytes)
  (let ([temporary (%temporary "gz")])
    (dynamic-wind
      void
      (lambda ()
        (call-with-port (open-file-output-port temporary %private) (lambda (port) (put-bytevector port bytes)))
        (%read-bytes temporary))
      (lambda () (delete-file temporary)))))

(define (import-bytes! name bytes)
  "Imports BYTES, the content of the file NAME, gzipped or not, as a walked folder's file is imported: what was deleted stays deleted. Returns its outcome, whose recordings activities/store:set-given! takes."
  (unless (string? name) (assertion-violation 'activities/store:import-bytes! "not a string" name))
  (unless (bytevector? bytes) (assertion-violation 'activities/store:import-bytes! "not a bytevector" bytes))
  (let ([entries (tables:entries formats)])
    (%call
      (lambda (db)
        (%import db name
          (cond
            [(not (assoc (extension name) entries)) (unread "no format reads it")]
            [(%gzip? bytes) (%attempt (lambda () (%gunzipped bytes)))]
            [(> (bytevector-length bytes) %most-bytes) (unread "larger than 256 MB")]
            [else bytes])
          entries #f)))))

(define (%replace! db id hash format reader name bytes recordings)
  (%keep! bytes hash format)
  (let* ([place (derived-place (car (car recordings)))]
         [changed
          (%transaction db
            (lambda ()
              (let ([old (sqlite-row db "select original, place from entry where id = ?" id)])
                (and (not (sqlite-row db "select 1 from entry where original = ? and place = ?" hash place))
                     (%regrouping db (list id)
                       (lambda ()
                         (sqlite-execute db
                           "insert into original (hash, format, name, imported, rules, reader) values (?, ?, ?, ?, ?, ?)
                              on conflict (hash) do update
                              set format = excluded.format, rules = excluded.rules, reader = excluded.reader, failure = null"
                           hash format (path-last name) (* 1000 (time-second (current-time 'time-utc)))
                           rules-version (%file-format-version reader))
                         (sqlite-execute db "insert or ignore into earlier values (?, ?, ?)" id (vector-ref old 0) (vector-ref old 1))
                         (sqlite-execute db "delete from earlier where entry = ? and original = ?" id hash)
                         (sqlite-execute db "delete from activity where id = ?" id)
                         (sqlite-execute db "update entry set original = ?, place = ? where id = ?" hash place id)
                         (%write-recordings! db hash recordings #f)))))))])
    (when changed (%spawn-changed! changed))
    (%make-outcome (if changed 'added 'known) (%of-original db hash) (%entries-of-original db hash) #f)))

(define (replace-bytes! id name bytes)
  "Makes BYTES, the content of the file NAME, which holds one recording, what the recording ID was read from, as for one corrected at its source. Its id, its name and notes and what the user joined or split hold, the file it was read from before stays kept, and a deleted recording stays deleted. Returns its outcome, known when another recording already holds BYTES."
  (unless (fixnum? id) (assertion-violation 'activities/store:replace-bytes! "not a recording's id" id))
  (unless (string? name) (assertion-violation 'activities/store:replace-bytes! "not a string" name))
  (unless (bytevector? bytes) (assertion-violation 'activities/store:replace-bytes! "not a bytevector" bytes))
  (let ([entries (tables:entries formats)])
    (%call
      (lambda (db)
        (let ([row (sqlite-row db "select original, deleted from entry where id = ?" id)]
              [found (assoc (extension name) entries)]
              [hash (%hash bytes)])
          (unless row (assertion-violation 'activities/store:replace-bytes! "no recording of this id" id))
          (cond
            [(eqv? 1 (vector-ref row 1)) (%make-outcome 'deleted '() (list id) #f)]
            [(equal? (vector-ref row 0) hash) (%make-outcome 'known (%of-original db hash) (list id) #f)]
            [(not found) (unread "no format reads it")]
            [else
             (let ([recordings (%attempt (lambda () (%recordings (cdr found) bytes)))])
               (cond
                 [(outcome? recordings) recordings]
                 [(pair? (cdr recordings)) (unread "holds more than one recording")]
                 [else (%replace! db id hash (car found) (cdr found) name bytes recordings)]))]))))))

(define (deleted-recordings ids)
  "Returns those of IDS, recordings' ids, that the user deleted."
  (unless (and (list? ids) (for-all fixnum? ids))
    (assertion-violation 'activities/store:deleted-recordings "not a list of recordings' ids" ids))
  (%call
    (lambda (db)
      (let ([deleted (make-eqv-hashtable)])
        (for-each (lambda (id) (hashtable-set! deleted id #t)) (%column db "select id from entry where deleted = 1"))
        (filter (lambda (id) (hashtable-ref deleted id #f)) ids)))))

(define (recording-activity id)
  "Returns the activity that the recording ID is of, or #f when it is of none, as when the user deleted it."
  (unless (fixnum? id) (assertion-violation 'activities/store:recording-activity "not a recording's id" id))
  (%call
    (lambda (db)
      (let ([row (sqlite-row db "select workout from activity where id = ?" id)])
        (and row (%by-id db (vector-ref row 0)))))))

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
      ;; Read again, a file that was replaced would make its recording anew.
      (sqlite-rows db "select hash, format, rules, reader,
                         exists (select 1 from entry e where e.original = hash and not e.deleted)
                         from original
                         where exists (select 1 from entry e where e.original = hash)
                           or not exists (select 1 from earlier x where x.original = hash)
                         order by imported, hash"))))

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
    (let* ([mark! (lambda ()
                    (sqlite-execute db "update original set rules = ?, reader = ?, failure = ? where hash = ?"
                      rules-version (%file-format-version reader) (and (outcome? recordings) (outcome-reason recordings)) hash))])
      (cond
        [(outcome? recordings)
         (%transaction db mark!)
         recordings]
        [else
         (%spawn-changed!
           (%transaction db
             (lambda ()
               (mark!)
               (%regrouping db (%ids-of-original db hash)
                 (lambda () (%write-recordings! db hash recordings #f))))))
         (%make-outcome 'added (%of-original db hash) (%entries-of-original db hash) #f)]))))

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
