#!tuna
(plugin (activities-garmin ledger))
(import (activities-garmin key) (activities-garmin listing) (plugins) (sqlite))

;; What is known of each activity Garmin lists, and how the syncing stands.
;; Two running Tunas share it.

(define (%database) (string-append (plugins:data-folder) "/activities-garmin/activities-garmin.sqlite"))

(define %setup-mutex (make-mutex))
(define %ready #f)

(define %tables
  "create table if not exists workout (
     id integer primary key, start integer not null, local text not null, name text not null, sport text not null,
     said text not null, told text, summary text not null, kept text,
     state text not null default 'wanted', recordings text, attempts integer not null default 0,
     reason text, at integer, gone integer not null default 0, seen integer not null default 0
   ) strict;
   create index if not exists workout_wanted on workout (state, attempts, start);
   create table if not exists meta (name text primary key, value text not null) strict, without rowid;")

(define (%open)
  (let ([db (sqlite-open (%database) (sqlite-open-options read-write))])
    (sqlite-set-busy-timeout! db 10000)
    db))

(define (%set-up!)
  (with-mutex %setup-mutex
    (unless (equal? %ready (%database))
      (%make!)
      (set! %ready (%database)))))

(define (%make!)
  (activities-garmin/key:make-folder!)
  (unless (file-exists? (%database))
    (close-port (open-file-output-port (%database)
                  (file-options no-fail no-truncate perm-no-group-read perm-no-group-write
                                perm-no-other-read perm-no-other-write))))
  (let ([db (%open)])
    (dynamic-wind
      void
      (lambda ()
        (sqlite-execute db "pragma journal_mode = wal")
        (sqlite-execute-script db %tables))
      (lambda () (sqlite-close db)))))

(define (call proc)
  "Calls PROC with a connection on the calling thread, in one transaction, and returns its values."
  (%set-up!)
  (let ([db (%open)])
    (dynamic-wind
      void
      (lambda ()
        (let ([results '()])
          (sqlite-call-with-transaction db
            (lambda () (call-with-values (lambda () (proc db)) (lambda returned (set! results returned))))
            (sqlite-transaction-mode immediate))
          (apply values results)))
      (lambda () (sqlite-close db)))))

(define (exists?)
  "Returns whether anything was ever kept, without making the database."
  (file-exists? (%database)))

(define (meta db name)
  "Returns the value kept under the string NAME, or #f."
  (let ([row (sqlite-row db "select value from meta where name = ?" name)])
    (and row (vector-ref row 0))))

(define (meta-number db name)
  (let ([v (meta db name)])
    (and v (string->number v))))

(define (set-meta! db name value)
  "Keeps VALUE, a string, a number or #f to keep none, under NAME."
  (if value
      (sqlite-execute db "insert or replace into meta values (?, ?)" name (if (number? value) (number->string value) value))
      (sqlite-execute db "delete from meta where name = ?" name)))

(define (note-listed! db workouts stamp)
  "Keeps what Garmin lists of WORKOUTS, values of activities-garmin/listing:read-workout, seen by the listing STAMP, a number."
  (for-each
    (lambda (w)
      (sqlite-execute db
        "insert into workout (id, start, local, name, sport, said, summary, seen) values (?, ?, ?, ?, ?, ?, ?, ?)
           on conflict (id) do update
           set start = excluded.start, local = excluded.local, name = excluded.name, sport = excluded.sport,
               said = excluded.said, summary = excluded.summary, seen = excluded.seen, gone = 0"
        (activities-garmin/listing:workout-id w) (activities-garmin/listing:workout-start w)
        (activities-garmin/listing:workout-local w) (activities-garmin/listing:workout-name w)
        (symbol->string (activities-garmin/listing:workout-sport w)) (activities-garmin/listing:workout-said w)
        (activities-garmin/listing:workout-summary w) stamp))
    workouts))

(define (finish-full! db stamp)
  "Marks what the whole listing STAMP did not see as gone from Garmin."
  (sqlite-execute db "delete from workout where seen <> ? and state = 'wanted'" stamp)
  (sqlite-execute db "update workout set gone = 1 where seen <> ?" stamp))

(define (%datum text) (and text (read (open-input-string text))))

(define (%written datum) (format "~s" datum))

;; Those that failed on a server's fault go behind the others.
(define (next-wanted db)
  "Returns the id, the start and the summary of the activity to fetch next, in a list, or #f."
  (let ([row (sqlite-row db "select id, start, summary from workout where state = 'wanted' and gone = 0
                               order by attempts, start desc, id desc limit 1")])
    (and row (vector->list row))))

(define (held! db id recordings summary-kept)
  "Keeps that activities stored the activity ID as the recordings RECORDINGS, a list of ids, from its summary SUMMARY-KEPT, or from a file when that is #f."
  (sqlite-execute db
    "update workout set state = 'held', recordings = ?, kept = ?, told = null, reason = null, attempts = 0, at = ? where id = ?"
    (%written recordings) summary-kept (%now) id))

(define (told! db id said)
  (sqlite-execute db "update workout set told = ? where id = ?" said id))

(define (kept! db id summary)
  (sqlite-execute db "update workout set kept = ? where id = ?" summary id))

(define (failed! db id reason)
  "Keeps that the activity ID could not be fetched, for REASON."
  (sqlite-execute db "update workout set state = 'failed', reason = ?, at = ? where id = ?" reason (%now) id))

(define %most-attempts 5)

(define (faulted! db id reason)
  "Counts a fault of the server's or of this computer's on the activity ID, which fails after five."
  (sqlite-execute db "update workout set attempts = attempts + 1, reason = ? where id = ?" reason id)
  (when (>= (vector-ref (sqlite-row db "select attempts from workout where id = ?" id) 0) %most-attempts)
    (failed! db id reason)))

(define (retry! db id)
  "Has the failed activity ID, or all failed ones when ID is #f, fetched again."
  (if id
      (sqlite-execute db "update workout set state = 'wanted', attempts = 0 where state = 'failed' and id = ?" id)
      (sqlite-execute db "update workout set state = 'wanted', attempts = 0 where state = 'failed'")))

(define (%now) (time-second (current-time 'time-utc)))

(define (changed db)
  "Returns, for each held activity of which activities has not been told all, its id, its recordings, what Garmin says of it, what was told, its summary and the summary kept."
  (map (lambda (row)
         (list (vector-ref row 0) (%datum (vector-ref row 1)) (vector-ref row 2) (vector-ref row 3) (vector-ref row 4)
           (vector-ref row 5)))
    (sqlite-rows db "select id, recordings, said, told, summary, kept from workout
                       where state = 'held' and (told is not said or (kept is not null and kept <> summary))
                       order by start desc")))

(define (held db)
  "Returns, for each activity held, a pair of its id and the ids of its recordings, those gone from Garmin left out."
  (map (lambda (row) (cons (vector-ref row 0) (%datum (vector-ref row 1))))
    (sqlite-rows db "select id, recordings from workout where state = 'held' and gone = 0")))

(define (count db state)
  "Returns how many activities Garmin lists in STATE, or in any when it is #f."
  (vector-ref
    (if state
        (sqlite-row db "select count(*) from workout where gone = 0 and state = ?" state)
        (sqlite-row db "select count(*) from workout where gone = 0"))
    0))

(define (%row->entry row)
  `((id . ,(vector-ref row 0)) (local . ,(vector-ref row 1)) (name . ,(vector-ref row 2))
    (sport . ,(string->symbol (vector-ref row 3))) (reason . ,(vector-ref row 4))
    (recordings . ,(or (%datum (vector-ref row 5)) '()))))

(define %entry-columns "select id, local, name, sport, reason, recordings from workout ")

(define (arrived db n)
  "Returns the N activities held that arrived last, each an association list."
  (map %row->entry
    (sqlite-rows db (string-append %entry-columns "where state = 'held' order by at desc, start desc limit ?") n)))

(define (failures db)
  "Returns the activities that failed, each an association list."
  (map %row->entry
    (sqlite-rows db (string-append %entry-columns "where state = 'failed' and gone = 0 order by start desc"))))

(define (entry db id)
  "Returns the activity ID as an association list, or #f."
  (let ([row (sqlite-row db (string-append %entry-columns "where id = ?") id)])
    (and row (%row->entry row))))
