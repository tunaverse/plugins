#!tuna
(plugin (calendar store))
(import (calendar event) (calendar merge) (calendar reconcile) (calendar words) (on-thread) (calendar secrets)
        (sqlite) (options) (hooks) (plugins) (only (store) lock-file! unlock! lock-mode) (ask)
        (only (datetime) time-zone local-time-zone time-zone-not-found-error? plain-date? plain-date-add span
              make-plain-date make-plain-date-time plain-date-time->zoned-date-time plain-date-year plain-date-month
              plain-date-day zoned-date-time->plain-date zoned-date-time-hour zoned-date-time-minute))

(define %self (current-owner))

(define (%zone-name? v)
  (and (string? v)
       (or (string=? v "")
           (guard (c [(time-zone-not-found-error? c) #f]) (time-zone v) #t))))

(options:define-option zone "" %zone-name?
  "The time zone times are shown in, such as \"Europe/London\"; empty for the computer's.")

(define (shown-zone)
  "Returns the time zone times are shown in."
  (if (string=? "" (zone)) (local-time-zone) (time-zone (zone))))

(define (moment date minutes)
  "Returns the moment MINUTES from the start of the plain date DATE in the zone shown, and whether the clocks skip that time, which moves it on."
  (let* ([day (plain-date-add date (span [days (div minutes 1440)]))] [minute (mod minutes 1440)]
         [at (plain-date-time->zoned-date-time
               (make-plain-date-time (plain-date-year day) (plain-date-month day) (plain-date-day day)
                 (div minute 60) (mod minute 60))
               (shown-zone))])
    (values at (not (= minute (+ (* 60 (zoned-date-time-hour at)) (zoned-date-time-minute at)))))))

(hooks:define-hook changed "Called after any change to events or calendars.")
(hooks:define-hook edited "Called after a change made here that a server is to be told of.")

(define-condition-type &refusal &error %make-refusal refusal?)

(define-condition-type &changed-since &error %make-changed-since changed-since?
  (title changed-title))

(define-record-type (%account %make-account account?)
  (sealed #t)
  (fields (immutable id account-id) (immutable kind account-kind) (immutable name account-name)
          (immutable url account-url) (immutable user account-user) (immutable home account-home)
          (immutable hosts account-hosts) (immutable addresses account-addresses)
          (immutable synced account-synced) (immutable failure account-failure) (immutable mails? account-mails?)
          (immutable two-way? account-two-way?)))

(define-record-type (%calendar %make-calendar calendar?)
  (sealed #t)
  (fields (immutable id calendar-id) (immutable account calendar-account) (immutable url calendar-url)
          (immutable name calendar-name) (immutable color calendar-color) (immutable writable? calendar-writable?)
          (immutable server-writable? calendar-server-writable?) (immutable hidden? calendar-hidden?)
          (immutable sync? calendar-sync?) (immutable token calendar-token) (immutable listed calendar-listed)
          (immutable local? calendar-local?) (immutable gone? calendar-gone?)))

(define-record-type (%resource %make-resource %resource?)
  (sealed #t)
  (fields id calendar revision data first last problem unsent? shown?))

(define-record-type (occurrence %make-occurrence occurrence?)
  (sealed #t)
  (fields (immutable title occurrence-title) (immutable start occurrence-start) (immutable end occurrence-end)
          (immutable place occurrence-place) (immutable calendar occurrence-calendar) (immutable ref occurrence-ref)
          (immutable answer occurrence-answer) (immutable repeats? occurrence-repeats?)
          (immutable expanded? occurrence-expanded?) (immutable notes occurrence-notes)
          (immutable zone occurrence-zone) (immutable state occurrence-state)))

(define (occurrence-all-day? o)
  "Returns whether the occurrence O takes whole days."
  (plain-date? (occurrence-start o)))

(define %database #f)
(define %data-version #f)
(define %accounts '())
(define %calendars '())
(define %resources (make-eqv-hashtable))

;; Parsing is 40 µs a resource, and parsed components are a tenth of a
;; megabyte a hundred, so only those in use are kept.
(define %parsed (make-eqv-hashtable))
(define %most-parsed 4000)

(define %reported (make-eqv-hashtable))

(define %most-undos 100)

;; OTHER is the undo of a second row the act wrote, a later half or an event
;; in another calendar, which undone goes after this one is back.
(define-record-type %undo
  (sealed #t)
  (fields kind id calendar name uid before after other))

;; WAITS is the number of the row this one is sent after, and HELD what it was
;; before the act that made it wait.
(define-record-type (%row %make-row %row?)
  (sealed #t)
  (fields id calendar name uid sides (mutable answer) waits held))

(define %undos '())
(define %asked #f)

(define (%folder) (string-append (plugins:data-folder) "/calendar"))
(define (database-path) "Returns the path of the calendar's database." (string-append (%folder) "/calendar.sqlite"))

(define %private
  (file-options no-fail no-truncate perm-no-group-read perm-no-group-write perm-no-other-read perm-no-other-write))

(define (%make-folder! folder)
  (unless (file-directory? folder)
    (%make-folder! (path-parent folder))
    (guard (c [(file-directory? folder) (void)])
      (mkdir folder #o700))))

(define %schema
  "create table account (
     id integer primary key autoincrement, kind text not null,
     name text not null, url text not null, user text not null, home text,
     hosts text not null,
     addresses text not null,
     mails integer not null,
     two_way integer not null default 0,
     synced integer, failure text
   ) strict;
   create table calendar (
     id integer primary key autoincrement, account integer not null references account on delete cascade,
     url text not null, name text not null, color text, own_color text,
     writable integer not null, hidden integer not null default 0,
     sync integer not null, token text not null default '', listed integer not null default 0
   ) strict;
   create table resource (
     id integer primary key autoincrement, calendar integer not null references calendar on delete cascade,
     revision integer not null, name text not null, uid text not null,
     etag text, base blob,
     data blob,
     sent blob,
     waits_for integer references resource,
     held blob,
     problem text,
     answer text, server blob,
     first integer not null, last integer not null,
     words text not null,
     unique (calendar, name)
   ) strict;
   insert into account (kind, name, url, user, hosts, addresses, mails) values ('local', 'On this computer', '', '', '', '', 0);
   insert into calendar (account, url, name, writable, sync) values (last_insert_rowid(), '', 'On this computer', 1, 0);
   pragma user_version = 1")

(define %schema-version 1)

(define %disk-full 13)
;; SQLITE_IOERR_SHMSIZE: opening a database whose log is empty writes a small
;; file beside it, and SQLite calls a full disk there an I/O error.
(define %no-room-to-open 4874)

(define (%version db) (sqlite-value db "pragma user_version"))

(define (%empty? db) (eqv? 0 (sqlite-value db "select count(*) from sqlite_schema")))

(define (%refuse-version db)
  (errorf 'calendar "~a is not a calendar database this Tuna reads (its number is ~a); it is left as it is"
    (database-path) (%version db)))

(define (%create! db) (sqlite-execute-script db %schema))

(define (%set-up! db)
  (let ([version (%version db)])
    (cond
      [(eqv? version %schema-version) (void)]
      [(eqv? version 0)
       ;; Changing to a write-ahead log takes the database alone without
       ;; waiting, so two Tunas making one database take turns. Another can
       ;; make it between any two looks at it, so it is looked at again alone.
       (let ([lock (lock-file! (string-append (%folder) "/sync.lock") (lock-mode exclusive))])
         (dynamic-wind
           void
           (lambda ()
             (when (and (eqv? (%version db) 0) (%empty? db))
               (sqlite-execute db "pragma journal_mode = wal")
               (sqlite-call-with-transaction db
                 (lambda () (when (%empty? db) (%create! db)))
                 (sqlite-transaction-mode immediate)))
             (unless (eqv? (%version db) %schema-version) (%refuse-version db)))
           (lambda () (unlock! lock))))]
      [else (%refuse-version db)])))

(define (%open-database)
  (%make-folder! (%folder))
  (chmod (%folder) #o700)
  (unless (file-exists? (database-path))
    (close-port (open-file-output-port (database-path) %private)))
  (let ([db (sqlite-open (database-path) (sqlite-open-options read-write))])
    (guard (c [(not (warning-only? c)) (sqlite-close db) (raise c)])
      (sqlite-set-busy-timeout! db 5000)
      (%set-up! db)
      (sqlite-execute db "pragma foreign_keys = on")
      (sqlite-execute db "pragma synchronous = full"))
    db))

(define (%full? c)
  (and (sqlite-error? c) (memv (sqlite-error-code c) (list %disk-full %no-room-to-open)) #t))

(define (%on-database thunk)
  (on-thread:call
    (lambda ()
      (guard (c [(sqlite-busy-error? c) (errorf 'calendar "The calendar is in use by another Tuna; try again")]
                [(%full? c) (errorf 'calendar "The calendar cannot be written: the disk is full")])
        (thunk)))))

(define (%words text) (calendar/words:split text))

(define (%read-accounts db)
  (map (lambda (row)
         (%make-account (vector-ref row 0) (string->symbol (vector-ref row 1)) (calendar/event:clean (vector-ref row 2))
           (vector-ref row 3) (vector-ref row 4) (vector-ref row 5) (%words (vector-ref row 6))
           (%words (string-downcase (vector-ref row 7))) (vector-ref row 8) (vector-ref row 9) (eqv? 1 (vector-ref row 10))
           (eqv? 1 (vector-ref row 11))))
    (sqlite-rows db "select id, kind, name, url, user, home, hosts, addresses, synced, failure, mails, two_way
                       from account order by id")))

(define color-names '("blue" "green" "orange" "pink" "violet" "teal"))

(define %hues '(211 130 28 335 275 180))

(define (%hex text at)
  (and (<= (+ at 2) (string-length text)) (string->number (substring text at (+ at 2)) 16)))

;; A server's colour is any at all, and the theme has six.
(define (theme-color value)
  "Returns the one of color-names nearest VALUE, a server's colour such as #1BADF8FF, blue for none."
  (cond
    [(not value) "blue"]
    [(member value color-names) value]
    [else
     (let ([r (and (> (string-length value) 0) (char=? (string-ref value 0) #\#) (%hex value 1))])
       (let ([g (and r (%hex value 3))] [b (and r (%hex value 5))])
         (if (not (and g b))
             "blue"
             (let* ([most (max r g b)] [least (min r g b)] [spread (- most least)])
               (if (< spread 40)
                   "blue"
                   (let* ([hue (mod (* 60 (cond [(= most r) (/ (- g b) spread)]
                                                [(= most g) (+ 2 (/ (- b r) spread))]
                                                [else (+ 4 (/ (- r g) spread))]))
                              360)]
                          [away (lambda (h) (let ([d (abs (- hue h))]) (min d (- 360 d))))])
                     (car (fold-left (lambda (best name h) (if (< (away h) (cdr best)) (cons name (away h)) best))
                            (cons "blue" 360) color-names %hues))))))))]))

;; A server calendar with no address is one the server no longer has, kept
;; while changes in it wait for an answer.
(define (%read-calendars db)
  (map (lambda (row)
         (let* ([local? (string=? "local" (vector-ref row 10))]
                [gone? (and (not local?) (string=? "" (vector-ref row 2)))]
                [server-writable? (eqv? 1 (vector-ref row 5))])
           (%make-calendar (vector-ref row 0) (vector-ref row 1) (vector-ref row 2)
             (calendar/event:clean (vector-ref row 3)) (theme-color (vector-ref row 4))
             (and server-writable? (not gone?) (or local? (eqv? 1 (vector-ref row 11)))) server-writable?
             (eqv? 1 (vector-ref row 6)) (eqv? 1 (vector-ref row 7)) (vector-ref row 8) (vector-ref row 9)
             local? gone?)))
    (sqlite-rows db "select c.id, c.account, c.url, c.name, coalesce(c.own_color, c.color), c.writable, c.hidden, c.sync,
                            c.token, c.listed, a.kind, a.two_way
                       from calendar c join account a on a.id = c.account order by c.account, c.id")))

(define %resource-columns
  "select id, calendar, revision, coalesce(data, server, base, sent), first, last, problem,
          sent is not null or data is not base,
          data is not null or coalesce(problem, '') in ('changed-there', 'refused')
     from resource ")

(define (%symbol text) (and text (string->symbol text)))

(define (%row->resource row)
  (%make-resource (vector-ref row 0) (vector-ref row 1) (vector-ref row 2) (vector-ref row 3)
    (vector-ref row 4) (vector-ref row 5) (%symbol (vector-ref row 6)) (eqv? 1 (vector-ref row 7))
    (eqv? 1 (vector-ref row 8))))

(define (%read-resource db id)
  (let ([row (sqlite-row db (string-append %resource-columns "where id = ?") id)])
    (and row (%row->resource row))))

(define (%revisions db)
  (map (lambda (row) (cons (vector-ref row 0) (vector-ref row 1)))
    (sqlite-rows db "select id, revision from resource")))

(define (%read-row db where . values)
  (let ([row (apply sqlite-row db
               (string-append "select id, calendar, name, uid, etag, base, data, sent, problem, server, answer, waits_for, held
                                 from resource where "
                 where)
               values)])
    (and row
         (%make-row (vector-ref row 0) (vector-ref row 1) (vector-ref row 2) (vector-ref row 3)
           (calendar/reconcile:make-sides (vector-ref row 4) (vector-ref row 5) (vector-ref row 6) (vector-ref row 7)
             (%symbol (vector-ref row 8)) (vector-ref row 9))
           (vector-ref row 10) (vector-ref row 11) (vector-ref row 12)))))

(define (%row-numbered db id) (%read-row db "id = ?" id))

(define (%data-version-of db) (sqlite-value db "pragma data_version"))

;; The events with a change their server does not have, found once after
;; memory changes, since the status line asks for them at every draw.
(define %pending #f)

(define (%remember! resource)
  (set! %pending #f)
  (hashtable-delete! %parsed (%resource-id resource))
  (hashtable-set! %resources (%resource-id resource) resource))

(define (%forget! id)
  (set! %pending #f)
  (hashtable-delete! %parsed id)
  (hashtable-delete! %resources id))

;; Each turn is a task of the store's own that waits for the one before, so a
;; quit ends a caller's wait but not the change, and memory never falls
;; behind the database.
(define %last-turn #f)

(define (%in-turn thunk)
  (let* ([before %last-turn]
         [left? #f]
         [task (call-as-owner %self
                 (lambda ()
                   (spawn-task
                     (lambda (restore)
                       (when before (join-task before))
                       (guard (c [(not (warning-only? c)) (when left? (report (calendar/secrets:reportable c))) (cons 'raised c)])
                         (call-with-values thunk (lambda results (cons 'returned results))))))))])
    (set! %last-turn task)
    (let-values ([(how detail)
                  (guard (c [(cancelled? c) (set! left? #t) (raise c)])
                    (join-task task))])
      (cond
        [(not (eq? how 'returned)) (errorf 'calendar "the change was ~a" how)]
        [(eq? (car (car detail)) 'raised) (raise (cdr (car detail)))]
        [else (apply values (cdr (car detail)))]))))

(define (%load!)
  (unless %database
    (let-values ([(db version accounts calendars resources)
                  (%on-database
                    (lambda ()
                      (let ([db (%open-database)])
                        (guard (c [(not (warning-only? c)) (sqlite-close db) (raise c)])
                          (values db (%data-version-of db) (%read-accounts db) (%read-calendars db)
                            (map %row->resource (sqlite-rows db %resource-columns)))))))])
      (hashtable-clear! %resources)
      (hashtable-clear! %parsed)
      (for-each %remember! resources)
      (set! %accounts accounts)
      (set! %calendars calendars)
      (set! %data-version version)
      (set! %database db))))

(define (%spawn-changed!)
  (call-as-owner %self (lambda () (spawn-task (lambda (restore) (changed))))))

(define (%catch-up!)
  (%load!)
  (let-values ([(version revisions accounts calendars)
                (%on-database
                  (lambda ()
                    (let ([version (%data-version-of %database)])
                      (if (eqv? version %data-version)
                          (values version #f #f #f)
                          (values version (%revisions %database) (%read-accounts %database)
                            (%read-calendars %database))))))])
    (when revisions
      (let* ([seen (make-eqv-hashtable)]
             [stale (filter (lambda (entry)
                              (hashtable-set! seen (car entry) #t)
                              (let ([known (hashtable-ref %resources (car entry) #f)])
                                (not (and known (eqv? (%resource-revision known) (cdr entry))))))
                      revisions)]
             [read (%on-database (lambda () (map (lambda (entry) (cons (car entry) (%read-resource %database (car entry)))) stale)))])
        (vector-for-each (lambda (id) (unless (hashtable-ref seen id #f) (%forget! id))) (hashtable-keys %resources))
        (for-each (lambda (entry) (if (cdr entry) (%remember! (cdr entry)) (%forget! (car entry)))) read)
        (set! %accounts accounts)
        (set! %calendars calendars)
        (set! %data-version version)
        (%spawn-changed!)))))

(define (ready?) "Returns whether the calendar has been read." (and %database #t))

(define (open!)
  "Loads the calendar, pausing the first time until it is read."
  (unless %database (%in-turn %load!)))

(define (refresh!)
  "Reads what another Tuna changed."
  (%in-turn %catch-up!))

;; A change that can never be made, unlike one a busy database or a full
;; disk stopped.
(define (%refuse message . irritants)
  (raise (condition (%make-refusal) (make-who-condition 'calendar) (make-format-condition)
           (make-message-condition message) (make-irritants-condition irritants))))

(define (%calendar-numbered id) (find (lambda (c) (eqv? id (calendar-id c))) %calendars))

(define %until-two-way "~a is read-only until ~a is two-way (t in M-x calendar:accounts)")

(define (read-only-text calendar)
  "Returns what is said of a change to CALENDAR, which takes none."
  (cond
    [(calendar-gone? calendar) (format "~a was deleted on the server, and takes no change" (calendar-name calendar))]
    [(not (calendar-server-writable? calendar)) (format "~a is read-only" (calendar-name calendar))]
    [else (format %until-two-way (calendar-name calendar) (account-name (account (calendar-account calendar))))]))

(define (%calendar-title db id)
  (let ([row (sqlite-row db "select name from calendar where id = ?" id)])
    (if row (calendar/event:clean (vector-ref row 0)) "That calendar")))

(define (%check-writable db calendar)
  (let ([row (sqlite-row db "select c.writable, c.url, a.kind, a.two_way, a.name
                               from calendar c join account a on a.id = c.account where c.id = ?"
               calendar)])
    (unless row (%refuse "That calendar is gone"))
    (let ([local? (string=? "local" (vector-ref row 2))])
      (unless (and (eqv? 1 (vector-ref row 0)) (or local? (not (string=? "" (vector-ref row 1)))))
        (%refuse "~a is read-only" (%calendar-title db calendar)))
      (unless (or local? (eqv? 1 (vector-ref row 3)))
        (%refuse %until-two-way (%calendar-title db calendar) (calendar/event:clean (vector-ref row 4)))))))

(define (%shown-data sides)
  (or (calendar/reconcile:sides-data sides) (calendar/reconcile:sides-server sides) (calendar/reconcile:sides-base sides)
      (calendar/reconcile:sides-sent sides)))

(define (%title data) (calendar/event:summary (calendar/event:parse data)))

;; What is derived from a row's data, which loading and searching do not
;; parse.
(define (%derived data)
  (let*-values ([(calendars) (calendar/event:parse data)]
                [(first last) (calendar/event:touched-days calendars)])
    (values (or (calendar/event:uid calendars) "") first (or last (greatest-fixnum))
      (calendar/event:search-words calendars))))

(define (%insert-row! db id calendar revision name sides)
  (let-values ([(uid first last words) (%derived (%shown-data sides))])
    (sqlite-execute db
      "insert into resource (id, calendar, revision, name, uid, etag, base, data, sent, problem, server, first, last, words)
       values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
      id calendar revision name uid (calendar/reconcile:sides-etag sides) (calendar/reconcile:sides-base sides)
      (calendar/reconcile:sides-data sides) (calendar/reconcile:sides-sent sides)
      (let ([problem (calendar/reconcile:sides-problem sides)]) (and problem (symbol->string problem)))
      (calendar/reconcile:sides-server sides) first last words)
    (or id (sqlite-last-insert-rowid db))))

(define (%update-row! db id name sides answer)
  (let-values ([(uid first last words) (%derived (%shown-data sides))])
    (sqlite-execute db
      "update resource set revision = revision + 1, name = ?, uid = ?, etag = ?, base = ?, data = ?, sent = ?, problem = ?,
              answer = ?, server = ?, first = ?, last = ?, words = ? where id = ?"
      name uid (calendar/reconcile:sides-etag sides) (calendar/reconcile:sides-base sides) (calendar/reconcile:sides-data sides)
      (calendar/reconcile:sides-sent sides)
      (let ([problem (calendar/reconcile:sides-problem sides)]) (and problem (symbol->string problem)))
      answer (calendar/reconcile:sides-server sides) first last words id)))

;; A local calendar's rows are never sent, so there is nothing to wait for.
(define (%unsent-row? db id)
  (and (sqlite-row db "select 1 from resource r join calendar c on c.id = r.calendar join account a on a.id = c.account
                        where r.id = ? and a.kind <> 'local' and (r.sent is not null or r.data is not r.base)" id)
       #t))

(define (%waiters db id)
  (map (lambda (row) (%row-numbered db (vector-ref row 0)))
    (sqlite-rows db "select id from resource where waits_for = ? order by id" id)))

;; A row kept only to be restored: the server never had it, and it is gone
;; from here.
(define (%parked? sides)
  (not (or (calendar/reconcile:sides-base sides) (calendar/reconcile:sides-data sides)
           (calendar/reconcile:sides-sent sides))))

(define (%stop-waiting! db id)
  (%touch! id)
  (sqlite-execute db "update resource set waits_for = null, held = null, revision = revision + 1 where id = ?" id))

(define (%wait-for! db id other held)
  (%touch! id)
  (sqlite-execute db "update resource set waits_for = ?, held = ?, revision = revision + 1 where id = ?" other held id))

(define (%wait-anew! db id other)
  (%touch! id)
  (sqlite-execute db "update resource set waits_for = ?, revision = revision + 1 where id = ?" other id))

;; DATA put back into a row whose delete the server answered with a change of
;; its own, the two merged, or asked about.
(define (%brought-back sides data)
  (if (eq? 'changed-there (calendar/reconcile:sides-problem sides))
      (let-values ([(merged clashes)
                    (calendar/merge:merge (calendar/reconcile:sides-base sides) data (calendar/reconcile:sides-server sides))])
        (if merged
            (calendar/reconcile:undeleted sides merged)
            (calendar/reconcile:make-sides (calendar/reconcile:sides-etag sides) (calendar/reconcile:sides-base sides) data #f
              'conflict (calendar/reconcile:sides-server sides))))
      (calendar/reconcile:changed-here sides data)))

;; The rows that wait for the row numbered ID stop, taking back what RESTORE
;; says: held, what each was before the act; a bytevector, that event, where it
;; is the same one moved, and nothing where it is a series' later half; or #f,
;; nothing, leaving them as the user now has them.
(define (%release! db id restore)
  (for-each
    (lambda (row)
      (let* ([sides (%row-sides row)]
             [data (cond
                     [(eq? restore 'held) (%row-held row)]
                     [(and restore (%row-held row)
                           (equal? (%row-uid row) (calendar/event:uid (calendar/event:parse restore))))
                      restore]
                     [else #f])])
        (cond
          [data
           (%touch! (%row-id row))
           (%update-row! db (%row-id row) (%row-name row) (%brought-back sides data) #f)
           (%stop-waiting! db (%row-id row))]
          [(%parked? sides) (%drop-row! db (%row-id row))]
          [else (%stop-waiting! db (%row-id row))])))
    (%waiters db id)))

;; The rows a transaction wrote besides those it names, which memory takes too.
(define %touched '())

(define (%touch! id) (unless (memv id %touched) (set! %touched (cons id %touched))))

(define (%with-touched ids)
  (let ([all (fold-left (lambda (all id) (if (memv id all) all (cons id all))) (reverse ids) %touched)])
    (set! %touched '())
    (reverse all)))

(define (%drop-row! db id)
  (%touch! id)
  (sqlite-execute db "delete from resource where id = ?" id))

(define (%delete-row! db id restore)
  (%release! db id restore)
  (%drop-row! db id))

(define (%same-bytes? a b) (if (and a b) (bytevector=? a b) (not (or a b))))

(define (%same-sides? a b)
  (and (equal? (calendar/reconcile:sides-etag a) (calendar/reconcile:sides-etag b))
       (%same-bytes? (calendar/reconcile:sides-base a) (calendar/reconcile:sides-base b))
       (%same-bytes? (calendar/reconcile:sides-data a) (calendar/reconcile:sides-data b))
       (%same-bytes? (calendar/reconcile:sides-sent a) (calendar/reconcile:sides-sent b))
       (eq? (calendar/reconcile:sides-problem a) (calendar/reconcile:sides-problem b))
       (%same-bytes? (calendar/reconcile:sides-server a) (calendar/reconcile:sides-server b))))

;; A refusal's words must not outlive it.
;; What waits for a row that goes with data of yours comes back: as it was,
;; for a change you gave up, else with what the row had, so that nothing you
;; did to it is lost. A row you had deleted, as by moving it on, gives back
;; nothing.
(define (%restored row)
  (let ([sides (%row-sides row)])
    (and (calendar/reconcile:sides-data sides)
         (if (eq? 'refused (calendar/reconcile:sides-problem sides))
             'held
             (calendar/reconcile:sides-data sides)))))

(define (%save! db row sides)
  (cond
    [(not sides) (%delete-row! db (%row-id row) (%restored row)) #t]
    [(%same-sides? sides (%row-sides row)) #f]
    [else
     (%update-row! db (%row-id row) (%row-name row) sides
       (and (eq? 'refused (calendar/reconcile:sides-problem sides)) (%row-answer row)))
     (%settle! db (%row-id row) sides)
     #t]))

;; What a change by you removes leaves what waited for it as it is: you
;; wanted it gone.
(define (%save-gone! db row sides)
  (cond
    [(not sides) (%delete-row! db (%row-id row) #f)]
    [else
     (%save! db row sides)
     (%release! db (%row-id row) #f)]))

;; A row that has nothing more to send stops waiting, and one it was waited
;; for by that only kept what to restore goes.
(define (%settle! db id sides)
  (unless (or (%unsent-row? db id) (calendar/reconcile:sides-problem sides))
    (let ([row (%row-numbered db id)])
      (when (and row (%row-waits row) (not (%parked? sides))) (%stop-waiting! db id))
      (for-each (lambda (waiter)
                  (cond
                    [(%parked? (%row-sides waiter)) (%drop-row! db (%row-id waiter))]
                    [(%unsent-row? db (%row-id waiter)) (set! %freed? #t)]))
        (%waiters db id)))))

;; Set where a row others wait for has been sent, so that they are sent too.
(define %freed? #f)


;; A calendar the server no longer has goes once nothing in it waits for an
;; answer.
(define (%drop-emptied! db)
  (sqlite-execute db
    "delete from calendar where url = '' and account in (select id from account where kind <> 'local')
        and not exists (select 1 from resource where resource.calendar = calendar.id)"))

;; Only in a turn, or memory could follow the database out of order.
(define (%transact! change)
  (%catch-up!)
  (let-values ([(result rows emptied?)
                (%on-database
                  (lambda ()
                    (sqlite-call-with-transaction %database
                      (lambda ()
                        (let ([gone (sqlite-value %database "select count(*) from calendar")])
                          (set! %touched '())
                          (let-values ([(ids result) (change %database)])
                            (%drop-emptied! %database)
                            (values result
                              (map (lambda (id) (cons id (%read-resource %database id))) (%with-touched ids))
                              (not (eqv? gone (sqlite-value %database "select count(*) from calendar")))))))
                      (sqlite-transaction-mode immediate))))])
    (for-each (lambda (row) (if (cdr row) (%remember! (cdr row)) (%forget! (car row)))) rows)
    (when emptied?
      (%reload-lists!)
      (%drop-removed!))
    (unless (null? rows) (%spawn-changed!))
    (when %freed?
      (set! %freed? #f)
      (%spawn-edited!))
    result))

(define (%push-undo! undo)
  (set! %undos (cons undo (if (< (length %undos) %most-undos) %undos (list-head %undos (- %most-undos 1))))))

(define (%spawn-edited!)
  (call-as-owner %self (lambda () (spawn-task (lambda (restore) (edited))))))

;; The undo is kept in the change's own turn, so an undo asked for while the
;; change is being written finds it, and a quit cannot lose it. CHANGE returns
;; the ids it wrote and the undo, or #f.
(define (%write! change)
  (%in-turn
    (lambda ()
      (let ([undo (%transact! change)])
        (when undo
          (%push-undo! undo)
          (%tell-server undo))
        undo))))

(define (%tell-server undo)
  (let ([sent? (lambda (u) (let ([c (%calendar-numbered (%undo-calendar u))]) (and c (not (calendar-local? c)))))])
    (when (or (sent? undo) (and (%undo-other undo) (sent? (%undo-other undo))))
      (%spawn-edited!))))

(define (%check-data who data)
  (unless (bytevector? data) (assertion-violation who "not iCalendar data" data)))

(define (add! calendar data)
  "Adds the event of the iCalendar DATA to the calendar numbered CALENDAR, and returns its ref."
  (%check-data 'calendar/store:add! data)
  (let ([undo (%write!
                (lambda (db)
                  (%check-writable db calendar)
                  (let* ([uid (calendar/event:uid (calendar/event:parse data))]
                         [name (string-append uid ".ics")]
                         [id (%insert-row! db #f calendar 1 name (calendar/reconcile:make-sides #f #f data #f #f #f))])
                    (values (list id) (make-%undo 'add id calendar name uid #f data #f)))))])
    (cons (%undo-id undo) "")))

(define (%changed-since data)
  (let ([title (%title data)])
    (raise (condition (%make-changed-since title) (make-who-condition 'calendar) (make-format-condition)
             (make-message-condition "~a changed since; nothing was done") (make-irritants-condition (list title))))))

(define (%editable-row db id seen)
  (let ([row (%row-numbered db id)])
    (unless row (%changed-since seen))
    (let ([sides (%row-sides row)])
      (%check-writable db (%row-calendar row))
      (when (eq? 'changed-there (calendar/reconcile:sides-problem sides))
        (%refuse "~a was changed on the server; open it and answer first" (%title (%shown-data sides))))
      (unless (calendar/reconcile:sides-data sides)
        (when (eq? 'refused (calendar/reconcile:sides-problem sides))
          (%refuse "~a was not deleted on the server; open it and answer first" (%title (%shown-data sides))))
        (%changed-since seen))
      (when (%row-waits row)
        (%refuse "Waiting to be moved; try again when it has been sent"))
      row)))

(define (%undo-of db kind row before after)
  (make-%undo kind (%row-id row) (%row-calendar row) (%row-name row) (%row-uid row) before after #f))

(define (%undo-with undo other)
  (make-%undo (%undo-kind undo) (%undo-id undo) (%undo-calendar undo) (%undo-name undo) (%undo-uid undo)
    (%undo-before undo) (%undo-after undo) other))

;; To delete, move or split an event with two versions would drop or double
;; the server's unasked.
(define (%refuse-conflict sides)
  (when (eq? 'conflict (calendar/reconcile:sides-problem sides))
    (%refuse "~a was changed here and on the server; open it and choose first" (%title (%shown-data sides)))))

;; An act on several rows changes what it saw and nothing else, or the other
;; row would not have what changed meanwhile.
(define (%unchanged-row db id seen)
  (let* ([row (%editable-row db id seen)]
         [current (calendar/reconcile:sides-data (%row-sides row))])
    (%refuse-conflict (%row-sides row))
    (unless (or (bytevector=? current seen) (calendar/merge:same? current seen)) (%changed-since seen))
    (values row current)))

(define (%local? db calendar)
  (and (sqlite-row db "select 1 from calendar c join account a on a.id = c.account where c.id = ? and a.kind = 'local'" calendar)
       #t))

(define (split! id seen before after)
  "Makes the series of the event numbered ID, which was SEEN, the iCalendar data BEFORE, and adds the data AFTER, its later instances, as a new event; BEFORE is sent once AFTER is, so that a failure leaves the instances in one of them. Returns the ref of the new event. One changed since raises a condition changed-since? answers."
  (%check-data 'calendar/store:split! seen)
  (%check-data 'calendar/store:split! before)
  (%check-data 'calendar/store:split! after)
  (let ([undo (%write!
                (lambda (db)
                  (let-values ([(row current) (%unchanged-row db id seen)])
                    (let* ([sides (%row-sides row)]
                           [calendar (%row-calendar row)]
                           [uid (calendar/event:uid (calendar/event:parse after))]
                           [name (string-append uid ".ics")]
                           [new (%insert-row! db #f calendar 1 name (calendar/reconcile:make-sides #f #f after #f #f #f))])
                      (%save! db row (calendar/reconcile:changed-here sides before))
                      (unless (%local? db calendar) (%wait-for! db id new current))
                      (values (list id new)
                        (%undo-with (%undo-of db 'change row current before)
                          (make-%undo 'add new calendar name uid #f after #f)))))))])
    (cons (%undo-id (%undo-other undo)) "")))

(define (move! id seen calendar data)
  "Moves the event numbered ID, which was SEEN, to the calendar numbered CALENDAR, as the iCalendar DATA: it is made there, and then deleted from where it was. Returns its ref there. One changed since raises a condition changed-since? answers."
  (%check-data 'calendar/store:move! seen)
  (%check-data 'calendar/store:move! data)
  (let ([undo (%write!
                (lambda (db)
                  (let-values ([(row current) (%unchanged-row db id seen)])
                    (when (eqv? calendar (%row-calendar row)) (assertion-violation 'calendar/store:move! "the calendar it is in" calendar))
                    (%check-writable db calendar)
                    (let*-values ([(sides) (%row-sides row)]
                                  [(new-id new-undo) (%arrive! db calendar (%row-name row) data)]
                                  [(local?) (%local? db calendar)]
                                  [(waiters) (map %row-id (%waiters db id))])
                      (cond
                        ;; The server never had it, so what waits for it waits
                        ;; for where it now is.
                        [(and (not (calendar/reconcile:sides-base sides)) (not (calendar/reconcile:sides-sent sides)))
                         (cond
                           [(or (pair? waiters) local?
                                (eqv? 1 (sqlite-value db "select base is not null from resource where id = ?" new-id)))
                            (for-each (lambda (w) (%wait-anew! db w new-id)) waiters)
                            (%delete-row! db id #f)]
                           [else
                            (%touch! id)
                            (sqlite-execute db "update resource set data = null, problem = null, server = null, answer = null,
                                                     revision = revision + 1 where id = ?" id)
                            (%wait-for! db id new-id current)])]
                        [else
                         (%save! db row (calendar/reconcile:deleted-here sides))
                         (unless local? (%wait-for! db id new-id current))])
                      (values (cons* new-id id waiters)
                        (%undo-with (%undo-of db 'delete row current #f) new-undo))))))])
    (cons (%undo-id (%undo-other undo)) "")))

;; The event of NAME arriving in CALENDAR: one deleted there and not yet told
;; of, as after moving back, is kept, and another of the name is refused.
(define (%arrive! db calendar name data)
  (let ([there (%read-row db "calendar = ? and name = ?" calendar name)]
        [uid (calendar/event:uid (calendar/event:parse data))])
    (cond
      [(not there)
       (let ([id (%insert-row! db #f calendar 1 name (calendar/reconcile:make-sides #f #f data #f #f #f))])
         (values id (make-%undo 'add id calendar name uid #f data #f)))]
      [(calendar/reconcile:sides-data (%row-sides there))
       (%refuse "~a is already in that calendar" (%title data))]
      [else
       (let ([id (%row-id there)])
         (when (%row-waits there) (%stop-waiting! db id))
         (%save! db there (%brought-back (%row-sides there) data))
         (values id (make-%undo 'add id calendar name uid #f data #f)))])))

(define (change! id seen wanted)
  "Puts the iCalendar data WANTED in place of the event numbered ID, which was SEEN. What changed since is merged in; a field both changed raises a condition changed-since? answers."
  (%check-data 'calendar/store:change! seen)
  (%check-data 'calendar/store:change! wanted)
  (%write!
    (lambda (db)
      (let* ([row (%editable-row db id seen)]
             [sides (%row-sides row)]
             [current (calendar/reconcile:sides-data sides)])
        (let ([result (if (bytevector=? current seen)
                          wanted
                          (let-values ([(merged clashes) (calendar/merge:merge seen wanted current)])
                            (or merged (%changed-since seen))))])
          (let ([undo (%undo-of db 'change row current result)])
            (%save! db row (calendar/reconcile:changed-here sides result))
            (values (list id) undo))))))
  (void))

(define (%delete! db row)
  (let ([sides (%row-sides row)])
    (%refuse-conflict sides)
    (let ([undo (%undo-of db 'delete row (calendar/reconcile:sides-data sides) #f)]
          [waiters (map %row-id (%waiters db (%row-id row)))])
      (%save-gone! db row (calendar/reconcile:deleted-here sides))
      (values (cons (%row-id row) waiters) undo))))

(define (remove! id seen)
  "Removes the event numbered ID, which was SEEN; one changed since raises a condition changed-since? answers."
  (%check-data 'calendar/store:remove! seen)
  (%write!
    (lambda (db)
      (let* ([row (%editable-row db id seen)]
             [current (calendar/reconcile:sides-data (%row-sides row))])
        (unless (or (bytevector=? current seen) (calendar/merge:same? current seen)) (%changed-since seen))
        (%delete! db row))))
  (void))

(define (%restore! db undo sides)
  (when (sqlite-row db "select 1 from resource where calendar = ? and name = ?" (%undo-calendar undo) (%undo-name undo))
    (%refuse "~a is already there" (%title (%undo-before undo))))
  (%insert-row! db (%undo-id undo) (%undo-calendar undo) 1 (%undo-name undo) sides))

(define (%undo-change undo force?)
  (if (%undo-other undo)
      (%undo-both undo force?)
      (%undo-row undo force?)))

;; The first row is put back, and the second is deleted after it.
(define (%undo-both undo force?)
  (let ([other (%undo-other undo)])
    (lambda (db)
      (let ([mine (%row-numbered db (%undo-id undo))])
        (when (and mine (eqv? (%row-waits mine) (%undo-id other))) (%stop-waiting! db (%undo-id undo))))
      (let*-values ([(ids done) ((%undo-row (%undo-with undo #f) force?) db)])
        ;; What waited for the second waits for the first, back by now.
        (for-each (lambda (w)
                    (unless (eqv? (%row-id w) (%undo-id undo))
                      (%wait-anew! db (%row-id w) (%undo-id undo))))
          (%waiters db (%undo-id other)))
        (let ([row (%row-numbered db (%undo-id other))])
          (cond
            [(not row) (values ids undo)]
            [else
             (let ([data (calendar/reconcile:sides-data (%row-sides row))])
               (%check-writable db (%row-calendar row))
               (cond
                 [(not data) (values ids undo)]
                 [else
                  (unless (or force? (calendar/merge:same? data (%undo-after other))) (%changed-since (%undo-after other)))
                  (%save-gone! db row (calendar/reconcile:deleted-here (%row-sides row)))
                  (let ([left (%row-numbered db (%undo-id other))])
                    (when (and left (%unsent-row? db (%row-id left)) (%unsent-row? db (%undo-id undo)))
                      (%wait-for! db (%row-id left) (%undo-id undo) data)))
                  (values (cons (%undo-id other) ids) undo)]))]))))))

(define (%undo-row undo force?)
  (let ([before (%undo-before undo)] [after (%undo-after undo)] [id (%undo-id undo)])
    (lambda (db)
      (%check-writable db (%undo-calendar undo))
      (let* ([row (%row-numbered db id)]
             [sides (and row (%row-sides row))]
             [problem (and sides (calendar/reconcile:sides-problem sides))]
             [data (and sides (calendar/reconcile:sides-data sides))]
             [done (lambda () (values (list id) undo))]
             [again (lambda () (%restore! db undo (calendar/reconcile:make-sides #f #f before #f #f #f)) (done))])
        (define (open-question)
          (errorf 'calendar "~a has a question waiting; open it and choose first" (%title (%shown-data sides))))
        (cond
          [(not before)
           (cond
             [(not data) (%refuse "~a is already gone" (%title after))]
             [else
              (when (memq problem '(conflict changed-there)) (open-question))
              (unless (or force? (calendar/merge:same? data after)) (%changed-since after))
              (%save-gone! db row (calendar/reconcile:deleted-here sides))
              (done)])]
          [(not after)
           (cond
             [(not row) (again)]
             ;; What was changed here before the delete is merged with what
             ;; the server changed since.
             [(eq? 'changed-there problem)
              (let ([base (calendar/reconcile:sides-base sides)] [there (calendar/reconcile:sides-server sides)])
                (let-values ([(merged clashes) (calendar/merge:merge base before there)])
                  (%save! db row
                    (calendar/reconcile:undeleted sides
                      (cond
                        [merged merged]
                        [force? (calendar/merge:keep-mine base before there)]
                        [else (%changed-since before)])))
                  (done)))]
             [(not data) (%save! db row (calendar/reconcile:changed-here
                                          (calendar/reconcile:make-sides (calendar/reconcile:sides-etag sides)
                                            (calendar/reconcile:sides-base sides) #f (calendar/reconcile:sides-sent sides) #f #f)
                                          before))
              (done)]
             [else (%refuse "~a is already back" (%title before))])]
          [(not data)
           (unless force? (%changed-since after))
           (cond
             [row (%save! db row (calendar/reconcile:changed-here
                                   (calendar/reconcile:make-sides (calendar/reconcile:sides-etag sides)
                                     (calendar/reconcile:sides-base sides) #f (calendar/reconcile:sides-sent sides) #f #f)
                                   before))
               (done)]
             [else (again)])]
          [else
           (when (eq? 'conflict problem) (open-question))
           (let ([result (if (bytevector=? data after)
                             before
                             (let-values ([(merged clashes) (calendar/merge:merge after before data)])
                               (cond
                                 [merged merged]
                                 [force? (calendar/merge:keep-mine after before data)]
                                 [else (%changed-since after)])))])
             (%save! db row (calendar/reconcile:changed-here sides result))
             (done))])))))

(define (%undone undo)
  (%tell-server undo)
  (values (%undo-kind undo) (%undo-id undo) (or (%undo-before undo) (%undo-after undo))))

(define (undo!)
  "Takes back the last change, and returns what it was, add, change or delete, the event's number and its data, or three #f with nothing left to undo. One changed since raises a condition changed-since? answers, and undo-anyway! then takes it back."
  (%in-turn
    (lambda ()
      (set! %asked #f)
      (if (null? %undos)
          (values #f #f #f)
          (let ([undo (car %undos)])
            ;; A refused undo would stand before the earlier ones for good; one
            ;; that failed otherwise is kept, to be tried again.
            (guard (c [(or (refusal? c) (changed-since? c))
                       (set! %undos (cdr %undos))
                       (when (changed-since? c) (set! %asked undo))
                       (raise c)])
              (%transact! (%undo-change undo #f)))
            (set! %undos (cdr %undos))
            (%undone undo))))))

(define (undo-anyway!)
  "Takes back the change undo! last said was changed since, over what changed."
  (%in-turn
    (lambda ()
      (let ([undo %asked])
        (cond
          [(not undo) (values #f #f #f)]
          [else
           (set! %asked #f)
           (%transact! (%undo-change undo #t))
           (%undone undo)])))))

(define (undo-next)
  "Returns, of the change undo! would take back, what it was, add, change or delete, the event's calendar and its data as it now is, or as it was, or three #f."
  (if (null? %undos)
      (values #f #f #f)
      (let ([undo (car %undos)])
        (values (%undo-kind undo) (%calendar-numbered (%undo-calendar undo))
          (or (data (%undo-id undo)) (%undo-before undo) (%undo-after undo))))))

;; TAKEN-BACK gives, of the row's sides, the data that taking the answer back
;; brings, or is #f for an answer that cannot be. Returns whether undo! takes
;; it back.
(define (%answer! id problem choose taken-back)
  (let ([kept?
         (%in-turn
           (lambda ()
             (let ([undo
                    (%transact!
                      (lambda (db)
                        (let ([row (%row-numbered db id)])
                          (unless (and row (eq? problem (calendar/reconcile:sides-problem (%row-sides row))))
                            (%refuse "That question is answered already"))
                          (let*-values ([(sides) (%row-sides row)]
                                        [(ids after) (choose db row sides)])
                            ;; Nothing is put back into a calendar the server
                            ;; has deleted.
                            (let ([undo (and taken-back
                                             (not (calendar-gone? (%calendar-numbered (%row-calendar row))))
                                             (let ([before (taken-back sides)]
                                                   [now (and after (calendar/reconcile:sides-data after))])
                                               (and before (not (%same-bytes? before now))
                                                    (%undo-of db (if now 'change 'delete) row before now))))])
                              (%save! db row after)
                              (values (cons id ids) undo))))))])
               (when undo (%push-undo! undo))
               (and undo #t))))])
    (%spawn-edited!)
    kept?))

(define (%side-answer! id problem answer taken-back)
  (%answer! id problem (lambda (db row sides) (values '() (answer sides))) taken-back))

;; Taking back a choice between the two makes the other one. What was here
;; before the answer lacks the server's other changes, which it would undo.
(define (keep-mine! id)
  "Takes what is here for every field of the event numbered ID that both sides changed, and returns whether undo! takes it back."
  (%side-answer! id 'conflict calendar/reconcile:keep-mine
    (lambda (sides) (calendar/reconcile:sides-data (calendar/reconcile:keep-theirs sides)))))

;; The later half split from ROW and not known to be settled, or #f.
(define (%later-half db row)
  (let ([later (and (%row-waits row) (%row-numbered db (%row-waits row)))])
    (and later (calendar/reconcile:sides-data (%row-sides later)) later)))

(define (later-half id)
  "Returns the data of the later half that keep-theirs! of the event numbered ID deletes, or #f."
  (open!)
  (%in-turn
    (lambda ()
      (%load!)
      (%on-database
        (lambda ()
          (let* ([row (%row-numbered %database id)]
                 [later (and row (%later-half %database row))])
            (and later (calendar/reconcile:sides-data (%row-sides later)))))))))

(define (keep-theirs! id)
  "Takes the server's for every field of the event numbered ID that both sides changed, and returns whether undo! takes it back. A series split here and not yet sent is made whole again, and its later half deleted."
  (if (%waits-for id)
      (%answer! id 'conflict
        (lambda (db row sides)
          (let ([later (%later-half db row)])
            (%stop-waiting! db (%row-id row))
            (when later (%save-gone! db later (calendar/reconcile:deleted-here (%row-sides later))))
            (values (if later (list (%row-id later)) '()) (calendar/reconcile:take-server sides))))
        #f)
      (%side-answer! id 'conflict calendar/reconcile:keep-theirs
        (lambda (sides) (calendar/reconcile:sides-data (calendar/reconcile:keep-mine sides))))))

(define (%waits-for id)
  (%in-turn
    (lambda ()
      (%load!)
      (%on-database
        (lambda ()
          (let ([row (%row-numbered %database id)])
            (and row (%row-waits row))))))))

(define (%insert-copy! db calendar data)
  (%check-writable db calendar)
  (let* ([uid (calendar/event:new-uid)]
         [copy (calendar/event:text (calendar/event:copy (calendar/event:parse data) uid))])
    (%insert-row! db #f calendar 1 (string-append uid ".ics") (calendar/reconcile:make-sides #f #f copy #f #f #f))))

(define (keep-both! id)
  "Makes what is here of the event numbered ID a second event, with nobody invited, and leaves the first as the server has it."
  (%answer! id 'conflict
    (lambda (db row sides)
      (let ([there (calendar/reconcile:sides-server sides)])
        (values (list (%insert-copy! db (%row-calendar row) (calendar/reconcile:sides-data sides)))
          (calendar/reconcile:make-sides (calendar/reconcile:sides-etag sides) there there #f #f #f))))
    #f))

(define (put-back! id)
  "Puts the refused event numbered ID back as the server has it, one it never had going, and returns whether undo! takes it back."
  (%side-answer! id 'refused calendar/reconcile:put-back calendar/reconcile:sides-data))

(define (send-again! id)
  "Sends the refused event numbered ID again."
  (%side-answer! id 'refused calendar/reconcile:send-again #f))

(define (keep-version! id)
  "Keeps what is here of the event numbered ID, which was deleted on the server, to be sent as a new event."
  (%answer! id 'gone-there
    (lambda (db row sides)
      (%check-writable db (%row-calendar row))
      (values '() (calendar/reconcile:keep-version sides)))
    #f))

(define (let-go! id)
  "Lets the event numbered ID, which was deleted on the server, go, and returns whether undo! takes it back."
  (%side-answer! id 'gone-there (lambda (sides) #f) calendar/reconcile:sides-data))

(define (delete-anyway! id)
  "Deletes the event numbered ID, which was changed on the server, all the same."
  (%side-answer! id 'changed-there calendar/reconcile:delete-anyway #f))

(define (keep-servers! id)
  "Brings the event numbered ID back as the server has it."
  (%side-answer! id 'changed-there calendar/reconcile:keep-servers #f))

(define (copy-to! id calendar)
  "Makes the event numbered ID, which was refused or is gone from the server, a new one of the calendar numbered CALENDAR, with nobody invited, and leaves its old calendar as the server has it."
  (let ([problem (let ([resource (hashtable-ref %resources id #f)]) (and resource (%resource-problem resource)))])
    (unless (memq problem '(refused gone-there)) (%refuse "There is nothing to copy"))
    (%answer! id problem
      (lambda (db row sides)
        (let ([data (calendar/reconcile:sides-data sides)])
          (unless data (%refuse "A delete cannot be copied"))
          (let ([copy (%insert-copy! db calendar data)])
            ;; What was to be sent after it is sent after the copy.
            (for-each (lambda (w) (%wait-anew! db (%row-id w) copy)) (%waiters db id))
            (values (list copy) (and (eq? problem 'refused) (calendar/reconcile:put-back sides))))))
      #f)))

(define-record-type (%versions %make-versions versions?)
  (sealed #t)
  (fields (immutable calendar versions-calendar) (immutable problem versions-problem) (immutable answer versions-answer)
          (immutable base versions-base) (immutable data versions-data) (immutable sent versions-sent)
          (immutable server versions-server)))

(define (waits-for id)
  "Returns the number of the event that the event numbered ID is sent after, or #f."
  (open!)
  (%waits-for id))

(define (versions id)
  "Returns what each side has of the event numbered ID, or #f."
  (open!)
  (%in-turn
    (lambda ()
      (let ([row (%on-database (lambda () (%row-numbered %database id)))])
        (and row
             (let ([sides (%row-sides row)])
               (%make-versions (%calendar-numbered (%row-calendar row)) (calendar/reconcile:sides-problem sides) (%row-answer row)
                 (calendar/reconcile:sides-base sides) (calendar/reconcile:sides-data sides)
                 (calendar/reconcile:sides-sent sides) (calendar/reconcile:sides-server sides))))))))

(define (%of-server? resource)
  (let ([calendar (%calendar-numbered (%resource-calendar resource))])
    (and calendar (not (calendar-local? calendar)))))

(define (%resources-where predicate)
  (unless %pending
    (let-values ([(ids resources) (hashtable-entries %resources)])
      (set! %pending
        (list-sort (lambda (a b) (< (%resource-id a) (%resource-id b)))
          (filter (lambda (r) (and (or (%resource-unsent? r) (%resource-problem r)) (%of-server? r)))
            (vector->list resources))))))
  (filter predicate %pending))

(define (waiting)
  "Returns how many changes wait to be sent."
  (length (%resources-where (lambda (r) (and (%resource-unsent? r) (not (%resource-problem r)))))))

(define (not-sent)
  "Returns the numbers of the events whose change is not sent until a question about it is answered."
  (map %resource-id (%resources-where (lambda (r) (and (%resource-problem r) #t)))))

(define (unsent-titles account)
  "Returns the titles of the events of the account numbered ACCOUNT whose changes the server does not have."
  (map (lambda (r) (%title (%resource-data r)))
    (%resources-where
      (lambda (r)
        (eqv? account (calendar-account (%calendar-numbered (%resource-calendar r))))))))

(define (%local-calendar)
  (find calendar-local? %calendars))

(define (local-events)
  "Returns how many events the calendar on this computer holds."
  (open!)
  (hashtable-ref (resource-counts) (calendar-id (%local-calendar)) 0))

(define (two-way-accounts)
  "Returns the accounts whose changes are sent to their server."
  (filter account-two-way? (accounts)))

(define (%local-rows db)
  (sqlite-rows db "select r.id, r.name, r.data from resource r join calendar c on c.id = r.calendar
                     join account a on a.id = c.account where a.kind = 'local' and r.data is not null order by r.id"))

;; Their undos would only say that they changed since.
(define (%forget-local-undos!)
  (let ([local (calendar-id (%local-calendar))])
    (set! %undos (remp (lambda (u) (eqv? (%undo-calendar u) local)) %undos))))

(define (%take-local-events! take)
  (%in-turn
    (lambda ()
      (%transact!
        (lambda (db)
          (values (take db (%local-rows db)) #f)))
      (%forget-local-undos!))))

(define (move-local-events! calendar)
  "Moves the events of the calendar on this computer to the calendar numbered CALENDAR, to be sent."
  (%take-local-events!
    (lambda (db rows)
      (%check-writable db calendar)
      (apply append
        (map (lambda (row)
               (let* ([id (vector-ref row 0)] [data (vector-ref row 2)]
                      [new (%insert-row! db #f calendar 1 (vector-ref row 1)
                             (calendar/reconcile:make-sides #f #f data #f #f #f))])
                 (for-each (lambda (w) (%wait-anew! db (%row-id w) new)) (%waiters db id))
                 ;; Kept until the server has the new one, so that giving that
                 ;; one up brings this one back.
                 (%touch! id)
                 (sqlite-execute db "update resource set data = null, revision = revision + 1 where id = ?" id)
                 (%wait-for! db id new data)
                 (list new id)))
          rows))))
  (%spawn-edited!))

(define (delete-local-events!)
  "Deletes the events of the calendar on this computer."
  (%take-local-events!
    (lambda (db rows)
      (for-each (lambda (row) (%delete-row! db (vector-ref row 0) #f)) rows)
      (map (lambda (row) (vector-ref row 0)) rows))))

;; What the server was never told of goes, and what waited for it comes back
;; as it was before the act.
(define (%give-up! db id)
  (let ([row (%row-numbered db id)])
    (when row
      (let* ([sides (%row-sides row)]
             [there (case (calendar/reconcile:sides-problem sides)
                      [(conflict changed-there) (calendar/reconcile:sides-server sides)]
                      [(gone-there) #f]
                      [else (calendar/reconcile:sides-base sides)])])
        (if (not there)
            (%delete-row! db id 'held)
            (begin
              (when (%row-waits row) (%stop-waiting! db id))
              (%release! db id 'held)
              (%update-row! db id (%row-name row)
                (calendar/reconcile:make-sides (calendar/reconcile:sides-etag sides) there there #f #f #f)
                #f)))))))

(define (set-two-way! id two-way?)
  "Records whether changes to the events of the account numbered ID are sent to its server. Turning that off gives up those not yet sent."
  (%in-turn
    (lambda ()
      (%transact!
        (lambda (db)
          (sqlite-execute db "update account set two_way = ? where id = ? and kind <> 'local'" (%flag two-way?) id)
          (values
            (if two-way?
                '()
                ;; Rows the server never had go first, so that what waits for
                ;; one is put back before its own turn.
                (let ([ids (map (lambda (row) (vector-ref row 0))
                             (sqlite-rows db "select r.id from resource r join calendar c on c.id = r.calendar
                                               where c.account = ? and (r.sent is not null or r.data is not r.base
                                                 or r.problem is not null or r.waits_for is not null)
                                               order by r.base is not null, r.id" id))])
                  (for-each (lambda (row) (%give-up! db row)) ids)
                  ;; A write on its way can reach the server all the same, so
                  ;; the next run lists everything.
                  (unless (null? ids)
                    (sqlite-execute db "update calendar set token = '', listed = 0 where account = ?" id))
                  ids))
            #f)))
      (%reload-lists!)))
  (%spawn-changed!))

(define (calendar-addresses calendar)
  "Returns your addresses, as the account of CALENDAR gives them."
  (%addresses calendar))

(define (accounts)
  "Returns the accounts, loading them first."
  (open!)
  %accounts)

(define (account id)
  "Returns the account numbered ID, or #f."
  (find (lambda (a) (eqv? id (account-id a))) %accounts))

(define (synced-accounts)
  "Returns the accounts that have a server."
  (remp (lambda (a) (eq? 'local (account-kind a))) (accounts)))

(define (resource-counts)
  "Returns a table of how many events each calendar holds, by its number."
  (let ([counts (make-eqv-hashtable)])
    (let-values ([(ids resources) (hashtable-entries %resources)])
      (vector-for-each (lambda (r)
                         ;; A task has no days, so its first is after its last.
                         (when (and (%resource-shown? r) (<= (%resource-first r) (%resource-last r)))
                           (hashtable-update! counts (%resource-calendar r) (lambda (n) (+ n 1)) 0)))
        resources))
    counts))

(define (%reload-lists!)
  (let-values ([(accounts calendars)
                (%on-database (lambda () (values (%read-accounts %database) (%read-calendars %database))))])
    (set! %accounts accounts)
    (set! %calendars calendars)))

(define (%write-lists! write)
  (%in-turn
    (lambda ()
      (%load!)
      (let ([result (%on-database
                      (lambda ()
                        (sqlite-call-with-transaction %database
                          (lambda () (write %database))
                          (sqlite-transaction-mode immediate))))])
        (%reload-lists!)
        result))))

(define (%join words)
  (if (null? words) "" (fold-left (lambda (text word) (string-append text " " word)) (car words) (cdr words))))

(define (%flag v) (if v 1 0))

(define-record-type (%found make-found found?)
  (sealed #t)
  (fields (immutable url found-url) (immutable name found-name) (immutable color found-color)
          (immutable writable? found-writable?) (immutable sync? found-sync?)))

(define (%insert-calendar! db account found hidden?)
  (sqlite-execute db "insert into calendar (account, url, name, color, writable, sync, hidden) values (?, ?, ?, ?, ?, ?, ?)"
    account (found-url found) (found-name found) (found-color found) (%flag (found-writable? found))
    (%flag (found-sync? found)) (%flag hidden?)))

(define (add-account! name url user home hosts addresses mails? calendars hidden keep-password!)
  "Adds a CalDAV account of NAME at URL signing in as USER, whose server MAILS? guests or not, with its CALENDARS, those whose URL is in HIDDEN turned off. KEEP-PASSWORD! is called with the account's number on the thread that writes it, and its raise adds nothing. Returns the number."
  (%write-lists!
    (lambda (db)
      (sqlite-execute db
        "insert into account (kind, name, url, user, home, hosts, addresses, mails) values ('caldav', ?, ?, ?, ?, ?, ?, ?)"
        name url user home (%join hosts) (%join addresses) (%flag mails?))
      (let ([id (sqlite-last-insert-rowid db)])
        (for-each (lambda (found) (%insert-calendar! db id found (member (found-url found) hidden))) calendars)
        (keep-password! id)
        id))))

;; A calendar the server deleted keeps only the changes it was not sent,
;; which wait for an answer.
(define (%drop-calendar! db calendar)
  (let ([rows (sqlite-rows db "select id from resource where calendar = ?" calendar)])
    (let loop ([rows rows] [notes '()])
      (if (null? rows)
          (begin
            (if (sqlite-row db "select 1 from resource where calendar = ?" calendar)
                (sqlite-execute db "update calendar set url = '', token = '' where id = ?" calendar)
                (sqlite-execute db "delete from calendar where id = ?" calendar))
            (reverse notes))
          (let ([row (%row-numbered db (vector-ref (car rows) 0))])
            (cond
              [(not row) (loop (cdr rows) notes)]
              ;; A move into it that never arrived is given up.
              [(and (pair? (%waiters db (%row-id row))) (not (calendar/reconcile:sides-base (%row-sides row))))
               (%delete-row! db (%row-id row) (%restored row))
               (loop (cdr rows) (cons (%note 'not-moved (%row-sides row)) notes))]
              [else
               (let-values ([(sides kind) (calendar/reconcile:calendar-gone (%row-sides row))])
                 (%save! db row sides)
                 (loop (cdr rows)
                   (let ([note (%note kind (or sides (%row-sides row)))])
                     (if note (cons note notes) notes))))]))))))

(define (set-calendars! id home addresses calendars mails? gone)
  "Records the HOME, your ADDRESSES and whether the server MAILS? guests of the account numbered ID, and takes CALENDARS, those the server listed: new ones are added and listed ones changed. A calendar whose URL is in GONE, which the server says it no longer has, goes with its events, except changes it was not sent, which wait for an answer; one only left out of the list stays. Returns the notes of those."
  (let ([notes
          (%write-lists!
            (lambda (db)
              (if (not (sqlite-row db "select 1 from account where id = ?" id))
                  '()
                  (begin
                    (sqlite-execute db "update account set home = ?, addresses = ?, mails = ? where id = ?"
                      home (%join addresses) (%flag mails?) id)
                    (let ([urls (map found-url calendars)]
                          [notes (apply append
                                   (map (lambda (row)
                                          (if (and (member (vector-ref row 1) gone)
                                                   (not (member (vector-ref row 1) (map found-url calendars))))
                                              (%drop-calendar! db (vector-ref row 0))
                                              '()))
                                     (sqlite-rows db "select id, url from calendar where account = ? and url <> ''" id)))])
                      (for-each
                        (lambda (found)
                          (if (sqlite-row db "select 1 from calendar where account = ? and url = ?" id (found-url found))
                              (sqlite-execute db "update calendar set name = ?, color = ?, writable = ?, sync = ? where account = ? and url = ?"
                                (found-name found) (found-color found) (%flag (found-writable? found)) (%flag (found-sync? found))
                                id (found-url found))
                              (%insert-calendar! db id found #f)))
                        calendars)
                      notes)))))])
    (%in-turn (lambda () (%reload-resources!) (%drop-removed!)))
    notes))

;; The events of a calendar that has gone go with it.
(define (%reload-resources!)
  (let ([resources (%on-database (lambda () (map %row->resource (sqlite-rows %database %resource-columns))))])
    (set! %pending #f)
    (hashtable-clear! %resources)
    (hashtable-clear! %parsed)
    (for-each %remember! resources)))

(define (%drop-removed!)
  (let-values ([(ids resources) (hashtable-entries %resources)])
    (vector-for-each (lambda (id r) (unless (%calendar-numbered (%resource-calendar r)) (%forget! id))) ids resources))
  (set! %undos (filter (lambda (u) (%calendar-numbered (%undo-calendar u))) %undos)))

(define (remove-account! id)
  "Removes the account numbered ID, its calendars and events, from this computer."
  (%write-lists!
    (lambda (db)
      ;; An event moved into it from another account, not yet taken from
      ;; where it was, stays there.
      (for-each (lambda (row) (%release! db (vector-ref row 0) 'held))
        (sqlite-rows db "select r.id from resource r join calendar c on c.id = r.calendar where c.account = ?" id))
      (sqlite-execute db "delete from account where id = ? and kind <> 'local'" id)))
  (%in-turn (lambda () (%reload-resources!) (%drop-removed!)))
  (%spawn-changed!))

(define (set-hidden! hidden)
  "Sets, for each pair of a calendar's number and a boolean in HIDDEN, whether the calendar is hidden."
  (%write-lists!
    (lambda (db)
      (for-each (lambda (pair) (sqlite-execute db "update calendar set hidden = ? where id = ?" (%flag (cdr pair)) (car pair)))
        hidden)))
  (%spawn-changed!))

(define (set-color! id color)
  "Draws the calendar numbered ID in COLOR, one of color-names."
  (unless (member color color-names) (assertion-violation 'calendar/store:set-color! "not a colour" color))
  (%write-lists! (lambda (db) (sqlite-execute db "update calendar set own_color = ? where id = ?" color id)))
  (%spawn-changed!))

(define (move-calendar! account old new)
  "Records that the calendar at the URL OLD of the account numbered ACCOUNT is now at NEW, unless one is there already."
  (%write-lists!
    (lambda (db)
      (unless (sqlite-row db "select 1 from calendar where account = ? and url = ?" account new)
        (sqlite-execute db "update calendar set url = ?, token = '' where account = ? and url = ?" new account old)))))

(define (relist! calendar)
  "Has the next run list the whole of the calendar numbered CALENDAR, for what this one could not fetch."
  (%write-lists! (lambda (db) (sqlite-execute db "update calendar set listed = 0 where id = ?" calendar))))

(define (set-synced! id seconds)
  "Records that the account numbered ID synced at SECONDS since 1970, with no failure."
  (%write-lists! (lambda (db) (sqlite-execute db "update account set synced = ?, failure = null where id = ?" seconds id))))

(define (set-failure! id text)
  "Records TEXT as why the account numbered ID does not sync, or #f."
  (%write-lists! (lambda (db) (sqlite-execute db "update account set failure = ? where id = ?" text id))))

(define (set-hosts! id hosts)
  "Records HOSTS as those the password of the account numbered ID may go to."
  (%write-lists! (lambda (db) (sqlite-execute db "update account set hosts = ? where id = ?" (%join hosts) id))))

(define (members calendar)
  "Returns a table of the name of each resource of the calendar numbered CALENDAR to its ETag."
  (%in-turn
    (lambda ()
      (%load!)
      (%on-database
        (lambda ()
          (let ([table (make-hashtable string-hash string=?)])
            (for-each (lambda (row) (hashtable-set! table (vector-ref row 0) (vector-ref row 1)))
              (sqlite-rows %database "select name, etag from resource where calendar = ?" calendar))
            table))))))

(define (in-flight-creates? calendar)
  "Returns whether a new event of the calendar numbered CALENDAR was sent and not answered, which only a listing of it all can find by another name."
  (%in-turn
    (lambda ()
      (%load!)
      (%on-database
        (lambda ()
          (and (sqlite-row %database
                 "select 1 from resource where calendar = ? and base is null and length(sent) > 0" calendar)
               #t))))))

;; Parsing is most of the work of a batch, so it is done before the turn.
(define (%prepare entry)
  (let-values ([(name etag data) (apply values entry)])
    (guard (c [(not (warning-only? c)) (cons name #f)])
      (let ([calendars (calendar/event:parse data)])
        (let-values ([(first last) (calendar/event:touched-days calendars)])
          (cons name (vector etag data (or (calendar/event:uid calendars) ""))))))))

(define (%note kind sides)
  (and kind
       (cons kind (%title (or (calendar/reconcile:sides-data sides) (calendar/reconcile:sides-base sides)
                              (%shown-data sides))))))

;; A series split here waits for its later half; a change of the server's to
;; it meanwhile meets a half that no longer holds all it did, so it is asked
;; about.
(define (%shows row etag data answered?)
  (let* ([sides (%row-sides row)] [base (calendar/reconcile:sides-base sides)])
    (cond
      [(and (%row-waits row) (calendar/reconcile:sides-data sides) base (not (calendar/merge:same? data base)))
       (values (calendar/reconcile:make-sides etag base (calendar/reconcile:sides-data sides) #f 'conflict data)
         (if (eq? 'conflict (calendar/reconcile:sides-problem sides)) #f 'conflict))]
      ;; One moved elsewhere that the server has after all is asked about, not
      ;; taken back unasked.
      [(and (%row-held row) (%parked? sides))
       (values (calendar/reconcile:make-sides etag (%row-held row) #f #f 'changed-there data) 'changed-there)]
      [else (calendar/reconcile:server-shows sides etag data answered?)])))

;; A server may keep a new event under a name of its own, where its UID tells
;; it is the one sent, or one it then refused to take twice.
(define (%adopt db calendar name uid)
  (let ([row (%read-row db "calendar = ? and uid = ? and base is null and (length(sent) > 0 or problem = 'refused')" calendar uid)])
    (and row
         (begin
           (sqlite-execute db "update resource set name = ?, revision = revision + 1 where id = ?" name (%row-id row))
           (%row-numbered db (%row-id row))))))

(define (%show! db row etag data answered?)
  (let-values ([(after kind) (%shows row etag data answered?)])
    (when (eq? kind 'not-kept)
      (%row-answer-set! row "The server said it saved it and kept nothing of the change."))
    (let ([written? (%save! db row after)])
      (values written? (%note kind (or after (%row-sides row)))))))

(define (%gone! db row)
  (let-values ([(after kind) (calendar/reconcile:server-gone (%row-sides row))])
    (let ([written? (%save! db row after)])
      (values written? (%note kind (or after (%row-sides row)))))))

;; Only what differs is written, or a listing again would redraw everything.
(define (%take! db calendar name prepared)
  (let-values ([(etag data uid) (apply values (vector->list prepared))])
    (let ([row (or (%read-row db "calendar = ? and name = ?" calendar name)
                   (%adopt db calendar name uid))])
      (if row
          (let-values ([(written? note) (%show! db row etag data #f)])
            (values (and written? (%row-id row)) note))
          (values (%insert-row! db #f calendar 1 name (calendar/reconcile:make-sides etag data data #f #f #f)) #f)))))

;; A listing tells nothing of a new event, which the server never showed; a
;; push asks for it by name.
(define (%take-gone! db calendar name)
  (let ([row (%read-row db "calendar = ? and name = ? and (base is not null or server is not null)" calendar name)])
    (if row
        (let-values ([(written? note) (%gone! db row)])
          (values (and written? (%row-id row)) note))
        (values #f #f))))

(define (take-server! calendar entries removed token listed)
  "Takes what the server showed of the calendar numbered CALENDAR: ENTRIES, lists of a member's name, ETag and iCalendar data, and REMOVED, the names of members gone. What differs is merged with what is here. TOKEN, when not #f, is where the next run goes on from, and LISTED, when not #f, the seconds of this full listing. Returns whether the calendar is still there, how many events changed, the names of the entries that are no calendar, and the notes of what became of changes made here, each a pair of merged, conflict, gone-there, changed-there, kept-differently or not-kept and the event's title; changed is not called."
  (let ([prepared (on-thread:call (lambda () (map %prepare entries)))])
    (%in-turn
      (lambda ()
        (%catch-up!)
        (let-values ([(there? resources notes)
                      (%on-database
                        (lambda ()
                          (let ([db %database])
                            (sqlite-call-with-transaction db
                              (lambda ()
                                (if (not (sqlite-row db "select 1 from calendar where id = ?" calendar))
                                    (values #f '() '())
                                    (let ([ids '()] [notes '()])
                                      (define (took id note)
                                        (when id (set! ids (cons id ids)))
                                        (when note (set! notes (cons note notes))))
                                      (set! %touched '())
                                      (for-each (lambda (p)
                                                  (when (cdr p)
                                                    (call-with-values (lambda () (%take! db calendar (car p) (cdr p))) took)))
                                        prepared)
                                      (for-each (lambda (name)
                                                  (call-with-values (lambda () (%take-gone! db calendar name)) took))
                                        removed)
                                      (when token
                                        (sqlite-execute db "update calendar set token = ? where id = ?" token calendar))
                                      (when listed
                                        (sqlite-execute db "update calendar set listed = ? where id = ?" listed calendar))
                                      (values #t (map (lambda (id) (cons id (%read-resource db id))) (%with-touched ids))
                                        (reverse notes)))))
                              (sqlite-transaction-mode immediate)))))])
          (for-each (lambda (r) (if (cdr r) (%remember! (cdr r)) (%forget! (car r)))) resources)
          (when (or token listed) (%reload-lists!))
          (values there? (length resources) (map car (remp cdr prepared)) notes))))))

(define (notify!)
  "Calls changed, after what take-server! wrote."
  (%spawn-changed!))

;; What sync sends of the events of an account, each step one transaction, so
;; that a Tuna killed at any point knows what was on its way.

(define-record-type (%out %make-outgoing outgoing?)
  (sealed #t)
  (fields (immutable id outgoing-id) (immutable calendar outgoing-calendar) (immutable name outgoing-name)
          (immutable etag outgoing-etag) (immutable base outgoing-base) (immutable data outgoing-data)
          (immutable sent outgoing-sent) (immutable problem outgoing-problem) (immutable waits? outgoing-waits?)))

(define (%outgoing db row)
  (and row
       (let ([sides (%row-sides row)])
         (%make-outgoing (%row-id row) (%calendar-numbered (%row-calendar row)) (%row-name row)
           (calendar/reconcile:sides-etag sides) (calendar/reconcile:sides-base sides) (calendar/reconcile:sides-data sides)
           (calendar/reconcile:sides-sent sides) (calendar/reconcile:sides-problem sides)
           (and (%row-waits row) (%unsent-row? db (%row-waits row)))))))

(define (outbox account)
  "Returns the numbers of the events of the account numbered ACCOUNT with something to send or an answer missing."
  (%in-turn
    (lambda ()
      (%catch-up!)
      (%on-database
        (lambda ()
          (map (lambda (row) (vector-ref row 0))
            (sqlite-rows %database
              "select r.id from resource r join calendar c on c.id = r.calendar join account a on a.id = c.account
                where c.account = ? and a.two_way and r.problem is null and (r.sent is not null or r.data is not r.base)
                order by r.id" account)))))))

(define (outgoing id)
  "Returns the event numbered ID as sync sends it, or #f."
  (%in-turn
    (lambda ()
      (%load!)
      (%on-database (lambda () (%outgoing %database (%row-numbered %database id)))))))

(define (%change-row! id change)
  (%in-turn
    (lambda ()
      (%transact!
        (lambda (db)
          (let ([row (%row-numbered db id)])
            (if (not row)
                (values '() #f)
                (let-values ([(sides result) (change db row)])
                  (values (if (%save! db row sides) (list id) '()) result)))))))))

(define (%with-sent sides sent)
  (calendar/reconcile:make-sides (calendar/reconcile:sides-etag sides) (calendar/reconcile:sides-base sides)
    (calendar/reconcile:sides-data sides) sent (calendar/reconcile:sides-problem sides) (calendar/reconcile:sides-server sides)))

(define (%two-way-row? db row)
  (eqv? 1 (sqlite-value db "select a.two_way from calendar c join account a on a.id = c.account where c.id = ?"
            (%row-calendar row))))

(define (sending! id)
  "Records that the event numbered ID is being sent, and returns its data, or #f when it has nothing to send."
  (%change-row! id
    (lambda (db row)
      (let* ([sides (%row-sides row)] [data (calendar/reconcile:sides-data sides)])
        (cond
          [(and data (%two-way-row? db row) (not (calendar/reconcile:sides-problem sides))
                (not (%same-bytes? data (calendar/reconcile:sides-base sides))))
           (values (%with-sent sides data) data)]
          [else (values sides #f)])))))

(define (deleting! id)
  "Records that the delete of the event numbered ID is being sent, and returns whether there is one to send."
  (%change-row! id
    (lambda (db row)
      (let ([sides (%row-sides row)])
        (cond
          [(and (not (calendar/reconcile:sides-data sides)) (calendar/reconcile:sides-base sides)
                (%two-way-row? db row) (not (calendar/reconcile:sides-problem sides)))
           (values (%with-sent sides calendar/reconcile:deletion) #t)]
          [else (values sides #f)])))))

(define (answered! id)
  "Records that the server answered with success the send of the event numbered ID, a new one, before what it has is asked for."
  (%change-row! id
    (lambda (db row)
      (let ([sides (%row-sides row)])
        (values (if (and (not (calendar/reconcile:sides-base sides)) (calendar/reconcile:sides-sent sides))
                    (calendar/reconcile:answered sides)
                    sides)
          #f)))))

(define (shown! id etag data answered?)
  "Takes that the server shows the event numbered ID as DATA with ETAG, ANSWERED? saying it answered the write on its way with success, and returns a note as take-server! gives, or #f."
  (%change-row! id
    (lambda (db row)
      (let-values ([(sides kind) (calendar/reconcile:server-shows (%row-sides row) etag data answered?)])
        (values sides (%note kind (or sides (%row-sides row))))))))

(define (missing! id)
  "Takes that the server does not have the event numbered ID, and returns a note as take-server! gives, or #f."
  (%change-row! id
    (lambda (db row)
      (let-values ([(sides kind) (calendar/reconcile:server-gone (%row-sides row))])
        (values sides (%note kind (or sides (%row-sides row))))))))

(define (refused! id sent words)
  "Records that the server would not take the write SENT of the event numbered ID, sending nothing of it again until asked, with the server's WORDS; a change made since is sent. Returns a note as take-server! gives, or #f."
  (%change-row! id
    (lambda (db row)
      (let* ([sides (%row-sides row)]
             [data (calendar/reconcile:sides-data sides)]
             [refused (and (if (fx= 0 (bytevector-length sent)) (not data) (%same-bytes? data sent))
                           (not (calendar/reconcile:sides-problem sides)))])
        (cond
          [refused
           (%row-answer-set! row words)
           (let ([after (calendar/reconcile:make-sides
                          (and (calendar/reconcile:sides-base sides) (calendar/reconcile:sides-etag sides))
                          (calendar/reconcile:sides-base sides) data #f 'refused #f)])
             (values after (%note 'refused after)))]
          [else (values (%with-sent sides #f) #f)])))))

(define (%shown-resource id)
  (let ([resource (hashtable-ref %resources id #f)])
    (and resource (%resource-shown? resource) resource)))

(define (calendar-of id)
  "Returns the calendar of the event numbered ID, or #f."
  (let ([resource (%shown-resource id)])
    (and resource (%calendar-numbered (%resource-calendar resource)))))

(define (data id)
  "Returns the iCalendar data of the event numbered ID, or #f."
  (let ([resource (%shown-resource id)])
    (and resource (%resource-data resource))))

(define (calendars)
  "Returns the calendars, loading them first."
  (open!)
  %calendars)

(define (default-calendar)
  "Returns the calendar new events go into, one of a server before the one on this computer."
  (open!)
  (let ([open (filter (lambda (c) (and (calendar-writable? c) (not (calendar-hidden? c)))) %calendars)])
    (cond
      [(find (lambda (c) (not (calendar-local? c))) open)]
      [(pair? open) (car open)]
      [else (errorf 'calendar "No calendar takes new events")])))

(define (%calendars-of resource)
  (let* ([id (%resource-id resource)] [kept (hashtable-ref %parsed id #f)])
    (if (and kept (eqv? (car kept) (%resource-revision resource)))
        (cdr kept)
        (let ([parsed (calendar/event:parse (%resource-data resource))])
          (when (>= (hashtable-size %parsed) %most-parsed) (hashtable-clear! %parsed))
          (hashtable-set! %parsed id (cons (%resource-revision resource) parsed))
          parsed))))

(define (%addresses calendar)
  (let ([account (account (calendar-account calendar))])
    (if account (account-addresses account) '())))

;; A zone no file knows is read by what the event carries, which is said once.
(define %unknown-zones (make-hashtable string-hash string=?))

(define (%check-zone! calendars name)
  (unless (or (not name) (calendar/event:known-zone name) (hashtable-ref %unknown-zones name #f))
    (hashtable-set! %unknown-zones name #t)
    (let ([read-as (if (calendar/event:defines-zone? calendars name)
                       "read by the offset they carry"
                       "read as this computer's time")]
          [shown (calendar/secrets:shown (calendar/event:clean name))])
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (ask:message
                (if shown
                    (format "This computer has no time zone ~a; its events are ~a" shown read-as)
                    (format "An event names a time zone this computer does not have; it is ~a" read-as))))))))))

(define (%state calendar resource)
  (cond
    [(calendar-local? calendar) #f]
    [(eq? 'refused (%resource-problem resource)) 'refused]
    [(%resource-problem resource) 'conflict]
    [(%resource-unsent? resource) 'waiting]
    [else #f]))

;; One broken event must not take the others off the screen.
(define (%resource-occurrences resource from to zone)
  (guard (c [(not (or (cancelled? c) (warning-only? c)))
             (unless (eqv? (%resource-revision resource) (hashtable-ref %reported (%resource-id resource) #f))
               (hashtable-set! %reported (%resource-id resource) (%resource-revision resource))
               (report (calendar/secrets:reportable c)))
             '()])
    (let* ([parsed (%calendars-of resource)]
           [calendar (%calendar-numbered (%resource-calendar resource))]
           [addresses (%addresses calendar)])
      (let-values ([(found expanded?) (calendar/event:occurrences parsed from to zone)])
        (map (lambda (o)
               (let ([component (calendar/event:occurrence-component o)])
                 (%check-zone! parsed (calendar/event:zone-name component))
                 (%make-occurrence (calendar/event:shown-title component)
                   (calendar/event:occurrence-start o) (calendar/event:occurrence-end o)
                   (calendar/event:place component) calendar
                   (cons (%resource-id resource) (calendar/event:occurrence-instance o))
                   (calendar/event:answer component addresses) (calendar/event:repeats? parsed o) expanded?
                   (calendar/event:notes component) (calendar/event:zone-name component) (%state calendar resource))))
          found)))))

(define (moved-ref ref date title)
  "Returns the ref of the event of the number of REF and of TITLE that starts on the plain date DATE, which a change may have given another instance, or REF when none does."
  (let ([found (find (lambda (o) (and (= (car ref) (car (occurrence-ref o))) (equal? date (start-date o)) (string=? title (occurrence-title o))))
                 (events date (plain-date-add date (span [days 1]))))])
    (if found (occurrence-ref found) ref)))

(define (start-date o)
  "Returns the date, in the shown zone, on which the occurrence O starts."
  (let ([start (occurrence-start o)])
    (if (plain-date? start) start (zoned-date-time->plain-date start))))

(define (start-minute o)
  "Returns the minute of the day at which O starts, 0 for one that takes whole days."
  (let ([start (occurrence-start o)])
    (if (plain-date? start) 0 (+ (* 60 (zoned-date-time-hour start)) (zoned-date-time-minute start)))))

(define (%order-key o)
  (values (calendar/event:day-number (start-date o)) (if (occurrence-all-day? o) 0 1) (start-minute o)))

(define (before? a b)
  "Returns whether the occurrence A comes before B: by day, whole days first, then by time, title and number."
  (let-values ([(day-a timed-a minute-a) (%order-key a)]
               [(day-b timed-b minute-b) (%order-key b)])
    (cond
      [(not (= day-a day-b)) (< day-a day-b)]
      [(not (= timed-a timed-b)) (< timed-a timed-b)]
      [(not (= minute-a minute-b)) (< minute-a minute-b)]
      [(not (string=? (occurrence-title a) (occurrence-title b))) (string<? (occurrence-title a) (occurrence-title b))]
      [else (let ([x (occurrence-ref a)] [y (occurrence-ref b)])
              (or (< (car x) (car y)) (and (= (car x) (car y)) (string<? (cdr x) (cdr y)))))])))

(define (%shown-resources from to)
  (let ([first (calendar/event:day-number from)] [beyond (calendar/event:day-number to)]
        [shown (make-eqv-hashtable)])
    (for-each (lambda (c) (unless (calendar-hidden? c) (hashtable-set! shown (calendar-id c) #t))) %calendars)
    (filter (lambda (r)
              (and (%resource-shown? r) (< (%resource-first r) beyond) (>= (%resource-last r) first)
                   (hashtable-ref shown (%resource-calendar r) #f)))
      (vector->list (let-values ([(ids resources) (hashtable-entries %resources)]) resources)))))

(define (events from to)
  "Returns the occurrences of the calendars shown that touch the days from FROM up to TO, plain dates, in order."
  (unless (and (plain-date? from) (plain-date? to)) (assertion-violation 'calendar/store:events "not two plain dates" from to))
  (open!)
  (let ([zone (shown-zone)])
    (list-sort before?
      (fold-left (lambda (found resource) (append (%resource-occurrences resource from to zone) found))
        '() (%shown-resources from to)))))

(define %first-day (calendar/event:day-number (make-plain-date 1 1 1)))
(define %last-day (calendar/event:day-number (make-plain-date 9998 12 31)))

;; A series without end, or a resource whose days could not be worked out,
;; has a first or last day no date can name.
(define (%day->date day)
  (plain-date-add (make-plain-date 1970 1 1) (span [days (max %first-day (min day %last-day))])))

(define (find-occurrence ref date)
  "Returns the occurrence that REF names, near the plain date DATE, or #f when it is gone."
  (open!)
  (let ([resource (%shown-resource (car ref))])
    (and resource
         (let*-values ([(zone) (shown-zone)]
                       [(from to) (if (string=? "" (cdr ref))
                                      (values (%day->date (%resource-first resource))
                                        (%day->date (+ 1 (%resource-last resource))))
                                      (values (plain-date-add date (span [days -2])) (plain-date-add date (span [days 3]))))])
           (find (lambda (o) (equal? (occurrence-ref o) ref)) (%resource-occurrences resource from to zone))))))
