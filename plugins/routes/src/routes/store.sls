#!tuna
(plugin (routes store))
(import (plugins) (sqlite) (only (plugins files) make-folders!))

(define %db #f)

(define (%write datum)
  (parameterize ([print-graph #t] [print-length #f] [print-level #f] [print-precision 17] [print-radix 10])
    (format "~s" datum)))

(define (%read text) (read (open-input-string text)))

(define (%folder) (string-append (plugins:data-folder) "/routes"))

;; Plans and saved places are the user's own.
(define (%open)
  (or %db
      (let ([file (string-append (%folder) "/routes.sqlite")])
        (make-folders! (%folder) #o700)
        (unless (file-exists? file)
          (close-port (open-file-output-port file
                        (file-options no-fail no-truncate perm-no-group-read perm-no-group-write
                                      perm-no-other-read perm-no-other-write))))
        (let ([db (sqlite-open file (sqlite-open-options read-write))])
          (sqlite-set-busy-timeout! db 5000)
          (sqlite-execute db "pragma journal_mode = wal")
          (sqlite-execute-script db
            "create table if not exists draft (id integer primary key check (id = 1), state text not null, undo text not null) strict;
             create table if not exists stretch (key text primary key, result text not null) strict;
             create table if not exists route (
               id integer primary key autoincrement, name text not null, sport text not null,
               distance real not null, climb real, created integer not null, changed integer not null,
               deleted integer not null default 0, state text not null, stretches text not null
             ) strict;
             create table if not exists place (name text primary key, longitude real not null, latitude real not null) strict;")
          (set! %db db)
          db))))

(define (%now) (time-second (current-time 'time-utc)))

(define (%transaction thunk)
  (let ([db (%open)])
    (sqlite-call-with-transaction db (lambda () (thunk db)) (sqlite-transaction-mode immediate))))

;;; The draft and its stretches

(define (draft)
  (let ([row (sqlite-row (%open) "select state from draft where id = 1")])
    (and row (%read (vector-ref row 0)))))

(define (draft-undo)
  (let ([row (sqlite-row (%open) "select undo from draft where id = 1")])
    (if row (%read (vector-ref row 0)) '())))

(define (write-draft! state undo)
  (sqlite-execute (%open)
    "insert into draft values (1, ?, ?) on conflict (id) do update set state = excluded.state, undo = excluded.undo"
    (%write state) (%write undo)))

(define (stretches)
  (map (lambda (row) (cons (vector-ref row 0) (%read (vector-ref row 1))))
    (sqlite-rows (%open) "select key, result from stretch")))

(define (write-stretch! key result)
  (sqlite-execute (%open) "insert into stretch values (?, ?) on conflict (key) do update set result = excluded.result"
    key (%write result)))

(define (delete-stretches! keys)
  (%transaction (lambda (db) (for-each (lambda (key) (sqlite-execute db "delete from stretch where key = ?" key)) keys))))

;;; Saved routes

(define (%summary row)
  (list (cons 'id (vector-ref row 0)) (cons 'name (vector-ref row 1)) (cons 'sport (string->symbol (vector-ref row 2)))
        (cons 'distance (vector-ref row 3)) (cons 'climb (vector-ref row 4))
        (cons 'created (vector-ref row 5)) (cons 'changed (vector-ref row 6))))

(define %columns "select id, name, sport, distance, climb, created, changed from route ")

(define (summaries deleted?)
  (map %summary (sqlite-rows (%open) (string-append %columns "where deleted = ? order by changed desc, id desc") (if deleted? 1 0))))

(define (saved-route? id)
  "Returns whether ID is a saved route's, and not a deleted one's."
  (and (sqlite-row (%open) "select 1 from route where id = ? and deleted = 0" id) #t))

(define (summary id)
  (let ([row (sqlite-row (%open) (string-append %columns "where id = ?") id)])
    (and row (%summary row))))

(define (%load id deleted?)
  (let ([row (sqlite-row (%open) "select state, stretches from route where id = ? and deleted = ?" id (if deleted? 1 0))])
    (and row (cons (%read (vector-ref row 0)) (%read (vector-ref row 1))))))

(define (load-route id)
  "Returns the state and the stretches of the saved route ID, or #f."
  (%load id #f))

(define (load-deleted-route id)
  "Returns the state and the stretches of the deleted route ID, or #f."
  (%load id #t))

(define (save-route! id name sport distance climb state kept)
  "Writes the route under ID, or as a new one when ID is #f or gone, and returns its id."
  (%transaction
    (lambda (db)
      (let ([existing (and id (sqlite-row db "select id from route where id = ? and deleted = 0" id))])
        (cond
          [existing
           (sqlite-execute db "update route set name = ?, sport = ?, distance = ?, climb = ?, changed = ?, state = ?, stretches = ? where id = ?"
             name (symbol->string sport) distance climb (%now) (%write state) (%write kept) id)
           id]
          [else
           (sqlite-execute db "insert into route (name, sport, distance, climb, created, changed, state, stretches) values (?, ?, ?, ?, ?, ?, ?, ?)"
             name (symbol->string sport) distance climb (%now) (%now) (%write state) (%write kept))
           (sqlite-last-insert-rowid db)])))))

(define (write-heights! id climb kept)
  "Writes the stretches of the saved route ID, and the climb they give it, without counting that as a change of the user's."
  (sqlite-execute (%open) "update route set climb = ?, stretches = ? where id = ?" climb (%write kept) id))

(define (rename-route! id name)
  (sqlite-execute (%open) "update route set name = ?, changed = ? where id = ?" name (%now) id))

(define (copy-route! id name)
  (%transaction
    (lambda (db)
      (sqlite-execute db "insert into route (name, sport, distance, climb, created, changed, state, stretches)
                           select ?, sport, distance, climb, ?, ?, state, stretches from route where id = ?"
        name (%now) (%now) id)
      (sqlite-last-insert-rowid db))))

(define (set-deleted! id deleted?)
  (sqlite-execute (%open) "update route set deleted = ? where id = ?" (if deleted? 1 0) id))

;;; Saved places

(define (places)
  (map (lambda (row) (cons (vector-ref row 0) (cons (vector-ref row 1) (vector-ref row 2))))
    (sqlite-rows (%open) "select name, longitude, latitude from place order by name")))

(define (save-place! name position)
  (sqlite-execute (%open)
    "insert into place values (?, ?, ?) on conflict (name) do update set longitude = excluded.longitude, latitude = excluded.latitude"
    name (car position) (cdr position)))

(define (delete-place! name)
  (sqlite-execute (%open) "delete from place where name = ?" name))
