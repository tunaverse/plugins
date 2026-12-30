#!tuna
(plugin (automations runs))
(import (plugins) (sqlite))

(define-record-type (%run %make-run run?)
  (nongenerative)
  (sealed #t)
  (fields (immutable id run-id) (immutable automation run-automation) (immutable due run-due) (immutable started run-started)
          (immutable ended run-ended) (immutable status run-status) (immutable detail run-detail) (immutable data run-data)))

(define %folder (string-append (plugins:data-folder) "/automations"))

(define database-file (string-append %folder "/runs.sqlite"))

(define (%make-folder! folder)
  (unless (file-directory? folder)
    (%make-folder! (path-parent folder))
    (guard (c [(file-directory? folder) (void)])
      (mkdir folder #o700))))

;; The pair of automation and due is unique, so that no due time is run
;; twice, by this Tuna or another of its data folder.
(define %schema
  "create table if not exists run(
     id integer primary key autoincrement, automation integer not null, due integer, started integer not null,
     ended integer, status text not null, detail text, data text, pid integer not null);
   create unique index if not exists run_due on run(automation, due);
   create index if not exists run_automation on run(automation, id)")

(define %database #f)

;; A pid alone may be another program's, after a reboot say. So each Tuna
;; also holds an exclusive lock on a file named for its pid, which the
;; system drops however the process ends, and no program it starts inherits.
(define (%lock-file pid) (format "~a/tuna-~a.lock" %folder pid))

(define %lock #f)

(define (%locked db milliseconds)
  (sqlite-set-busy-timeout! db milliseconds)
  (guard (c [(sqlite-busy-error? c) #f])
    (sqlite-execute db "begin exclusive")
    #t))

;; Another Tuna that asks after this pid holds the lock for a moment, so
;; wait for it. Still busy, the lock is this process's: this module has run
;; again, and the connection from before, which its exit action keeps, has it.
(define (%hold-lock!)
  (let ([db (sqlite-open (%lock-file (get-process-id)))])
    (if (%locked db 100) (set! %lock db) (sqlite-close db))))

(define (%lock-held? pid)
  (and (file-exists? (%lock-file pid))
       (let* ([db (sqlite-open (%lock-file pid))] [free? (%locked db 0)])
         (sqlite-close db)
         (not free?))))

(define (%db)
  (or %database
      (begin
        (%make-folder! %folder)
        (let ([db (sqlite-open database-file)])
          (sqlite-set-busy-timeout! db 5000)
          (sqlite-execute db "pragma synchronous = full")
          (sqlite-execute-script db %schema)
          (%hold-lock!)
          (set! %database db)
          db))))

(define (%written datum) (and datum (format "~s" datum)))

(define (%read text) (and text (read (open-input-string text))))

(define %columns "id, automation, due, started, ended, status, detail, data")

(define (%rows where . arguments)
  (map (lambda (row)
         (%make-run (vector-ref row 0) (vector-ref row 1) (vector-ref row 2) (vector-ref row 3) (vector-ref row 4)
           (string->symbol (vector-ref row 5)) (vector-ref row 6) (%read (vector-ref row 7))))
    (apply sqlite-rows (%db) (string-append "select " %columns " from run " where) arguments)))

(define (of automation)
  (%rows "where automation = ? order by id desc" automation))

(define (run-of id)
  (let ([rows (%rows "where id = ?" id)])
    (and (pair? rows) (car rows))))

(define (last-of automation)
  (let ([rows (%rows "where automation = ? order by id desc limit 1" automation)])
    (and (pair? rows) (car rows))))

(define (largest-automation)
  "Returns the largest id of an automation that has a run, or 0."
  (if (file-exists? database-file)
      (sqlite-value (%db) "select coalesce(max(automation), 0) from run")
      0))

(define (going? automation)
  (pair? (sqlite-rows (%db) "select 1 from run where automation = ? and status in ('running', 'needs-you') limit 1" automation)))

;; Runs no live Tuna but this one holds: after a restart or a reload of this
;; plugin, nothing watches them any more. They become this Tuna's, so that
;; another beside it leaves alone the ones that go on.
(define (take-unwatched!)
  (if (file-exists? database-file)
      (filter (lambda (run)
                (let ([pid (sqlite-value (%db) "select pid from run where id = ?" (run-id run))])
                  (and (or (= pid (get-process-id)) (not (%lock-held? pid)))
                       (begin
                         (sqlite-execute (%db) "update run set pid = ? where id = ?" (get-process-id) (run-id run))
                         #t))))
        (%rows "where status in ('running', 'needs-you') order by id"))
      '()))

(define (add! automation due started status detail)
  "Records a run and returns its id, or #f when AUTOMATION already has a run for DUE."
  (let ([db (%db)])
    (sqlite-execute db
      "insert or ignore into run(automation, due, started, ended, status, detail, pid) values(?, ?, ?, ?, ?, ?, ?)"
      automation due started (and (not (eq? status 'running)) started) (symbol->string status) detail (get-process-id))
    (and (= (sqlite-changes db) 1) (sqlite-last-insert-rowid db))))

;; A run that has ended keeps how it ended.
(define (set-status! id status ended detail)
  (sqlite-execute (%db)
    "update run set status = ?, ended = ?, detail = ? where id = ? and status in ('running', 'needs-you')"
    (symbol->string status) ended detail id)
  (= (sqlite-changes (%db)) 1))

(define (set-data! id datum)
  (sqlite-execute (%db) "update run set data = ? where id = ?" (%written datum) id))

(define (keep-newest! automation n)
  (sqlite-execute (%db)
    "delete from run where automation = ?1 and status not in ('running', 'needs-you')
       and id not in (select id from run where automation = ?1 order by id desc limit ?2)"
    automation n))

(define (remove-of! automation)
  (sqlite-execute (%db) "delete from run where automation = ?" automation))

(on-exit
  (lambda ()
    (when %database (sqlite-close %database))
    (when %lock
      (sqlite-close %lock)
      (delete-file (%lock-file (get-process-id))))))
