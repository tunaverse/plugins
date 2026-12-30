#!tuna
(plugin (git-forge store))
(import (sqlite) (json) (plugins))

;; Copies of what a forge answered. Everything here can be fetched again, so
;; a file that is damaged or older is thrown away rather than mended. Only
;; the main thread uses the connection.
(define %version 1)

(define %database #f)

(define (%folder) (string-append (plugins:data-folder) "/git-forge"))

(define (database-path)
  "Returns the path of the database of saved copies."
  (string-append (%folder) "/copies.sqlite"))

(define (%make-folder! folder)
  (unless (file-directory? folder)
    (%make-folder! (path-parent folder))
    (guard (c [(file-directory? folder) (void)])
      (mkdir folder #o700))))

(define (%damaged? c)
  (and (sqlite-error? c) (memv (fxlogand (sqlite-error-code c) 255) '(11 26)) #t))

(define (%remove-file!)
  (when %database
    (sqlite-close %database)
    (set! %database #f))
  (for-each (lambda (path) (when (file-exists? path) (delete-file path)))
    (list (database-path) (string-append (database-path) "-journal"))))

(define (%set-up! db)
  (sqlite-call-with-transaction db
    (lambda ()
      (let ([version (sqlite-value db "pragma user_version")])
        (cond
          [(= version %version) 'ready]
          [(> version %version) 'newer]
          [(and (= version 0) (eqv? 0 (sqlite-value db "select count(*) from sqlite_schema")))
           (sqlite-execute db
             "create table saved (host text not null, request text not null, document blob not null,
                                  fetched integer not null, primary key (host, request)) strict")
           (sqlite-execute db "pragma user_version = 1")
           'ready]
          [else 'older])))
    (sqlite-transaction-mode immediate)))

;; #f for a file a later version wrote, which is left as it is.
(define (%open-file)
  (%make-folder! (%folder))
  (unless (file-exists? (database-path))
    (close-port (open-file-output-port (database-path)
                  (file-options no-fail no-truncate perm-no-group-read perm-no-group-write
                    perm-no-other-read perm-no-other-write))))
  (let ([db (sqlite-open (database-path) (sqlite-open-options read-write))])
    (let ([state (guard (c [(not (warning-only? c)) (sqlite-close db) (raise c)])
                   (sqlite-set-busy-timeout! db 1000)
                   (%set-up! db))])
      (case state
        [(ready) db]
        [(newer) (sqlite-close db) #f]
        [else (sqlite-close db) (%remove-file!) (%open-file)]))))

(define (%open)
  (unless %database
    (set! %database
      (guard (c [(%damaged? c) (%remove-file!) (%open-file)])
        (%open-file))))
  %database)

;; A copy that cannot be read or kept is no reason to fail what was asked.
(define (%with-database default proc)
  (guard (c [(%damaged? c) (%remove-file!) default]
            [(sqlite-error? c) (report c) default])
    (let ([db (%open)])
      (if db (proc db) default))))

(define (load host request)
  "Returns the document saved for REQUEST of HOST and when it was fetched, or #f and #f."
  (let ([row (%with-database #f
               (lambda (db)
                 (sqlite-row db "select document, fetched from saved where host = ? and request = ?" host request)))])
    (if row
        (guard (c [(json-error? c) (values #f #f)])
          (values (bytevector->json (vector-ref row 0)) (vector-ref row 1)))
        (values #f #f))))

(define (save! host request document)
  "Keeps DOCUMENT, a JSON value, as the answer to REQUEST of HOST, fetched now."
  (%with-database (void)
    (lambda (db)
      (sqlite-execute db "insert or replace into saved (host, request, document, fetched) values (?, ?, ?, ?)"
        host request (json->bytevector document) (time-second (current-time 'time-utc))))))

(define (rewrite! host change)
  "Keeps (CHANGE DOCUMENT) in place of each saved DOCUMENT of HOST for which it is not #f, as fetched when it was."
  (%with-database (void)
    (lambda (db)
      (for-each
        (lambda (row)
          (let ([changed (guard (c [(json-error? c) #f]) (change (bytevector->json (vector-ref row 1))))])
            (when changed
              (sqlite-execute db "update saved set document = ? where host = ? and request = ?"
                (json->bytevector changed) host (vector-ref row 0)))))
        (sqlite-rows db "select request, document from saved where host = ?" host)))))

(define (close!)
  "Closes the database; the next use opens it again."
  (when %database
    (sqlite-close %database)
    (set! %database #f)))
