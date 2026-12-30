#!tuna
(plugin (git-forge drafts))
(import (git-forge failure) (sqlite) (json) (plugins))

;; What you wrote and what you read, which no forge holds. Unlike the saved
;; copies, this file is never deleted: an older one is brought up to date, a
;; damaged one is moved aside and a newer one is left alone. Only the main
;; thread uses the connection.

;; BODY is the text. ATTEMPT is what went out and is not yet known to have
;; arrived or not, an alist, or #f. NOTE is what there is to say of the last
;; send, or #f. HEAD is the commit a verdict names when none was read.
(define-record-type draft
  (sealed #t)
  (fields place number kind body attempt note head))

;; The statement at each index brings a file of that version to the next.
(define %steps
  '("create table draft (forge text not null, host text not null, owner text not null, repository text not null,
                         number integer not null, kind text not null, body text not null, attempt text, note text,
                         head text, primary key (host, owner, repository, number, kind)) strict"
    "create table read (host text not null, owner text not null, repository text not null, number integer not null,
                        head text not null, primary key (host, owner, repository, number)) strict"))

(define %database #f)

(define (%folder) (string-append (plugins:data-folder) "/git-forge"))

(define (path)
  "Returns the path of the database of drafts."
  (string-append (%folder) "/drafts.sqlite"))

(define (%fail . words) (git-forge/failure:fail 'drafts (apply string-append words)))

(define (%make-folder! folder)
  (unless (file-directory? folder)
    (%make-folder! (path-parent folder))
    (guard (c [(file-directory? folder) (void)])
      (mkdir folder #o700))))

(define (%damaged? c)
  (and (sqlite-error? c) (memv (fxlogand (sqlite-error-code c) 255) '(11 26)) #t))

(define (%close-database!)
  (when %database
    (sqlite-close %database)
    (set! %database #f)))

(define (%move-aside!)
  (%close-database!)
  (let* ([now (current-date)]
         [to (format "~a/drafts-damaged-~d-~2,'0d-~2,'0d-~2,'0d~2,'0d~2,'0d.sqlite" (%folder) (date-year now)
               (date-month now) (date-day now) (date-hour now) (date-minute now) (date-second now))])
    (rename-file (path) to)
    ;; A journal left beside the new file would be rolled back into it.
    (when (file-exists? (string-append (path) "-journal"))
      (rename-file (string-append (path) "-journal") (string-append to "-journal")))
    (report (condition (make-warning) (make-who-condition 'git-forge)
              (make-message-condition
                (string-append "The file of drafts was damaged; it is kept as " to " and a new one is used"))))))

(define (%set-up! db)
  (sqlite-call-with-transaction db
    (lambda ()
      (let ([version (sqlite-value db "pragma user_version")])
        (cond
          [(> version (length %steps)) 'newer]
          [(and (= version 0) (not (eqv? 0 (sqlite-value db "select count(*) from sqlite_schema")))) 'foreign]
          [else
           (for-each (lambda (step) (sqlite-execute db step)) (list-tail %steps version))
           (sqlite-execute db (format "pragma user_version = ~d" (length %steps)))
           'ready])))
    (sqlite-transaction-mode immediate)))

(define (%open-file)
  (%make-folder! (%folder))
  (unless (file-exists? (path))
    (close-port (open-file-output-port (path)
                  (file-options no-fail no-truncate perm-no-group-read perm-no-group-write
                    perm-no-other-read perm-no-other-write))))
  (let ([db (sqlite-open (path) (sqlite-open-options read-write))])
    (let ([state (guard (c [(not (warning-only? c)) (sqlite-close db) (raise c)])
                   (sqlite-set-busy-timeout! db 1000)
                   (%set-up! db))])
      (case state
        [(ready) db]
        [(newer)
         (sqlite-close db)
         (%fail (path) " was written by a later Tuna and is left as it is")]
        [else
         (sqlite-close db)
         (%move-aside!)
         (%open-file)]))))

(define (%open)
  (unless %database
    (set! %database
      (guard (c [(%damaged? c) (%move-aside!) (%open-file)])
        (%open-file))))
  %database)

;; Every failure is raised as one of kind drafts, so none is taken for a
;; draft that was saved or one that is not there.
(define (%with-database proc)
  (guard (c [(git-forge/failure:failure? c) (raise c)]
            [(sqlite-error? c) (%fail (path) ": " (condition-message c))]
            [(i/o-error? c) (%fail "Cannot use " (path))])
    (guard (c [(%damaged? c) (%move-aside!) (proc (%open))])
      (proc (%open)))))

(define (%key place number)
  (list (symbol->string (car place)) (cadr place) (caddr place) (cadddr place) number))

(define %columns "forge, host, owner, repository, number, kind, body, attempt, note, head")

(define (%of-row row)
  (define (column i) (vector-ref row i))
  (make-draft (list (string->symbol (column 0)) (column 1) (column 2) (column 3)) (column 4)
    (string->symbol (column 5)) (column 6)
    (and (column 7) (guard (c [(json-error? c) #f]) (string->json (column 7))))
    (column 8) (column 9)))

(define (load place number kind)
  "Returns the draft of KIND for the topic NUMBER at PLACE, or #f."
  (let ([row (%with-database
               (lambda (db)
                 (apply sqlite-row db
                   (string-append "select " %columns
                                  " from draft where host = ? and owner = ? and repository = ? and number = ? and kind = ?")
                   (append (cdr (%key place number)) (list (symbol->string kind))))))])
    (and row (%of-row row))))

(define (of place number)
  "Returns the drafts for the topic NUMBER at PLACE."
  (map %of-row
    (%with-database
      (lambda (db)
        (apply sqlite-rows db
          (string-append "select " %columns " from draft where host = ? and owner = ? and repository = ? and number = ? order by kind")
          (cdr (%key place number)))))))

(define (save! draft)
  "Keeps DRAFT in place of the one of its topic and kind."
  (%with-database
    (lambda (db)
      (apply sqlite-execute db
        (string-append "insert or replace into draft (" %columns ") values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)")
        (append (%key (draft-place draft) (draft-number draft))
          (list (symbol->string (draft-kind draft)) (draft-body draft)
                (and (draft-attempt draft) (json->string (draft-attempt draft)))
                (draft-note draft) (draft-head draft)))))))

(define (delete! place number kind)
  "Forgets the draft of KIND for the topic NUMBER at PLACE."
  (%with-database
    (lambda (db)
      (apply sqlite-execute db
        "delete from draft where host = ? and owner = ? and repository = ? and number = ? and kind = ?"
        (append (cdr (%key place number)) (list (symbol->string kind)))))))

(define (read-head place number)
  "Returns the head of the pull request NUMBER at PLACE that you last read, or #f."
  (let ([row (%with-database
               (lambda (db)
                 (apply sqlite-row db
                   "select head from read where host = ? and owner = ? and repository = ? and number = ?"
                   (cdr (%key place number)))))])
    (and row (vector-ref row 0))))

(define (set-read-head! place number head)
  "Keeps HEAD as the head of the pull request NUMBER at PLACE that you read."
  (%with-database
    (lambda (db)
      (apply sqlite-execute db
        "insert or replace into read (host, owner, repository, number, head) values (?, ?, ?, ?, ?)"
        (append (cdr (%key place number)) (list head))))))

(define (close!)
  "Closes the database; the next use opens it again."
  (%close-database!))
