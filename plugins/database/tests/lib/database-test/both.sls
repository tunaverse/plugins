#!tuna
(plugin (database-test both))
(import (test) (database driver) (database catalogue) (database pages) (database changes) (database reached) (database writing) (database measured) (database-test server))

(define-record-type side (fields name database schema link other file))

(define (make-side! kind name)
  (if (eq? kind 'postgres)
      (begin
        (database-test/server:start-postgres!)
        (database-test/server:psql "postgres" (string-append "create database " name))
        (make-side kind name "public" (database-test/server:open-postgres name 'rows) (database-test/server:open-postgres name 'sql) #f))
      (let ([file (string-append (getenv "HOME") "/" name ".db")])
        (database-test/server:make-sqlite! file)
        (make-side kind name "main" (database-test/server:open-sqlite file 'rows) (database-test/server:open-sqlite file 'sql) file))))

(define (postgres? s) (eq? 'postgres (side-name s)))

(define (run! s . statements) (for-each (lambda (sql) (link-run (side-other s) sql)) statements))

(define (relation s name) (read-relation (side-other s) (side-schema s) name))

;; A key or a value given as a number is what each database has for it.
(define (own s v) (if (and (postgres? s) (number? v)) (number->string v) v))

(define (seen s name . key)
  (let ([p (read-row (side-other s) (make-selection (relation s name)) (map (lambda (v) (own s v)) key))])
    (if (= 1 (page-count p)) (take-snapshot p 0) (error 'seen "there is no such row" name key))))

(define (wanted s pairs) (map (lambda (p) (cons (car p) (own s (cdr p)))) pairs))

(define (edit s row . pairs) (make-edit row (wanted s pairs)))
(define (add s name . pairs) (make-add (relation s name) (wanted s pairs)))

(define %tickets '())
(define (tickets) %tickets)

(define (shown s changes)
  (map (lambda (c)
         (let ([found (if (or (change-reached c) (eq? 'add (change-kind c))) '() (read-reached (side-other s) changes c))])
           (if (null? (reached-tallies found)) c (change-showing c found))))
    changes))

(define (%save! s changes agreed)
  (set! %tickets '())
  (save-changes (side-link s) changes (lambda (t) (set! %tickets (cons t %tickets))) agreed))

(define (save! s . changes) (%save! s (shown s changes) #f))

(define (save-agreed! s measured . changes) (%save! s changes measured))

(define (save-through! s . changes)
  (let ([answer (apply save! s changes)])
    (if (outgrown? answer)
        (apply save-agreed! s (outgrown-measured answer) changes)
        answer)))

(define (counted tallies)
  (map (lambda (t) (list (cdr (tally-table t)) (tally-action t) (tally-rows t))) tallies))

(define (rows s sql) (map vector->list (link-query (side-other s) sql)))

(define (kind answer)
  (cond
    [(saved? answer) 'saved]
    [(conflicts? answer) (map conflict-reason (conflicts-found answer))]
    [(refusal? answer) (failure-kind (refusal-failure answer))]
    [(differences? answer) (map (lambda (d) (list (difference-column d) (difference-shown d) (difference-stored d))) (differences-found answer))]
    [(locked? answer) 'locked]
    [(outgrown? answer) 'outgrown]
    [(altered? answer) (cons 'altered (map alteration-columns (altered-found answer)))]
    [(misplaced? answer) 'misplaced]
    [(unsure? answer) 'unsure]
    [else answer]))
