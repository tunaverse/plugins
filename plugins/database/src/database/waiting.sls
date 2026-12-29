#!tuna
(plugin (database waiting))
(import (hooks) (database catalogue) (database changes))

(hooks:define-hook changed
  "Called with a subject after the changes that wait for it, or what is said of one of them, changed.")

;; A subject is a pair of a connection's name and a database's name or #f,
;; which outlives each connection made to it. under is the edit that a
;; deletion covers, which comes back if the row is kept after all.
(define-record-type %entry (sealed #t) (fields change under))

(define-record-type %waiting
  (sealed #t)
  (fields (mutable entries) (mutable past) notes (mutable version) (mutable by-row)))

(define %subjects (make-hashtable equal-hash equal?))

;; How many subjects have changes. Asked for every cell drawn, so that
;; reading costs nothing while none wait.
(define %busy 0)

(define (nothing-waits?) (fx= 0 %busy))

(define (%of subject) (hashtable-ref %subjects subject #f))

(define (%of! subject)
  (or (%of subject)
      (let ([w (make-%waiting '() '() (make-eq-hashtable) 0 #f)])
        (hashtable-set! %subjects subject w)
        w)))

(define (%entries subject) (let ([w (%of subject)]) (if w (%waiting-entries w) '())))

(define (changes subject) (map %entry-change (%entries subject)))

(define (version subject) (let ([w (%of subject)]) (if w (%waiting-version w) 0)))

(define (subjects) (filter (lambda (s) (pair? (%entries s))) (vector->list (hashtable-keys %subjects))))

(define (change-count) (fold-left (lambda (n s) (fx+ n (length (%entries s)))) 0 (subjects)))

(hooks:define-hook open-texts
  "Each entry returns how many editors hold text that is not a change yet.")

;; What a restart would lose, which a deploy asks before it restarts Tuna.
(define (total)
  (fold-left (lambda (n count) (fx+ n (count))) (change-count) (hooks:entries open-texts)))

(define (table-of change)
  (let ([r (change-relation change)]) (cons (relation-schema r) (relation-name r))))

(define (table-changes subject schema name)
  (filter (lambda (c) (equal? (table-of c) (cons schema name))) (changes subject)))

(define (change-of subject id) (find (lambda (c) (eq? id (change-id c))) (changes subject)))

(define (row-change subject schema name key)
  (let ([w (%of subject)])
    (and w (pair? (%waiting-entries w))
         (let ([index (or (%waiting-by-row w)
                          (let ([index (make-hashtable equal-hash equal?)])
                            (for-each
                              (lambda (c) (when (change-key c) (hashtable-set! index (cons (table-of c) (change-key c)) c)))
                              (changes subject))
                            (%waiting-by-row-set! w index)
                            index))])
           (hashtable-ref index (cons (cons schema name) key) #f)))))

(define (new-rows subject schema name)
  (reverse (filter (lambda (c) (eq? 'add (change-kind c))) (table-changes subject schema name))))

(define (note subject id kind)
  (let* ([w (%of subject)] [had (if w (eq-hashtable-ref (%waiting-notes w) id '()) '())])
    (cond [(assq kind had) => cdr] [else #f])))

(define %answers '(conflict refusal differences altered locked alone))

(define (problem? subject id)
  (exists (lambda (kind) (note subject id kind)) %answers))

(define (%of-values notes) (remp (lambda (n) (memq (car n) %answers)) notes))

;; What a save answered was about the change as it was.
(define (%forget-said! w id columns)
  (let ([left (filter values
                (map (lambda (n)
                       (let ([rest (remp (lambda (of) (member (car of) columns)) (cdr n))])
                         (and (pair? rest) (cons (car n) rest))))
                  (%of-values (eq-hashtable-ref (%waiting-notes w) id '()))))])
    (if (null? left) (eq-hashtable-delete! (%waiting-notes w) id) (eq-hashtable-set! (%waiting-notes w) id left))))

(define (%touch! w subject)
  (set! %busy (length (subjects)))
  (%waiting-version-set! w (fx+ (%waiting-version w) 1))
  (%waiting-by-row-set! w #f)
  (changed subject))

(define (set-note! subject id kind value)
  (let ([w (%of! subject)])
    (let* ([had (remp (lambda (n) (eq? kind (car n))) (eq-hashtable-ref (%waiting-notes w) id '()))]
           [now (if value (cons (cons kind value) had) had)])
      (if (null? now) (eq-hashtable-delete! (%waiting-notes w) id) (eq-hashtable-set! (%waiting-notes w) id now))
      (%touch! w subject))))

(define (%forget-answers! w)
  (let-values ([(ids notes) (hashtable-entries (%waiting-notes w))])
    (vector-for-each (lambda (id had) (eq-hashtable-set! (%waiting-notes w) id (%of-values had))) ids notes)))

(define (clear-problems! subject)
  (let ([w (%of subject)])
    (when w
      (%forget-answers! w)
      (%touch! w subject))))

(define (%act! subject entries)
  (let ([w (%of! subject)])
    (%waiting-past-set! w (cons (cons (%waiting-entries w) (hashtable-copy (%waiting-notes w) #t)) (%waiting-past w)))
    (%waiting-entries-set! w entries)
    (%touch! w subject)))

(define (undo! subject)
  (let ([w (%of subject)])
    (and w (pair? (%waiting-past w))
         (let ([then (car (%waiting-past w))])
           (%waiting-entries-set! w (car then))
           (%waiting-past-set! w (cdr (%waiting-past w)))
           (hashtable-clear! (%waiting-notes w))
           (let-values ([(ids notes) (hashtable-entries (cdr then))])
             (vector-for-each (lambda (id had) (eq-hashtable-set! (%waiting-notes w) id had)) ids notes))
           (%forget-answers! w)
           (%touch! w subject)
           #t))))

(define (%replace entries id new)
  (map (lambda (e) (if (eq? id (change-id (%entry-change e))) new e)) entries))

(define (%without entries id) (remp (lambda (e) (eq? id (change-id (%entry-change e)))) entries))

(define (%entry-of subject id)
  (find (lambda (e) (eq? id (change-id (%entry-change e)))) (%entries subject)))

(define (same-value? a b)
  (if (and (given? a) (given? b))
      (and (eq? (given-change a) (given-change b)) (string=? (given-column a) (given-column b)))
      (equal? a b)))

;; A change that takes a new row's value has to run after that row is
;; added.
(define (%after-givens entries id)
  (let* ([at (%place entries id)]
         [wanted (change-wanted (%entry-change (list-ref entries at)))]
         [last (fold-left
                 (lambda (n w) (if (given? (cdr w)) (fxmax n (%place entries (given-change (cdr w)))) n))
                 -1 wanted)])
    (if (fx<= last at)
        entries
        (let ([others (%without entries id)])
          (append (list-head others last) (list (list-ref entries at)) (list-tail others last))))))

(define (%place entries id)
  (let loop ([entries entries] [n 0])
    (cond [(null? entries) n] [(eq? id (change-id (%entry-change (car entries)))) n] [else (loop (cdr entries) (fx+ n 1))])))

(define (%put-value wanted column value)
  (if (assoc column wanted)
      (map (lambda (w) (if (string=? column (car w)) (cons column value) w)) wanted)
      (append wanted (list (cons column value)))))

;; NULL given to a column that was needed is meant, though it is what stands
;; there.
(define (set-value! subject row column value)
  (let* ([c (if (snapshot? row)
                (row-change subject (relation-schema (snapshot-relation row)) (relation-name (snapshot-relation row)) (snapshot-key row))
                (change-of subject row))]
         [needed? (and c (assoc column (or (note subject (change-id c) 'needed) '())) #t)])
    (or (%set-value! subject row column value)
        (and needed? (begin (%forget-said! (%of! subject) (change-id c) (list column)) (%touch! (%of! subject) subject) #t)))))

(define (%set-value! subject row column value)
  (if (snapshot? row)
      (let* ([relation (snapshot-relation row)] [index (relation-column-index relation column)]
             [c (row-change subject (relation-schema relation) (relation-name relation) (snapshot-key row))]
             [had (if c (change-wanted c) '())]
             [seen (if c (change-seen c) row)]
             [was? (and (not (snapshot-cut seen index)) (same-value? value (snapshot-value seen index)))]
             [wanted (if was? (remp (lambda (w) (string=? column (car w))) had) (%put-value had column value))])
        (cond
          [(and (= (length wanted) (length had)) (for-all (lambda (a b) (and (string=? (car a) (car b)) (same-value? (cdr a) (cdr b)))) wanted had)) #f]
          [(null? wanted) (%act! subject (%without (%entries subject) (change-id c))) #t]
          [else
           (let* ([new (if c (change-with-wanted c wanted) (make-edit row wanted))]
                  [entries (if c (%replace (%entries subject) (change-id c) (make-%entry new #f)) (append (%entries subject) (list (make-%entry new #f))))])
             (%act! subject (%after-givens entries (change-id new)))
             (%forget-said! (%of! subject) (change-id new) (list column))
             #t)]))
      (let* ([c (change-of subject row)] [had (change-wanted c)]
             [wanted (if (eq? value 'default) (remp (lambda (w) (string=? column (car w))) had) (%put-value had column value))])
        (cond
          [(and (= (length wanted) (length had)) (for-all (lambda (a b) (and (string=? (car a) (car b)) (same-value? (cdr a) (cdr b)))) wanted had)) #f]
          [else
           (let ([new (change-with-wanted c wanted)])
             (%act! subject (%after-givens (%replace (%entries subject) row (make-%entry new #f)) row))
             (%forget-said! (%of! subject) row (list column))
             #t)]))))

(define (add! subject relation wanted)
  (let ([c (make-add relation wanted)])
    (%act! subject (append (%entries subject) (list (make-%entry c #f))))
    (change-id c)))

(define (delete! subject rows)
  (let loop ([rows rows] [entries (%entries subject)])
    (cond
      [(null? rows) (%act! subject entries)]
      [(snapshot? (car rows))
       (let* ([row (car rows)] [relation (snapshot-relation row)]
              [c (row-change subject (relation-schema relation) (relation-name relation) (snapshot-key row))])
         (loop (cdr rows)
           (cond
             [(not c) (append entries (list (make-%entry (make-delete row) #f)))]
             [(eq? 'delete (change-kind c)) entries]
             [else (%replace entries (change-id c) (make-%entry (make-delete (change-seen c)) c))])))]
      [else (loop (cdr rows) (%dropped entries (car rows)))])))

(define (%dropped entries id)
  (let ([e (find (lambda (e) (eq? id (change-id (%entry-change e)))) entries)])
    (cond
      [(not e) entries]
      [(%entry-under e) => (lambda (under) (%replace entries id (make-%entry under #f)))]
      [else
       (let ([rest (%without entries id)])
         (if (eq? 'add (change-kind (%entry-change e)))
             (fold-right
               (lambda (e kept)
                 (let* ([c (%entry-change e)]
                        [wanted (remp (lambda (w) (and (given? (cdr w)) (eq? id (given-change (cdr w))))) (change-wanted c))])
                   (cond
                     [(= (length wanted) (length (change-wanted c))) (cons e kept)]
                     [(and (eq? 'edit (change-kind c)) (null? wanted)) kept]
                     [else (cons (make-%entry (change-with-wanted c wanted) (%entry-under e)) kept)])))
               '() rest)
             rest))])))

(define (drop! subject id)
  (%act! subject (%dropped (%entries subject) id))
  (eq-hashtable-delete! (%waiting-notes (%of! subject)) id))

(define (takers subject ids)
  (apply append
    (map (lambda (c)
           (if (memq (change-id c) ids)
               '()
               (map (lambda (w) (cons c (car w))) (filter (lambda (w) (and (given? (cdr w)) (memq (given-change (cdr w)) ids))) (change-wanted c)))))
      (changes subject))))

(define (drop-table! subject schema name)
  (let loop ([ids (map change-id (table-changes subject schema name))] [entries (%entries subject)])
    (if (null? ids)
        (%act! subject entries)
        (loop (cdr ids) (%without (%dropped entries (car ids)) (car ids))))))

(define (put-back! subject column c)
  (let ([wanted (remp (lambda (w) (string=? column (car w))) (change-wanted c))])
    (if (and (eq? 'edit (change-kind c)) (null? wanted))
        (drop! subject (change-id c))
        (begin
          (%act! subject (%replace (%entries subject) (change-id c) (make-%entry (change-with-wanted c wanted) #f)))
          (%forget-said! (%of! subject) (change-id c) (list column))))))

(define (move! subject id step)
  (let* ([entries (%entries subject)] [at (%place entries id)] [to (fx+ at step)])
    (cond
      [(fx< to 0) 'first]
      [(fx>= to (length entries)) 'last]
      [else
       (let* ([v (list->vector entries)] [moved (vector-copy v)])
         (vector-set! moved at (vector-ref v to))
         (vector-set! moved to (vector-ref v at))
         (let* ([new (vector->list moved)] [problem (changes-problem (map %entry-change new))])
           (if problem
               (cdr problem)
               (begin (%act! subject new) #f))))])))

(define (revise! subject c)
  (let ([w (%of subject)])
    (when (and w (%entry-of subject (change-id c)))
      (%waiting-entries-set! w (%replace (%waiting-entries w) (change-id c) (make-%entry c (%entry-under (%entry-of subject (change-id c))))))
      (%touch! w subject))))

;; A change made anew upon its row as it is now, or #f to take it away.
;; What was done before it cannot be taken back after that.
(define (settle! subject id new)
  (let ([w (%of subject)])
    (when w
      (if new
          (let ([left (%of-values (eq-hashtable-ref (%waiting-notes w) id '()))])
            (eq-hashtable-set! (%waiting-notes w) id left))
          (eq-hashtable-delete! (%waiting-notes w) id))
      (%waiting-entries-set! w
        (if new (%replace (%waiting-entries w) id (make-%entry new #f)) (%without (%dropped (%waiting-entries w) id) id)))
      (%waiting-past-set! w '())
      (%touch! w subject))))

(define (%filled c gone added)
  (define (taken? v) (and (given? v) (memq (given-change v) gone) #t))
  (define needed '())
  (define (value w)
    (let* ([row (assv (given-change (cdr w)) added)] [found (and row (assoc (given-column (cdr w)) (cdr row)))])
      (cond
        [found (cdr found)]
        [else (set! needed (cons (cons (car w) (given-column (cdr w))) needed)) #f])))
  (if (or (not c) (not (exists (lambda (w) (taken? (cdr w))) (change-wanted c))))
      (values c '())
      (let ([wanted (map (lambda (w) (if (taken? (cdr w)) (cons (car w) (value w)) w)) (change-wanted c))])
        (values (change-with-wanted c wanted) needed))))

;; A change that is other than what was written waits on.
(define (written! subject written added)
  (let ([w (%of subject)] [gone (map change-id written)])
    (when w
      (%waiting-entries-set! w
        (fold-right
          (lambda (e kept)
            (if (and (memq (%entry-change e) written)
                     (begin (eq-hashtable-delete! (%waiting-notes w) (change-id (%entry-change e))) #t))
                kept
                (let*-values ([(c needed) (%filled (%entry-change e) gone added)] [(under also) (%filled (%entry-under e) gone added)])
                  ;; A deletion covers an edit, which comes back once the
                  ;; row is unmarked, with what it lacks.
                  (for-each
                    (lambda (c needed)
                      (when (pair? needed)
                        (eq-hashtable-update! (%waiting-notes w) (change-id c)
                          (lambda (had) (cons (cons 'needed needed) (remp (lambda (n) (eq? 'needed (car n))) had))) '())))
                    (list c under) (list needed also))
                  (cons (make-%entry c under) kept))))
          '() (%waiting-entries w)))
      (%waiting-past-set! w '())
      (%forget-answers! w)
      (%touch! w subject))))

(define (clear! subject)
  (let ([w (%of subject)])
    (when w
      (%waiting-entries-set! w '())
      (%waiting-past-set! w '())
      (hashtable-clear! (%waiting-notes w))
      (%touch! w subject))))
