(library (database plans)
  (export read-postgres-plan read-sqlite-plan
          plan? plan-steps plan-planning plan-execution plan-notes
          step? step-label step-name step-about step-children step-cost step-time step-rows step-estimate step-loops step-never-run?
          step-property step-notes
          plan-touches)
  (import (chezscheme))

  ;; planning and execution are in milliseconds, or #f; notes the lines
  ;; about no one step.
  (define-record-type plan (nongenerative) (sealed #t) (fields steps planning execution notes))

  ;; cost and time are the step's own, without those of the steps under it,
  ;; in the planner's unit and in milliseconds over all its loops; rows and
  ;; estimate are for one loop. label names what a step under another is
  ;; for, as SubPlan 1, or is #f. title is the step in the database's words.
  (define-record-type step
    (nongenerative)
    (sealed #t)
    (fields label title name about children cost time rows estimate loops never-run? properties))

  ;; A step as it is being read, with the numbers as written.
  (define-record-type node
    (nongenerative)
    (sealed #t)
    (fields column label title total-cost estimate actual-time rows loops never-run? (mutable properties) (mutable children)))

  ;;; Text

  (define (starts? s start) (let ([n (string-length start)]) (and (fx>= (string-length s) n) (string=? start (substring s 0 n)))))

  (define (find-text s part from)
    (let ([n (string-length part)] [end (string-length s)])
      (let loop ([i from]) (cond [(fx> (fx+ i n) end) #f] [(string=? part (substring s i (fx+ i n))) i] [else (loop (fx+ i 1))]))))

  (define (last-text s part)
    (let loop ([from 0] [found #f]) (let ([i (find-text s part from)]) (if i (loop (fx+ i 1) i) found))))

  (define (from s i) (substring s i (string-length s)))

  (define (indent-of s) (let loop ([i 0]) (if (and (fx< i (string-length s)) (char=? #\space (string-ref s i))) (loop (fx+ i 1)) i)))

  (define (number-after s words)
    (let ([i (find-text s words 0)])
      (and i
           (let* ([start (fx+ i (string-length words))]
                  [end (let loop ([j start]) (if (and (fx< j (string-length s)) (let ([c (string-ref s j)]) (or (char<=? #\0 c #\9) (char=? c #\.) ))) (loop (fx+ j 1)) j))]
                  ;; In cost=1.00..2.00 the dots between are no part of it.
                  [end (let ([dots (find-text s ".." start)]) (if (and dots (fx< dots end)) dots end))])
             (string->number (substring s start end))))))

  (define (sum numbers) (fold-left + 0 numbers))

  ;;; PostgreSQL

  (define (read-node text column label)
    (let* ([at (or (last-text text "  (cost=") (last-text text "  (actual ") (last-text text "  (never executed)"))] [title (if at (substring text 0 at) text)] [figures (if at (from text at) "")]
           [actual-at (find-text figures "(actual " 0)] [actual (if actual-at (from figures actual-at) "")] [cost (if actual-at (substring figures 0 actual-at) figures)]
           [dots (find-text cost ".." 0)] [time-at (find-text actual "time=" 0)])
      (make-node column label title (and dots (number-after (from cost dots) "..")) (number-after cost " rows=")
        (and time-at (number-after (from actual (find-text actual ".." time-at)) "..")) (number-after actual "rows=") (number-after actual "loops=")
        (and (find-text figures "(never executed)" 0) #t) '() '())))

  (define (label-line? s) (or (starts? s "InitPlan ") (starts? s "SubPlan ") (starts? s "CTE ")))

  (define (read-postgres-plan lines)
    (define roots '())
    (define open '())
    (define notes '())
    (define label #f)
    (define (within column) (memp (lambda (n) (fx< (node-column n) column)) open))
    (define (add-node! text column at)
      (let* ([parents (within at)] [n (read-node text column label)])
        (set! label #f)
        (if parents
            (node-children-set! (car parents) (append (node-children (car parents)) (list n)))
            (set! roots (append roots (list n))))
        (set! open (cons n (or parents '())))))
    (for-each
      (lambda (line)
        (let* ([at (indent-of line)] [text (from line at)])
          (cond
            [(string=? text "") (void)]
            [(starts? text "->  ") (add-node! (from text 4) (fx+ at 4) at)]
            [(and (fx= at 0) (find-text text "  (cost=" 0)) (add-node! text 0 0)]
            [(fx= at 0) (set! open '()) (set! notes (cons line notes))]
            [(label-line? text) (set! label text)]
            [(within at) => (lambda (nodes) (node-properties-set! (car nodes) (append (node-properties (car nodes)) (list (property text)))))]
            [else (set! notes (cons line notes))])))
      lines)
    (let ([notes (reverse notes)])
      (define (time-of words) (exists (lambda (line) (and (starts? line words) (number-after line words))) notes))
      (make-plan (map (lambda (n) (finished n 1 (spent-elsewhere n))) roots) (time-of "Planning Time: ") (time-of "Execution Time: ")
        (remp (lambda (line) (or (starts? line "Planning Time: ") (starts? line "Execution Time: "))) notes))))

  (define (property text)
    (let ([i (find-text text ": " 0)]) (if i (cons (substring text 0 i) (from text (fx+ i 2))) (cons #f text))))

  (define (property-of n name) (cond [(assoc name (node-properties n)) => cdr] [else #f]))

  (define (time-of-node n) (if (and (node-actual-time n) (node-loops n)) (* (node-actual-time n) (node-loops n)) 0))

  (define (every-node n) (cons n (apply append (map every-node (node-children n)))))

  (define (run-elsewhere? n) (let ([label (node-label n)]) (and label (not (starts? label "SubPlan ")))))

  ;; A CTE and an InitPlan stand under one step and run within another, the
  ;; one that reads them first, whose time holds theirs.
  (define (spent-elsewhere root)
    (let ([all (every-node root)] [spent (make-eq-hashtable)])
      (for-each
        (lambda (n)
          (let* ([label (node-label n)] [returned (find-text label "(returns " 0)]
                 [name (cond [(starts? label "CTE ") (string-append "CTE Scan on " (from label 4))]
                             [returned (substring label (fx+ returned 9) (or (find-text label ")" returned) (string-length label)))]
                             [else label])]
                 [reads? (lambda (other)
                           (if (starts? label "CTE ")
                               (or (string=? name (node-title other)) (starts? (node-title other) (string-append name " ")))
                               (exists (lambda (p) (find-text (cdr p) name 0)) (node-properties other))))]
                 [reader (find reads? all)])
            (when reader (hashtable-update! spent reader (lambda (t) (+ t (time-of-node n))) 0))))
        (filter run-elsewhere? all))
      spent))

  ;; Under a Gather each worker counts as a loop, though they run at once.
  (define (finished n workers spent)
    (let* ([launched (let ([v (property-of n "Workers Launched")]) (and v (string->number v)))] [inside (if launched (* workers (+ launched 1)) workers)]
           [children (node-children n)] [within (remp run-elsewhere? children)])
      (define (whole-time n workers) (if (node-loops n) (/ (time-of-node n) (min workers (max 1 (node-loops n)))) 0))
      (define (own whole parts) (max 0 (- whole (sum parts))))
      (let-values ([(name about) (words-of n)])
        (make-step (node-label n) (node-title n) name about (map (lambda (child) (finished child inside spent)) children)
          (and (node-total-cost n) (own (node-total-cost n) (map (lambda (child) (or (node-total-cost child) 0)) within)))
          (cond
            [(node-never-run? n) 0]
            [(node-actual-time n) (own (- (whole-time n workers) (hashtable-ref spent n 0)) (map (lambda (child) (whole-time child inside)) within))]
            [else #f])
          (node-rows n) (node-estimate n) (node-loops n) (node-never-run? n) (node-properties n)))))

  (define (plain s)
    (let* ([n (string-length s)] [s (if (and (fx> n 1) (char=? #\( (string-ref s 0)) (whole-in-brackets? s)) (substring s 1 (fx- n 1)) s)])
      (let loop ([i 0] [kept '()])
        (cond
          [(fx>= i (string-length s)) (list->string (reverse kept))]
          [(and (starts? (from s i) "'::") (pair? kept)) (loop (type-end s (fx+ i 3)) (cons #\' kept))]
          [else (loop (fx+ i 1) (cons (string-ref s i) kept))]))))

  (define (whole-in-brackets? s)
    (let loop ([i 0] [depth 0])
      (let* ([c (string-ref s i)] [depth (cond [(char=? c #\() (fx+ depth 1)] [(char=? c #\)) (fx- depth 1)] [else depth])])
        (cond [(fx= i (fx- (string-length s) 1)) (fx= depth 0)] [(fx= depth 0) #f] [else (loop (fx+ i 1) depth)]))))

  (define (type-end s i)
    (define n (string-length s))
    (define (word i) (if (and (fx< i n) (let ([c (string-ref s i)]) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\_ #\. #\"))))) (word (fx+ i 1)) i))
    (let* ([end (word i)]
           [end (let next ([end end] [more '(" with time zone" " without time zone" " varying" " precision")])
                  (cond [(null? more) end] [(starts? (from s end) (car more)) (fx+ end (string-length (car more)))] [else (next end (cdr more))]))])
      (if (starts? (from s end) "[]") (fx+ end 2) end)))

  (define names
    '(("Seq Scan" . "Sequential scan") ("Parallel Seq Scan" . "Parallel sequential scan") ("HashAggregate" . "Aggregate") ("GroupAggregate" . "Aggregate")
      ("MixedAggregate" . "Aggregate") ("WindowAgg" . "Window") ("SetOp" . "Set operation") ("BitmapAnd" . "Bitmap and") ("BitmapOr" . "Bitmap or")
      ("ProjectSet" . "Set of rows") ("LockRows" . "Lock rows") ("ModifyTable" . "Write")))

  (define (lower s) (string-append (string (char-downcase (string-ref s 0))) (from s 1)))

  (define (sentence s)
    (cond
      [(assoc s names) => cdr]
      [(string=? s "") s]
      [(starts? s "Partial ") (string-append "Partial " (lower (sentence (from s 8))))]
      [(starts? s "Finalize ") (string-append "Finalize " (lower (sentence (from s 9))))]
      [else
       ;; CTE stays as it is, and a word whose second letter is a capital.
       (let loop ([i 1] [acc (list (string-ref s 0))])
         (if (fx= i (string-length s))
             (list->string (reverse acc))
             (let ([c (string-ref s i)])
               (loop (fx+ i 1)
                 (cons (if (and (char=? #\space (string-ref s (fx- i 1))) (not (and (fx< (fx+ i 1) (string-length s)) (char-upper-case? (string-ref s (fx+ i 1)))))) (char-downcase c) c) acc)))))]))

  (define (words-of n)
    (let* ([title (node-title n)] [on (find-text title " on " 0)] [using (find-text title " using " 0)]
           [name-end (cond [(and on using) (fxmin on using)] [else (or on using (string-length title))])]
           [name (substring title 0 name-end)] [target (and on (from title (fx+ on 4)))]
           [index (and using (if (and on (fx> on using)) (substring title (fx+ using 7) on) (from title (fx+ using 7))))]
           [backward (find-text name " Backward" 0)] [name (if backward (substring name 0 backward) name)])
      (define (said name before) (let ([v (property-of n name)]) (if v (list (string-append before (plain v))) '())))
      ;; Each key in brackets of its own, as a call has them, needs none.
      (define (sorted-by)
        (let ([v (property-of n "Sort Key")])
          (if v
              (list (string-append "by " (let ([v (plain v)]) (cond [(and (fx> (string-length v) 6) (string=? " DESC" (from v (fx- (string-length v) 5)))) (string-append (plain (substring v 0 (fx- (string-length v) 5))) " desc")] [else v]))))
              '())))
      (define parts
        (append (if target (list (if index (string-append target " by " index) target)) (if index (list (string-append "by " index)) '())) (if backward '("backwards") '())
          (sorted-by) (said "Group Key" "by ") (said "Index Cond" "") (said "Recheck Cond" "") (said "Hash Cond" "on ") (said "Merge Cond" "on ") (said "Join Filter" "on ") (said "Filter" "where ")
          (cond [(find-text name "HashAggregate" 0) '("hashed")] [(find-text name "GroupAggregate" 0) '("sorted")] [else '()])))
      (values (sentence name) (if (null? parts) "" (fold-left (lambda (all part) (string-append all ", " part)) (car parts) (cdr parts))))))

  (define (step-property s name) (cond [(assoc name (step-properties s)) => cdr] [else #f]))

  (define (step-notes s)
    (map (lambda (p) (if (car p) (string-append (car p) ": " (cdr p)) (cdr p))) (step-properties s)))

  ;;; What a statement would write

  (define writing '(("Insert on " . insert) ("Update on " . update) ("Delete on " . delete) ("Merge on " . merge)))

  ;; A list of (verb schema table rows) for each table a step writes to, of
  ;; a plan read with VERBOSE.
  (define (plan-touches p)
    (define (walk s)
      (append
        (let ([found (find (lambda (w) (starts? (step-title s) (car w))) writing)])
          (if found
              (let-values ([(schema table) (split-name (from (step-title s) (string-length (car found))))])
                (list (list (cdr found) schema table (let ([source (find (lambda (child) (not (step-label child))) (step-children s))]) (and source (step-estimate source))))))
              '()))
        (apply append (map walk (step-children s)))))
    (apply append (map walk (plan-steps p))))

  (define (split-name s)
    (define n (string-length s))
    (define (name i)
      (if (and (fx< i n) (char=? #\" (string-ref s i)))
          (let loop ([i (fx+ i 1)] [acc '()])
            (cond
              [(fx>= i n) (values (list->string (reverse acc)) i)]
              [(not (char=? #\" (string-ref s i))) (loop (fx+ i 1) (cons (string-ref s i) acc))]
              [(and (fx< (fx+ i 1) n) (char=? #\" (string-ref s (fx+ i 1)))) (loop (fx+ i 2) (cons #\" acc))]
              [else (values (list->string (reverse acc)) (fx+ i 1))]))
          (let loop ([j i]) (if (and (fx< j n) (not (memv (string-ref s j) '(#\. #\space)))) (loop (fx+ j 1)) (values (substring s i j) j)))))
    (let-values ([(first end) (name 0)])
      (if (and (fx< end n) (char=? #\. (string-ref s end)))
          (let-values ([(second end) (name (fx+ end 1))]) (values first second))
          (values #f first))))

  ;;; SQLite

  ;; rows are lists of a step's number, that of the one it is under, and
  ;; what it does in SQLite's words.
  (define (read-sqlite-plan rows)
    (define (under parent)
      (map (lambda (row)
             (let*-values ([(text) (values (caddr row))] [(name about) (sqlite-words text)])
               (make-step #f text name about (under (car row)) #f #f #f #f #f #f '())))
           (filter (lambda (row) (eqv? parent (cadr row))) rows)))
    (make-plan (under 0) #f #f '()))

  (define (sqlite-words text)
    (define end (let loop ([i 0]) (if (and (fx< i (string-length text)) (not (char=? #\space (string-ref text i)))) (loop (fx+ i 1)) i)))
    (define (capital word) (string-append (string (string-ref word 0)) (string-downcase (from word 1))))
    (cond
      [(string=? text "") (values "" "")]
      [(member (substring text 0 end) '("SCAN" "SEARCH")) (values (capital (substring text 0 end)) (if (fx< end (string-length text)) (from text (fx+ end 1)) ""))]
      [else (values (capital text) "")])))
