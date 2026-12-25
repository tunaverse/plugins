(library (top rows)
  (export make-process process? process-pid process-parent process-start process-name process-arguments process-user
          process-threads process-memory process-memory-share process-cpu process-row process-command
          one-line same-process? search-words matching
          columns column? column-descending? sorted
          count-within mean-of-first
          entry? entry-process entry-depth entry-children entry-folded? list-entries tree-entries)
  (import (except (chezscheme) process) (top figures))

  ;; A command line is joined and a search text made only when asked for:
  ;; most rows are neither drawn nor searched.
  (define-record-type process
    (sealed #t)
    (fields pid parent start name arguments user threads memory memory-share cpu row (mutable line) (mutable search))
    (protocol
      (lambda (new)
        (lambda (pid parent start name arguments user threads memory memory-share cpu row)
          (new pid parent start name arguments user threads memory memory-share cpu row #f #f)))))

  (define-record-type entry
    (sealed #t)
    (fields process depth children folded?))

  (define (same-process? a b)
    (and (eqv? (process-pid a) (process-pid b)) (eqv? (process-start a) (process-start b))))

  (define (without-control c) (if (char<? c #\space) #\space c))

  (define (one-line text) (list->string (map without-control (string->list text))))

  (define (without-end-spaces text)
    (let loop ([n (string-length text)])
      (if (and (fx> n 0) (char=? #\space (string-ref text (fx- n 1)))) (loop (fx- n 1)) (substring text 0 n))))

  ;; An argument may hold a line break or a tab, and a row is one line. A
  ;; program that writes a title over its arguments leaves blanks after it.
  (define (joined arguments)
    (let-values ([(p text) (open-string-output-port)])
      (let loop ([arguments arguments])
        (unless (null? arguments)
          (string-for-each (lambda (c) (write-char (without-control c) p)) (car arguments))
          (unless (null? (cdr arguments)) (write-char #\space p))
          (loop (cdr arguments))))
      (without-end-spaces (text))))

  (define (process-command p)
    (or (process-line p)
        (let ([line (joined (process-arguments p))])
          (process-line-set! p line)
          line)))

  (define (search-text p)
    (or (process-search p)
        (let ([text (string-downcase (format "~a\n~a\n~a\n~a" (process-pid p) (process-name p) (or (process-user p) "")
                                             (process-command p)))])
          (process-search-set! p text)
          text)))

  (define (contains? text word)
    (let ([n (string-length word)] [last (fx- (string-length text) (string-length word))])
      (let loop ([i 0])
        (and (fx<= i last)
             (or (let same ([j 0])
                   (or (fx= j n) (and (char=? (string-ref text (fx+ i j)) (string-ref word j)) (same (fx+ j 1)))))
                 (loop (fx+ i 1)))))))

  (define (search-words text)
    (let loop ([chars (string->list (string-downcase text))] [word '()] [words '()])
      (let ([words* (if (null? word) words (cons (list->string (reverse word)) words))])
        (cond
          [(null? chars) (reverse words*)]
          [(char-whitespace? (car chars)) (loop (cdr chars) '() words*)]
          [else (loop (cdr chars) (cons (car chars) word) words)]))))

  (define (matching processes words)
    (if (null? words)
        processes
        (filter (lambda (p) (let ([text (search-text p)]) (for-all (lambda (w) (contains? text w)) words))) processes)))

  (define (count-within times seconds)
    (let loop ([left times] [n 0])
      (if (and (pair? left) (or (= n 0) (< (- (car times) (car left)) seconds))) (loop (cdr left) (+ n 1)) n)))

  (define (mean-of-first shares count)
    (let loop ([shares shares] [left count] [sum 0] [n 0])
      (cond
        [(or (null? shares) (= left 0)) (and (> n 0) (/ sum n))]
        [(car shares) (loop (cdr shares) (- left 1) (+ sum (car shares)) (+ n 1))]
        [else (loop (cdr shares) (- left 1) sum n)])))

  (define columns '(pid name command threads user memory cpu))

  (define (column? v) (and (memq v columns) #t))

  (define (column-descending? column) (and (memq column '(threads memory cpu)) #t))

  ;; Rows are ordered by what they show, so that two that look the same
  ;; keep their places. A share is of UNIT cores.
  (define (key-of column unit)
    (case column
      [(pid) process-pid]
      [(name) (lambda (p) (string-downcase (process-name p)))]
      [(command) (lambda (p) (string-downcase (process-command p)))]
      [(threads) process-threads]
      [(user) process-user]
      [(memory) (lambda (p) (and (process-memory p) (short-byte-size (process-memory p))))]
      [(cpu) (lambda (p) (and (process-cpu p) (shown-percent (/ (process-cpu p) unit))))]))

  (define (key<? column) (if (memq column '(name command user)) string<? <))

  ;; ITEMS by the KEYS of their processes in one direction, equal ones by
  ;; the place PLACE-OF gives a pid, or #f for one that had none. An
  ;; unknown figure comes last in either direction.
  (define (ordered items process-of column descending? unit place-of)
    (define key (key-of column unit))
    (define less? (key<? column))
    (define (before? a b)
      (let ([ka (vector-ref a 1)] [kb (vector-ref b 1)])
        (cond
          [(and ka kb (less? ka kb)) (not descending?)]
          [(and ka kb (less? kb ka)) descending?]
          [(and ka (not kb)) #t]
          [(and kb (not ka)) #f]
          [else (earlier? (vector-ref a 2) (vector-ref b 2) (vector-ref a 3) (vector-ref b 3))])))
    (define (earlier? place-a place-b pid-a pid-b)
      (cond
        [(and place-a place-b) (< place-a place-b)]
        [place-a #t]
        [place-b #f]
        [else (< pid-a pid-b)]))
    (map (lambda (v) (vector-ref v 0))
         (list-sort before?
           (map (lambda (item)
                  (let* ([p (process-of item)] [pid (process-pid p)]) (vector item (key p) (place-of pid) pid)))
                items))))

  (define (sorted processes column descending? unit place-of)
    (ordered processes values column descending? unit place-of))

  (define (list-entries processes column descending? unit place-of)
    (map (lambda (p) (make-entry p 0 0 #f)) (sorted processes column descending? unit place-of)))

  (define (by-pid processes)
    (let ([table (make-eqv-hashtable)])
      (for-each (lambda (p) (hashtable-set! table (process-pid p) p)) processes)
      table))

  ;; A pid can be reused while the processes are read, which could make a
  ;; child of its own descendant: a parent is never the younger.
  (define (parent-in known p)
    (let ([parent (hashtable-ref known (process-parent p) #f)])
      (and parent (not (eq? parent p)) (<= (process-start parent) (process-start p)) parent)))

  (define (children-table processes known)
    (let ([table (make-eqv-hashtable)])
      (for-each
        (lambda (p)
          (when (parent-in known p)
            (hashtable-update! table (process-parent p) (lambda (others) (cons p others)) '())))
        processes)
      table))

  (define (sum a b) (and (or a b) (+ (or a 0) (or b 0))))

  ;; A folded process stands for the ones under it, so its figures are
  ;; theirs with its own.
  (define (with-descendants p children-of)
    (fold-left
      (lambda (total child)
        (let ([c (with-descendants child children-of)])
          (make-process (process-pid p) (process-parent p) (process-start p) (process-name p) (process-arguments p) (process-user p)
                        (sum (process-threads total) (process-threads c)) (sum (process-memory total) (process-memory c))
                        (sum (process-memory-share total) (process-memory-share c)) (sum (process-cpu total) (process-cpu c))
                        (process-row p))))
      p (children-of p)))

  ;; The processes with WORDS, or every one when there are none, each with
  ;; all its descendants and under its parent when that is shown too.
  ;; FOLDED? tells of a process whether its descendants are hidden.
  (define (tree-entries processes words folded? column descending? unit place-of)
    (define known (by-pid processes))
    (define children (children-table processes known))
    (define (children-of p) (hashtable-ref children (process-pid p) '()))
    (define matches (if (null? words) known (by-pid (matching processes words))))
    (define (matches? p) (hashtable-ref matches (process-pid p) #f))
    (define (under-match? p)
      (let ([parent (parent-in known p)])
        (and parent (or (matches? parent) (under-match? parent)))))
    (define (root? p)
      (if (null? words)
          (not (parent-in known p))
          (and (matches? p) (not (under-match? p)))))
    (define (closed? p) (and (pair? (children-of p)) (folded? p)))
    (define (shown p)
      (cons p (if (closed? p) (with-descendants p children-of) p)))
    (define (walk family depth after)
      (fold-right
        (lambda (pair after)
          (let ([p (car pair)] [closed? (closed? (car pair))])
            (cons (make-entry (cdr pair) depth (length (children-of p)) closed?)
                  (if closed? after (walk (children-of p) (fx+ depth 1) after)))))
        after
        (ordered (map shown family) cdr column descending? unit place-of)))
    (walk (filter root? processes) 0 '())))
