(library (syntax-highlighting-test highlight)
  (export make-marks-highlight make-raising-highlight make-ranged-highlight make-pieces-highlight make-misshapen-highlight
          make-counting-highlight make-gated-highlight make-host-highlight make-echo-highlight
          make-switched-highlight make-groups-highlight)
  (import (chezscheme) (document))

  (define (separator? c) (memv c '(#\space #\newline #\( #\))))

  (define (word-end text i end)
    (if (or (fx= i end) (separator? (string-ref text i)))
        i
        (word-end text (fx+ i 1) end)))

  (define (mark-spans text mark start end)
    (let loop ([i start] [acc '()])
      (cond
        [(fx>= i end) (list->vector (reverse acc))]
        [(and (char=? (string-ref text i) mark) (or (fx= i 0) (separator? (string-ref text (fx- i 1)))))
         (let ([e (word-end text (fx+ i 1) end)])
           (loop e (cons (list i e '((face . comment))) acc)))]
        [else (loop (fx+ i 1) acc)])))

  (define (paren-spans text)
    (let loop ([i (fx- (string-length text) 1)] [acc '()])
      (cond
        [(fx< i 0) (list->vector acc)]
        [(memv (string-ref text i) '(#\( #\))) (loop (fx- i 1) (cons (list i (fx+ i 1) '((paren . #t))) acc))]
        [else (loop (fx- i 1) acc)])))

  ;; A group is all of a parenthesis and what it encloses, so one group's
  ;; span holds the spans of those in it.
  (define (group-spans text)
    (let loop ([i 0] [open '()] [acc '()])
      (cond
        [(fx= i (string-length text)) (vector-sort (lambda (a b) (fx< (car a) (car b))) (list->vector acc))]
        [(char=? (string-ref text i) #\() (loop (fx+ i 1) (cons i open) acc)]
        [(and (char=? (string-ref text i) #\)) (pair? open))
         (loop (fx+ i 1) (cdr open) (cons (list (car open) (fx+ i 1) (list (cons 'depth (length open)))) acc))]
        [else (loop (fx+ i 1) open acc)])))

  (define (make-groups-highlight)
    (lambda (doc input edits) (values (list (group-spans (document:text doc))) #t)))

  (define (make-marks-highlight)
    (let ([calls 0])
      (lambda (doc input edits)
        (set! calls (fx+ calls 1))
        (let ([text (document:text doc)])
          (values (list (mark-spans text (string-ref (car input) 0) 0 (string-length text)) (paren-spans text))
                  (list calls edits))))))

  ;; Its data, the number of marks, stays the same across edits that
  ;; type no mark.
  (define (make-counting-highlight)
    (lambda (doc input edits)
      (let ([text (document:text doc)])
        (values (list (mark-spans text #\# 0 (string-length text)))
                (length (filter (lambda (c) (char=? c #\#)) (string->list text)))))))

  (define (make-raising-highlight)
    (lambda (doc input edits)
      (let ([text (document:text doc)])
        (when (memv #\! (string->list text))
          (error 'marks "the highlighter raised"))
        (values (list (mark-spans text #\# 0 (string-length text))) #f))))

  ;; Answers for the range its input names with the marks of the whole
  ;; text, so the job must cut them.
  (define (make-ranged-highlight)
    (lambda (doc input edits)
      (let ([text (document:text doc)])
        (values (list (list (car input) (cadr input) (mark-spans text #\# 0 (string-length text)))) #f))))

  (define (line-ranges text)
    (let ([n (string-length text)])
      (let loop ([i 0] [start 0] [acc '()])
        (cond
          [(fx= i n) (reverse (if (fx< start n) (cons (cons start n) acc) acc))]
          [(char=? (string-ref text i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (cons start (fx+ i 1)) acc))]
          [else (loop (fx+ i 1) start acc)]))))

  (define (wait-for path)
    (let loop ()
      (unless (file-exists? path)
        (sleep (make-time 'time-duration 10000000 0))
        (loop))))

  ;; Each call waits for its own gate file, so a test decides when each
  ;; piece is answered.
  (define (make-pieces-highlight)
    (let ([calls 0] [next 0] [last-input #f])
      (lambda (doc input edits)
        (set! calls (fx+ calls 1))
        (wait-for (string-append (car input) "/gate-" (number->string calls)))
        (unless (and (null? edits) (equal? input last-input))
          (set! next 0)
          (set! last-input input))
        (let* ([text (document:text doc)] [lines (line-ranges text)] [piece next])
          (if (null? lines)
              (values (list '#()) (list calls piece edits))
              (let ([range (list-ref lines piece)])
                (set! next (fx+ piece 1))
                (values (list (list (car range) (cdr range) (mark-spans text #\# (car range) (cdr range))))
                        (list calls piece edits)
                        (fx< next (length lines)))))))))

  ;; Each call leaves a file once it has started and then waits for its
  ;; gate, so a test can queue edits while the job is inside a call.
  (define (make-gated-highlight)
    (let ([calls 0])
      (lambda (doc input edits)
        (set! calls (fx+ calls 1))
        (let ([folder (car input)] [range (cadr input)] [n (number->string calls)])
          (let ([started (string-append folder "/started-" n)])
            (unless (file-exists? started) (call-with-output-file started (lambda (p) (void)))))
          (wait-for (string-append folder "/gate-" n))
          (let* ([text (document:text doc)] [spans (mark-spans text #\# 0 (string-length text))])
            (values (list (if range (list (car range) (cadr range) spans) spans)) calls))))))

  (define (make-misshapen-highlight)
    (lambda (doc input edits)
      (values (if (equal? input "not a list") 'spans (list 5)) #f)))

  ;; Its answer after an edit at the text's start reaches past that edit,
  ;; which an answer read before a later edit must not lose.
  (define (make-switched-highlight)
    (let ([calls 0])
      (lambda (doc input edits)
        (set! calls (fx+ calls 1))
        (let ([folder (car input)] [n (number->string calls)])
          (let ([started (string-append folder "/started-" n)])
            (unless (file-exists? started) (call-with-output-file started (lambda (p) (void)))))
          (wait-for (string-append folder "/gate-" n))
          (let* ([text (document:text doc)] [size (string-length text)]
                 [face (if (and (fx> size 0) (char=? (string-ref text 0) #\!)) 'string 'comment)]
                 [spans (vector-map (lambda (s) (list (car s) (cadr s) (list (cons 'face face))))
                                    (mark-spans text #\# 0 size))])
            (values (list (if (or (null? edits) (exists (lambda (e) (fx= (car e) 0)) edits))
                              spans
                              (let ([from (apply fxmin (map car edits))]
                                    [to (fxmin size (apply fxmax (map (lambda (e) (fx+ (car e) (caddr e) 1)) edits)))])
                                (list from to spans))))
                    #f))))))

  (define (string-at text s i)
    (let ([n (string-length text)] [k (string-length s)])
      (let loop ([i i])
        (cond
          [(fx> (fx+ i k) n) #f]
          [(string=? (substring text i (fx+ i k)) s) i]
          [else (loop (fx+ i 1))]))))

  ;; Its "| " line prefixes stand for a quoted block's markers, which a
  ;; range's language does not read.
  (define (make-host-highlight)
    (lambda (doc input edits)
      (let* ([text (document:text doc)] [n (string-length text)] [base (car input)])
        (let loop ([i 0] [faces '()] [ranges '()])
          (let* ([open (string-at text "<<" i)]
                 [name-end (and open (let scan ([j (fx+ open 2)])
                                       (if (or (fx= j n) (memv (string-ref text j) '(#\space #\newline))) j (scan (fx+ j 1)))))]
                 [close (and name-end (fx< name-end n) (string-at text ">>" name-end))])
            (if (not close)
                (values (list (list->vector (reverse faces)) (list->vector (reverse ranges))) #f)
                (let* ([start (fx+ name-end 1)]
                       [excluded (let lines ([l start] [acc '()])
                                   (if (fx>= l close)
                                       (reverse acc)
                                       (let ([next (let find ([j l])
                                                     (cond
                                                       [(fx>= j close) close]
                                                       [(char=? (string-ref text j) #\newline) (fx+ j 1)]
                                                       [else (find (fx+ j 1))]))])
                                         (lines next
                                                (if (and (fx<= (fx+ l 2) close) (string=? (substring text l (fx+ l 2)) "| "))
                                                    (cons (cons (fx- l start) (fx- (fx+ l 2) start)) acc)
                                                    acc)))))]
                       [value (if (cadr input)
                                  (list (cons 'language (substring text (fx+ open 2) name-end)) (cons 'excluded 'all))
                                  (append (list (cons 'language (substring text (fx+ open 2) name-end)))
                                      (if (null? excluded) '() (list (cons 'excluded excluded)))
                                      (if base (list (cons 'base base)) '())))])
                  (loop (fx+ close 2)
                        (cons (list open (fx+ close 2) '((face . string))) faces)
                        (if (fx< start close) (cons (list start close value) ranges) ranges)))))))))

  ;; Its input follows its data, as chez-scheme's names follow its scope.
  (define (make-echo-highlight)
    (let ([calls 0])
      (lambda (doc input edits)
        (set! calls (fx+ calls 1))
        (let* ([text (document:text doc)] [k (fxmin (string-length text) (car input))])
          (values (list (if (fx> k 0) (vector (list 0 k '((face . number)))) '#()))
                  (list text calls (get-thread-id))))))))
