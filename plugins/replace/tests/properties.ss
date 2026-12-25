#!tuna
(import (tuna) (test) (property) (test-runner) (test-user) (buffers) (document) (views) (search) (replace) (undo)
        (editing-test scene) (buffers-test edits))

(define (word-char? c) (or (char-alphabetic? c) (char-numeric? c)))

(define (capitalized text)
  (let loop ([chars (string->list text)] [after-word? #f] [out '()])
    (if (null? chars)
        (list->string (reverse out))
        (let ([c (car chars)])
          (loop (cdr chars) (word-char? c) (cons (if after-word? c (char-upcase c)) out))))))

;; The rule of Emacs's replace-match, measured in Emacs: a word starts
;; after what is not a letter or a digit, and a character without case
;; there, a space too, counts as a lower-case start.
(define (case-of matched replacement)
  (let* ([chars (string->list matched)]
         [pairs (map cons (cons #\space (list-head chars (- (length chars) 1))) chars)]
         [initial? (lambda (pair) (not (word-char? (car pair))))]
         [cased? (lambda (c) (or (char-lower-case? c) (char-upper-case? c)))]
         [lower? (exists char-lower-case? chars)]
         [upper? (exists char-upper-case? chars)]
         [long-word? (exists (lambda (pair) (and (cased? (cdr pair)) (not (initial? pair)))) pairs)]
         [lower-initial? (exists (lambda (pair) (and (initial? pair) (not (char-upper-case? (cdr pair))))) pairs)])
    (cond
      [(and (not lower?) long-word?) (string-upcase replacement)]
      [(and (not lower-initial?) long-word?) (capitalized replacement)]
      [(and (not lower-initial?) upper?) (string-upcase replacement)]
      [else replacement])))

(define (caseless? query) (not (exists char-upper-case? (string->list query))))

(define (matches-at? text i query)
  (let ([same? (if (caseless? query) char-ci=? char=?)])
    (let loop ([j 0])
      (or (= j (string-length query))
          (and (same? (string-ref text (+ i j)) (string-ref query j)) (loop (+ j 1)))))))

(define (match-starts text query from to direction)
  (let ([m (string-length query)])
    (if (eq? direction 'forward)
        (let loop ([i from])
          (cond
            [(> (+ i m) to) '()]
            [(matches-at? text i query) (cons i (loop (+ i m)))]
            [else (loop (+ i 1))]))
        (let loop ([i (- to m)])
          (cond
            [(< i from) '()]
            [(matches-at? text i query) (cons i (loop (- i m)))]
            [else (loop (- i 1))])))))

(define (replaced text query replacement starts)
  (let ([m (string-length query)] [out (open-output-string)])
    (let loop ([i 0])
      (cond
        [(= i (string-length text)) (get-output-string out)]
        [(memv i starts)
         (put-string out (if (caseless? query) (case-of (substring text i (+ i m)) replacement) replacement))
         (loop (+ i m))]
        [else (put-char out (string-ref text i)) (loop (+ i 1))]))))

;; ^ is not answered: after it u can swap two deleted texts, a known fault
;; with an example in answers.ss.
(define (answered answers count)
  (let loop ([answers answers] [k 0] [done '()] [shown? #f] [keys '()])
    (define (next k done shown? key) (loop (cdr answers) k done shown? (cons key keys)))
    (define (end done key) (values (reverse (cons key keys)) done))
    (cond
      [(= k count) (values (reverse keys) done)]
      [(null? answers) (end done "q")]
      [else
       (let ([key (car answers)])
         (case (string->symbol key)
           [(y SPC) (if shown? (next (+ k 1) done #f key) (next (+ k 1) (cons k done) #f key))]
           [(n) (next (+ k 1) done #f key)]
           [(\x2C;) (if shown? (next k done #t key) (next k (cons k done) #t key))]
           [(\x2E;) (end (if shown? done (cons k done)) key)]
           [(q) (end done key)]
           [(!) (end (let all ([k (if shown? (+ k 1) k)] [done done])
                       (if (< k count) (all (+ k 1) (cons k done)) done))
                     key)]
           [(u) (if (null? done) (next k done shown? key) (next (car done) (cdr done) #f key))]))])))

(define alphabet (string->list "abABéÉ1 -(\n"))

(define query
  (string-of (weighted (cons 6 (element-of (string->list "ab")))
                       (cons 2 (element-of (string->list " -1(é")))
                       (cons 1 (element-of (string->list "ABÉ"))))
             1 3))

;; Text holds the query often, in the cases a replacement can take.
(define (text-with query)
  (mapped (lambda (parts) (apply string-append parts))
          (list-of (weighted (cons 3 (element-of (list query (string-upcase query) (capitalized query))))
                             (cons 2 (string-of (element-of alphabet) 1 3)))
                   0 6)))

(define replacement (string-of (element-of (string->list "xyABé- 1ß")) 0 4))

(define (buffer-of text) (buffers-test/edits:killed-after-case (editing-test/scene:show! text 1)))

(define (range length)
  (weighted (cons 3 (constant (cons 0 length)))
            (cons 1 (lambda ()
                      (let* ([from (draw (integer-in 0 length))] [to (draw (integer-in from length))])
                        (cons from to))))))

(define (contents buffer) (buffers:text-between (buffers:document buffer) 1 (- (document:length (buffers:document buffer)) 1)))

(define (nothing-to-undo? reports) (equal? reports '((undo:undo "no further undo information"))))

;; At 100 cases, one run in ten misses a case-preservation branch.
(property-cases 300)

(test "a query replace leaves what replacing the answered matches in a string leaves, and undo gives the text back"
  (check-property ([from query]
                   [text (text-with from)]
                   [to replacement]
                   [direction (element-of '(forward backward))]
                   [bounds (range (string-length text))]
                   [answers (list-of (element-of '("y" "y" "y" "n" "n" "," "u" "u" "!" "." "q" "SPC")) 0 8)])
    (let* ([b (buffer-of text)]
           [starts (match-starts text from (car bounds) (cdr bounds) direction)]
           [view (editing-test/scene:view)])
      (let-values ([(keys done) (answered answers (length starts))])
        (let* ([count #f]
               [reports (editing-test/scene:reports-during
                          (lambda ()
                            (let ([task (spawn-task
                                          (lambda (restore)
                                            (set! count (replace:query-replace! view (test-user:client)
                                                          (replace:make-query from search:literal) to
                                                          (+ (car bounds) 1) (+ (cdr bounds) 1) direction))))])
                              (test-user:settle)
                              (for-each test-user:press! keys)
                              (test-runner:wait-until (lambda () (eq? (task-state task) 'done))))))])
          (check-equal? '() reports)
          (check-equal? (length done) count)
          (check-equal? (replaced text from to (map (lambda (k) (list-ref starts k)) done)) (contents b))
          (editing-test/scene:reports-during (lambda () (editing-test/scene:run undo:undo 1000)))
          (check-equal? text (contents b)))))))

(test "replace-string leaves what replacing every match in a string leaves, and one undo gives the text back"
  (check-property ([from query]
                   [text (text-with from)]
                   [to replacement]
                   [point (integer-in 0 (string-length text))]
                   [region-end (one-of (constant #f) (integer-in 0 (string-length text)))])
    (let* ([b (buffer-of text)]
           [view (editing-test/scene:view)]
           [region? (and region-end (not (= region-end point)))]
           [starts (match-starts text from
                                 (if region? (min point region-end) point)
                                 (if region? (max point region-end) (string-length text))
                                 'forward)])
      (views:set-point! view (+ point 1))
      (views:set-mark! view (and region? (+ region-end 1)))
      (check-equal? '()
        (editing-test/scene:reports-during
          (lambda () (editing-test/scene:run replace:replace-string from to #f))))
      (check-equal? (replaced text from to starts) (contents b))
      (let ([reports (editing-test/scene:reports-during (lambda () (editing-test/scene:run undo:undo 1)))])
        (if (null? starts)
            (check (nothing-to-undo? reports))
            (check-equal? '() reports)))
      (check-equal? text (contents b)))))
