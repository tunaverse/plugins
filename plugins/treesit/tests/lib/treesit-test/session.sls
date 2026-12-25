#!tuna
(plugin (treesit-test session))
(import (test-runner) (document) (treesit highlight))

(define (%install) (path-parent (test-runner:plugins-folder)))

(define shipped-folders
  (list (string-append (%install) "/plugins/python/src/python/queries")
        (string-append (%install) "/plugins/treesit/src/treesit/nvim-treesitter/runtime/queries")))

(define (shipped) (query-files shipped-folders "python" "highlights"))

(define %queries 0)

(define (query! text)
  (set! %queries (+ %queries 1))
  (let ([folder (format "~a/queries-~a/python" (getenv "HOME") %queries)])
    (mkdir (path-parent folder))
    (mkdir folder)
    (let ([file (string-append folder "/highlights.scm")])
      (call-with-output-file file (lambda (p) (put-string p text)))
      file)))

(define-record-type %session
  (sealed #t)
  (fields grammar highlight (mutable doc) files (mutable excluded) (mutable drawn) (mutable since) (mutable faces)
          pairs (mutable brackets) (mutable data)))

(define (%open grammar text files excluded pairs compiled)
  (make-%session grammar (make-highlight compiled) (document:from-utf8 (string->utf8 text)) files excluded '() '()
                 (make-vector (string-length text) #f) pairs (make-vector (string-length text) #f) #f))

(define open
  (case-lambda
    [(grammar text files excluded) (%open grammar text files excluded #f (make-compiled-queries))]
    [(grammar text files excluded pairs compiled) (%open grammar text files excluded pairs compiled)]))

;; A job's input gives each query file with its modification time; a
;; session never rewrites a file, so it gives none.
(define (%input s)
  (list (%session-grammar s) "python" (map (lambda (file) (cons file #f)) (%session-files s))
        (%session-excluded s) (%session-drawn s) (%session-pairs s)))

(define (%paint! v key answer)
  (let-values ([(start end spans) (if (vector? answer) (values 0 (vector-length v) answer) (apply values answer))])
    (do ([i start (+ i 1)]) ((= i end)) (vector-set! v i #f))
    (vector-for-each
      (lambda (span)
        (let ([value (cdr (assq key (caddr span)))])
          (do ([i (car span) (+ i 1)]) ((= i (cadr span))) (vector-set! v i value))))
      spans)))

(define (%paint-layers! s layers)
  (%paint! (%session-faces s) 'face (car layers))
  (%paint! (%session-brackets s) 'bracket (cadr layers)))

(define (step! s)
  (let ([since (reverse (%session-since s))])
    (%session-since-set! s '())
    (call-with-values (lambda () ((%session-highlight s) (%session-doc s) (%input s) since))
      (case-lambda
        [(layers data) (%session-data-set! s data) (%paint-layers! s layers) (values #f #f)]
        [(layers data more)
         (%session-data-set! s data)
         (let ([answer (car layers)])
           (%paint-layers! s layers)
           (values (and (not (vector? answer)) (< (car answer) (cadr answer)) (list (car answer) (cadr answer)))
                   more))]))))

(define (settle! s)
  (let loop ([ranges '()])
    (let-values ([(range more) (step! s)])
      (let ([ranges (if range (cons range ranges) ranges)])
        (if more (loop ranges) (reverse ranges))))))

(define (text s) (document:text (%session-doc s)))

(define (problems s) (or (%session-data s) '()))

(define (set-drawn! s drawn) (%session-drawn-set! s drawn))

(define (replace! s start end new)
  (let* ([n (string-length new)]
         [spliced (lambda (v)
                    (list->vector (append (list-head (vector->list v) start) (make-list n #f) (list-tail (vector->list v) end))))])
    (%session-doc-set! s (document:replace (%session-doc s) start end (document:from-utf8 (string->utf8 new))))
    (%session-since-set! s (cons (list start (- end start) n) (%session-since s)))
    (%session-faces-set! s (spliced (%session-faces s)))
    (%session-brackets-set! s (spliced (%session-brackets s)))))

(define (faces s) (vector->list (%session-faces s)))

(define (brackets s) (vector->list (%session-brackets s)))

(define (faces-between s from to) (list-head (list-tail (faces s) from) (- to from)))

(define runs
  (case-lambda
    [(s) (runs s 0 (vector-length (%session-faces s)))]
    [(s from to)
     (let ([t (text s)] [v (%session-faces s)])
       (let loop ([i from] [acc '()])
         (if (>= i to)
             (reverse acc)
             (let ([face (vector-ref v i)])
               (let run ([j (+ i 1)])
                 (if (and (< j to) (equal? (vector-ref v j) face))
                     (run (+ j 1))
                     (loop j (if face (cons (list (substring t i j) face) acc) acc))))))))]))

(define (highlighted grammar text files excluded)
  (let ([s (open grammar text files excluded)])
    (settle! s)
    s))

(define (first-difference a b)
  (let ([va (%session-faces a)] [vb (%session-faces b)])
    (let loop ([i 0])
      (cond
        [(= i (vector-length va)) #f]
        [(equal? (vector-ref va i) (vector-ref vb i)) (loop (+ i 1))]
        [else (list i (vector-ref va i) (vector-ref vb i))]))))

(define (fresh-difference s)
  (first-difference s (highlighted (%session-grammar s) (text s) (%session-files s) (%session-excluded s))))
