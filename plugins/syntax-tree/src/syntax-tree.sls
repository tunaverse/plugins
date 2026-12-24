#!tuna
(plugin syntax-tree)
(import (buffers) (hooks))

;; children is a list, a procedure not yet called, or a %reading.
(define-record-type (%node %make-node node?)
  (sealed #t)
  (fields (immutable kind node-kind) (immutable start node-start) (immutable end node-end) (mutable children) options))

(define-record-type %options
  (sealed #t)
  (fields role minor? problem count minor-count))

(define-enumeration problem (error missing inside) %problems)

(define (%count? v) (and (fixnum? v) (fx>= v 0)))

(define (%check-and-make-options role minor? problem count minor-count)
  (define who 'syntax-tree:node-options)
  (unless (or (not role) (string? role)) (assertion-violation who "neither a string nor #f" role))
  (unless (boolean? minor?) (assertion-violation who "not a boolean" minor?))
  (unless (or (not problem) (and (symbol? problem) (enum-set-member? problem (enum-set-universe (%problems)))))
    (assertion-violation who "neither a syntax-tree:problem nor #f" problem))
  (unless (or (not count) (%count? count)) (assertion-violation who "neither a count nor #f" count))
  (unless (and (%count? minor-count) (fx<= minor-count (or count 0)))
    (assertion-violation who "not a count of some of the children counted" minor-count))
  (make-%options role minor? problem count minor-count))

(define-syntax node-options
  (lambda (x)
    (define (invalid c) (syntax-violation 'syntax-tree:node-options "invalid clause" x c))
    (syntax-case x ()
      [(_ clause ...)
       (let loop ([clauses #'(clause ...)] [given '()])
         (define (given-or name default) (let ([g (assq name given)]) (if g (cdr g) default)))
         (if (null? clauses)
             #`(%check-and-make-options #,(given-or 'role #'#f) #,(given-or 'minor #'#f) #,(given-or 'problem #'#f)
                                        #,(given-or 'count #'#f) #,(given-or 'minor-count #'0))
             (syntax-case (car clauses) ()
               [(name e)
                (memq (syntax->datum #'name) '(role minor problem count minor-count))
                (begin
                  (when (assq (syntax->datum #'name) given)
                    (syntax-violation 'syntax-tree:node-options "clause given twice" x (car clauses)))
                  (loop (cdr clauses) (cons (cons (syntax->datum #'name) #'e) given)))]
               [_ (invalid (car clauses))])))])))

(define %no-options (make-%options #f #f #f #f 0))

(define (%nodes? v) (and (list? v) (for-all node? v)))

(define make-node
  (case-lambda
    [(kind start end children) (make-node kind start end children %no-options)]
    [(kind start end children options)
     (define who 'syntax-tree:make-node)
     (unless (and (string? kind) (for-all (lambda (c) (not (char=? c #\newline))) (string->list kind)))
       (assertion-violation who "not a string of one line" kind))
     (unless (and (fixnum? start) (fx>= start 0)) (assertion-violation who "not a position" start))
     (unless (and (fixnum? end) (fx>= end start)) (assertion-violation who "not a position at or after the start" end))
     (unless (or (procedure? children) (%nodes? children))
       (assertion-violation who "neither a list of nodes nor a procedure" children))
     (unless (%options? options) (assertion-violation who "not node options" options))
     (%make-node kind start end children options)]))

(define (node-role n) (%options-role (%node-options n)))
(define (node-minor? n) (%options-minor? (%node-options n)))
(define (node-problem n) (%options-problem (%node-options n)))

(define (%count-of n counted given)
  (let ([children (%node-children n)]) (if (list? children) (counted children) (given (%node-options n)))))

(define (node-count n) (%count-of n length %options-count))

(define (node-minor-count n)
  (%count-of n (lambda (children) (length (filter node-minor? children))) %options-minor-count))

(define-record-type %reading
  (sealed #t)
  (fields (mutable waiters)))

;; Two tasks may need one branch at once, as a viewer's own and a key's
;; do. A call that raises or is cancelled answers nobody, so the next
;; task to come, or one that waited, calls again.
(define (%read-children! n ask)
  (let ([r (make-%reading '())])
    (define (end! children)
      (%node-children-set! n children)
      (for-each (lambda (resume) (resume void)) (%reading-waiters r)))
    (%node-children-set! n r)
    (let ([children (guard (c [(not (warning-only? c)) (end! ask) (raise c)])
                      (let ([children (ask)])
                        (unless (%nodes? children)
                          (assertion-violation 'syntax-tree:node-children "the procedure returned what is not a list of nodes" children))
                        children))])
      (end! children)
      children)))

(define (node-children n)
  (let ([children (%node-children n)])
    (cond
      [(list? children) children]
      [(procedure? children) (%read-children! n children)]
      [else
       (suspend (lambda (resume) (%reading-waiters-set! children (cons resume (%reading-waiters children)))))
       (node-children n)])))

(define (node-children-read? n) (list? (%node-children n)))

;; A node that starts at a bare position is the one the next key types
;; into, or deletes, so it comes before the one that ends there. One with
;; no text, such as a missing bracket, comes last.
(define (%child-at children position)
  (let loop ([children children] [ending #f] [empty #f])
    (if (or (null? children) (fx> (node-start (car children)) position))
        (or ending empty)
        (let* ([c (car children)] [end (node-end c)])
          (cond
            [(fx< position end) c]
            [(fx< end position) (loop (cdr children) ending empty)]
            [(fx= (node-start c) end) (loop (cdr children) ending c)]
            [else (loop (cdr children) c empty)])))))

(define (%child-holding children start end)
  (find (lambda (c) (and (fx<= (node-start c) start) (fx<= end (node-end c)))) children))

(define path
  (case-lambda
    [(node start end) (path node start end node-children)]
    [(node start end children-of)
     (define who 'syntax-tree:path)
     (unless (node? node) (assertion-violation who "not a node" node))
     (unless (and (fixnum? start) (fx>= start 0)) (assertion-violation who "not a position" start))
     (unless (and (fixnum? end) (fx>= end start)) (assertion-violation who "not a position at or after the start" end))
     (unless (procedure? children-of) (assertion-violation who "not a procedure" children-of))
     (let loop ([n node])
       (let* ([children (children-of n)] [c (if (fx= start end) (%child-at children start) (%child-holding children start end))])
         (cons n (if c (loop c) '()))))]))

(define-record-type (%source %make-source source?)
  (sealed #t)
  (fields (immutable title source-title) ask))

(define (make-source title ask)
  (unless (string? title) (assertion-violation 'syntax-tree:make-source "not a title" title))
  (unless (procedure? ask) (assertion-violation 'syntax-tree:make-source "not a procedure" ask))
  (%make-source title ask))

(hooks:define-hook sources
  "Called with a buffer, current, often, so an entry must be quick and must not pause: returns a source of the buffer's syntax tree, made with syntax-tree:make-source, the same one at each call; a sentence that says why it has none for this buffer; or #f. The first entry's source is a viewer's first choice.")

(hooks:define-hook changed
  "Called with a buffer whose sources changed, or whose trees did with no edit, by the plugin that supplies them.")

(define (%check-live who b)
  (unless (and (buffers:buffer? b) (buffers:live? b)) (assertion-violation who "not a live buffer" b)))

(define (%answers b)
  (buffers:with-buffer b
    (map (lambda (entry)
           (let ([answer (entry b)])
             (unless (or (not answer) (source? answer) (string? answer))
               (assertion-violation 'syntax-tree:sources "an entry returned neither a source, a sentence nor #f" answer))
             answer))
         (hooks:entries sources))))

(define (sources-of b)
  (%check-live 'syntax-tree:sources-of b)
  (filter source? (%answers b)))

(define (why-none b)
  (%check-live 'syntax-tree:why-none b)
  (find string? (%answers b)))

(define (ask source b position)
  (define who 'syntax-tree:ask)
  (unless (source? source) (assertion-violation who "not a source" source))
  (%check-live who b)
  (unless (and (fixnum? position) (fx>= position 0)) (assertion-violation who "not a position" position))
  (let ([answer (buffers:with-buffer b ((%source-ask source) b position))])
    (unless (or (not answer) (node? answer))
      (assertion-violation who "the source returned neither a node nor #f" answer))
    answer))

(record-writer (record-type-descriptor %node)
  (lambda (n p wr) (format p "#<syntax node ~a ~a-~a>" (node-kind n) (node-start n) (node-end n))))

(record-writer (record-type-descriptor %source)
  (lambda (s p wr) (format p "#<syntax tree source ~a>" (source-title s))))
