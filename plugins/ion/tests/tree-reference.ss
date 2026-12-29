#!tuna
(import (tuna) (test) (test-runner) (options) (files) (auto-mode) (buffers) (document) (lsp) (syntax-tree) (ion))

;; Ion's own server, over its own examples: every node must begin with the
;; text the server gave it, hold its children, and end where they allow.
(define program (getenv "ION_PROGRAM"))
(define folder (getenv "ION_FILES"))
(unless (and program folder (path-absolute? program) (file-regular? program) (file-directory? folder))
  (test-runner:skip-file "set ION_PROGRAM to the absolute path of an ion program and ION_FILES to a folder of .ion files"))

(options:set! ion:program (list program))

(define (files-under path)
  (cond
    [(file-directory? path)
     (apply append (map (lambda (name) (files-under (string-append path "/" name))) (list-sort string<? (directory-list path))))]
    [(and (file-regular? path) (string=? "ion" (path-extension path))) (list path)]
    [else '()]))

(define closers '((#\( . #\)) (#\[ . #\]) (#\{ . #\}) (#\" . #\") (#\' . #\')))

;; The lexer reads the whole of a double-quoted string, its interpolations
;; included, as one string, so inside one a node the server cut has no
;; closing bracket or quote to be found.
(define (ends-at-last-child-or-line? doc n)
  (let ([children (syntax-tree:node-children n)] [end (syntax-tree:node-end n)] [line (document:line doc (syntax-tree:node-start n))])
    (or (and (pair? children) (= end (syntax-tree:node-end (car (last-pair children)))))
        (= end (if (< line (document:line doc (document:length doc))) (- (document:line-start doc (+ line 1)) 1) (- (document:length doc) 1))))))

(define (faults b n interpolated?)
  (let* ([doc (buffers:document b)] [text (document:text doc (syntax-tree:node-start n) (syntax-tree:node-end n))] [children (syntax-tree:node-children n)]
         [interpolated? (or interpolated? (string=? "Template" (syntax-tree:node-kind n)))]
         [first (and (> (string-length text) 0) (string-ref text (if (and (char=? #\# (string-ref text 0)) (> (string-length text) 1)) 1 0)))])
    (append
      (if (string=? text "") (list (list 'empty n)) '())
      (if (for-all (lambda (c) (<= (syntax-tree:node-start n) (syntax-tree:node-start c) (syntax-tree:node-end c) (syntax-tree:node-end n))) children)
          '()
          (list (list 'outside n)))
      (let ([closer (and (not (string=? "Statement" (syntax-tree:node-kind n))) (not (string=? "Word" (syntax-tree:node-kind n))) (assv first closers))])
        (if (and closer (not (char=? (cdr closer) (string-ref text (- (string-length text) 1))))
                 (not (and interpolated? (ends-at-last-child-or-line? doc n))))
            (list (list 'open text))
            '()))
      (apply append (map (lambda (c) (faults b c interpolated?)) children)))))

(define nodes 0)
(define (count n) (set! nodes (+ nodes 1)) (for-each count (syntax-tree:node-children n)))

(test "every node of every statement of the examples is where its text is; one the server cut inside a double-quoted string ends at its last child or its line"
  (check-equal? '()
    (apply append
      (map (lambda (path)
             (let* ([b (files:visit path)] [doc (buffers:document b)])
               (lsp:attach! b ion:server)
               (test-runner:wait-until (lambda () (pair? (syntax-tree:sources-of b))))
               (let ([source (car (syntax-tree:sources-of b))])
                 (let loop ([line 1] [last #f] [acc '()])
                   (if (= line (document:line doc (document:length doc)))
                       acc
                       (let ([form (syntax-tree:ask source b (max 1 (document:line-start doc line)))])
                         (if (or (not form) (eqv? last (syntax-tree:node-start form)))
                             (loop (+ line 1) last acc)
                             (begin
                               (count form)
                               (loop (+ line 1) (syntax-tree:node-start form) (append (faults b form #f) acc))))))))))
           (files-under folder))))
  (check (> nodes 1000)))
