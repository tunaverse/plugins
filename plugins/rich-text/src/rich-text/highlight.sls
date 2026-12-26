(library (rich-text highlight)
  (export make-highlight)
  (import (chezscheme) (document))

  (define (block-span doc block)
    (let ([language (document:node-attribute block 'language #f)] [unit (document:unit characters)])
      (and (string? language)
           (let ([a (document:offset doc (document:node-start block) unit)] [e (document:offset doc (document:node-end block) unit)])
             (and (fx< a e) (list a e (list (cons 'language language))))))))

  ;; The ranges are of the text as last drawn, which may have been longer.
  (define (blocks-in doc ranges)
    (let ([found (make-eqv-hashtable)] [size (document:length doc)])
      (define (walk! node from to)
        (cond
          [(document:atom? node)]
          [(eq? (document:node-kind node) 'rich-text:code-block) (hashtable-set! found (document:node-start node) node)]
          [else
           (document:for-each-child node from to
             (lambda (child at) (when (document:node? child) (walk! child from to))))]))
      (when (and (fx> size 0) (document:node? (document:token doc 0)))
        (for-each
          (lambda (range)
            (let ([from (fxmin (car range) size)] [to (fxmin (cdr range) size)])
              (when (fx< from to) (walk! (document:token doc 0) from to))))
          ranges))
      (vector->list (hashtable-values found))))

  (define (make-highlight)
    (lambda (doc ranges edits)
      (values (list '#() (list->vector (list-sort (lambda (a b) (fx< (car a) (car b))) (filter values (map (lambda (b) (block-span doc b)) (blocks-in doc ranges))))))
              #f))))
