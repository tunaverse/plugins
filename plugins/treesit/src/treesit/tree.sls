(library (treesit tree)
  (export serve)
  (import (chezscheme) (document) (treesit highlight) (tree-sitter))

  (define-record-type parse (sealed #t) (fields file doc source tree))

  (define-syntax with-children
    (syntax-rules ()
      [(_ cursor default body)
       (if (tree-cursor-goto-first-child! cursor)
           (let ([v body]) (tree-cursor-goto-parent! cursor) v)
           default)]))

  ;; What proc returns for each child of the cursor's node, in order.
  (define (map-children proc cursor)
    (with-children cursor '()
      (let loop ([acc '()])
        (let ([acc (cons (proc cursor) acc)])
          (if (tree-cursor-goto-next-sibling! cursor) (loop acc) (reverse acc))))))

  (define (minor? cursor)
    (let ([n (tree-cursor-node cursor)])
      (not (or (node-named? n) (node-missing? n) (tree-cursor-field-id cursor)))))

  (define (minor-count cursor)
    (let ([n (tree-cursor-node cursor)])
      (if (fx= (node-child-count n) (node-named-child-count n))
          0
          (length (filter values (map-children minor? cursor))))))

  ;; A node that holds no text has no character of its own to be found
  ;; by, and one at the text's end none after it.
  (define (place p byte-start byte-end)
    (let* ([doc (parse-doc p)] [unit (document:unit characters)] [source (parse-source p)]
           [from (byte->char source byte-start)] [to (byte->char source byte-end)]
           [start (if (fx< from (document:offset doc (document:length doc) unit))
                      (fx- (document:position doc (fx+ from 1) unit) 1)
                      (document:position doc from unit))])
      (values start (if (fx= from to) start (document:position doc to unit)))))

  ;; The children of each node that holds or touches the byte come with
  ;; it, so whichever of two that meet there is the one wanted, its rows
  ;; need no second question.
  (define (node-data p cursor byte)
    (let* ([n (tree-cursor-node cursor)] [count (node-child-count n)])
      (let-values ([(start end) (place p (node-start-byte n) (node-end-byte n))])
        (list (if (node-named? n) (node-type n) (query-string (node-type n))) start end
              (tree-cursor-field-name cursor) (minor? cursor)
              (cond [(node-missing? n) 'missing] [(node-error? n) 'error] [(node-has-error? n) 'inside] [else #f])
              count (minor-count cursor) (tree-cursor-descendant-index cursor)
              (if (or (fx= count 0) (and byte (fx<= (node-start-byte n) byte (node-end-byte n))))
                  (map-children (lambda (c) (node-data p c byte)) cursor)
                  #f)))))

  ;; Of the root's children that start at or before the byte, the last:
  ;; the one that holds it, or, between two, the one before. A token such
  ;; as the ; between two statements is no form.
  (define (form-index cursor byte)
    (with-children cursor #f
      (let loop ([found #f])
        (if (fx> (node-start-byte (tree-cursor-node cursor)) byte)
            found
            (let ([found (if (minor? cursor) found (tree-cursor-descendant-index cursor))])
              (if (tree-cursor-goto-next-sibling! cursor) (loop found) found))))))

  ;; A text no rule of the grammar fits has an error for its root, and no
  ;; forms of its own.
  (define (form-at p position)
    (let* ([doc (parse-doc p)] [byte (char->byte (parse-source p) (document:offset doc position (document:unit characters)))]
           [cursor (make-tree-cursor (tree-root-node (parse-tree p)))]
           [index (if (node-error? (tree-cursor-node cursor)) 0 (form-index cursor byte))])
      (and index
           (begin
             (tree-cursor-goto-descendant! cursor index)
             (node-data p cursor byte)))))

  (define (children-of p index)
    (let ([cursor (make-tree-cursor (tree-root-node (parse-tree p)))])
      (tree-cursor-goto-descendant! cursor index)
      (map-children (lambda (c) (node-data p c #f)) cursor)))

  (define (error-text c)
    (if (or (language-load-error? c) (language-version-error? c))
        (condition-message c)
        (call-with-string-output-port (lambda (out) (display-condition c out)))))

  ;; Answers (id file name doc question argument), the question form, at a
  ;; position, or children, of the node of an index, with (id . answer),
  ;; or (id failed . text). A document never changes, so the last one's
  ;; parse serves until another comes.
  (define (serve emit receive)
    (let loop ([held #f])
      (let-values ([(id file name doc question argument) (apply values (receive))])
        (let ([p (guard (c [(error? c) (emit (cons* id 'failed (error-text c))) #f])
                   (let ([p (if (and held (eq? doc (parse-doc held)) (string=? file (parse-file held)))
                                held
                                (let ([source (document-source doc)])
                                  (make-parse file doc source (parser-parse (make-parser (load-language file name)) (source-bytes source)))))])
                     (emit (cons id (case question [(form) (form-at p argument)] [(children) (children-of p argument)])))
                     p))])
          (loop (or p held)))))))
