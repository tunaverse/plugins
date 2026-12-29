#!tuna
(plugin (database facts))
(import (buffers) (document) (views) (haml))

;; Facts in columns. Each row is a line of text with tabs between its
;; cells, which CSS puts in columns; tracks says how wide those are, as CSS
;; has it.
(define (%draw-facts node view)
  (haml (:div.database-facts ([data-marked (document:node-attribute node 'marked #f)] [style "--database-fact-columns:" (document:node-attribute node 'tracks)]) (views:draw-children view node))))
(define (%draw-fact node view)
  (haml (:div.database-fact ([aria-current (let ([p (views:point view)]) (and (fx<= (document:node-start node) p) (fx< p (document:node-end node)) "true"))]
                             [class (and (document:node-attribute node 'head #f) "database-fact-head")] [data-slow (and (document:node-attribute node 'slow #f) "")]) (views:draw-children view node))))
(define (%draw-cell node view) (haml (:span ([data-align (document:node-attribute node 'align #f)] [data-label (document:node-attribute node 'label #f)] [style (let ([depth (document:node-attribute node 'depth #f)]) (and depth (string-append "--database-depth:" (number->string depth))))] [class (document:node-attribute node 'class #f)]) (views:draw-children view node))))

(buffers:define-kind %facts (content nodes) (whole) (draw %draw-facts))
(buffers:define-kind %fact (draw %draw-fact))
(buffers:define-kind %cell (inline) (draw %draw-cell))

(define (facts attributes . rows) (apply %facts attributes rows))
(define (cell attributes . contents) (apply %cell attributes contents))

(define (row key cells) (%row (list (cons 'key key)) cells))
(define (%row attributes cells) (apply %fact attributes (append (let loop ([cells cells]) (if (null? (cdr cells)) cells (cons* (car cells) "\t" (loop (cdr cells))))) (list "\n"))))
(define (plain text) (%cell '() text))
(define (right text) (%cell '((align . "end")) text))
;; A text in a list stands at its column's end.
(define (head . texts) (apply %fact '((key . head) (head . #t)) (let loop ([texts texts]) (let ([cell (if (pair? (car texts)) (right (caar texts)) (plain (car texts)))]) (if (null? (cdr texts)) (list cell "\n") (cons* cell "\t" (loop (cdr texts))))))))

(define (row-with attributes key cells) (%row (cons (cons 'key key) attributes) cells))
