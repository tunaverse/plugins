#!tuna
(plugin layout-tree-test)
(import (buffers) (document) (views) (layout) (ui) (test-user) (ui-test forest))

(define (view tree) (layout:find-view tree))

(define (row-elements tree)
  (let* ([id (number->string (views:id (view tree)))]
         [drawn (find (lambda (e) (equal? id (test-user:element-attribute e "data-view"))) (test-user:elements (test-user:screen) "view"))])
    (if drawn (test-user:elements drawn "ui-tree-row") '())))

(define (title row-element) (test-user:element-text (car (test-user:elements row-element "layout-tree-title"))))

;; The rows drawn, each a list of its title and those below it.
(define (outline tree)
  (define (level e) (string->number (test-user:element-attribute e "aria-level")))
  (let read ([es (row-elements tree)] [depth 1] [found '()] [return (lambda (found rest) found)])
    (if (or (null? es) (< (level (car es)) depth))
        (return (reverse found) es)
        (read (cdr es) (+ depth 1) '()
          (lambda (below rest) (read rest depth (cons (cons (title (car es)) below) found) return))))))

(define (titles tree) (map title (row-elements tree)))

(define (%lines text)
  (let loop ([chars (string->list text)] [line '()] [lines '()])
    (cond
      [(null? chars) (reverse lines)]
      [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) lines))]
      [else (loop (cdr chars) (cons (car chars) line) lines)])))

(define (key tree title)
  (cond
    [(assoc title (map cons (%lines (document:text (buffers:document tree))) (map ui:tree-row-key (ui:tree-rows tree)))) => cdr]
    [else #f]))

(define (title-at tree-view)
  (let ([tree (views:buffer tree-view)] [at (ui-test/forest:at tree-view)])
    (exists (lambda (line row) (and (equal? at (ui:tree-row-key row)) line))
            (%lines (document:text (buffers:document tree))) (ui:tree-rows tree))))

(define (point-to! tree-view title) (ui-test/forest:go! tree-view (key (views:buffer tree-view) title)))

(define (open? tree title)
  (let ([key (key tree title)]) (and (exists (lambda (row) (equal? key (ui:tree-row-key row))) (ui:tree-expanded-rows tree)) #t)))

(define (close! tree title) (ui:collapse-tree-row! tree (key tree title)))

(define (open! tree title) (ui:expand-tree-row! tree (key tree title)))
