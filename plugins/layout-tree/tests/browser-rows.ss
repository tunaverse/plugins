#!tuna
(import (tuna) (test) (test-browser) (test-runner) (cdp) (cdp page) (layout) (layout-split) (views) (layout-tabs-test parts) (layout-tree) (buffers) (document) (faces))

(buffers:make "*scratch*" "")

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(buffers:define-layer covering)

(define tree (layout-tree:buffer))

(define (applied) (test-browser:wait-for-applied page))

(define (rows) (test-browser:call (lambda () (page-query page ".layout-tree-row"))))

(define (lines) (test-browser:call (lambda () (page-query page ".ui-tree-row"))))

(define (box element) (test-browser:call (lambda () (element-box element))))

(define (geometry)
  (map (lambda (line row)
         (let ([l (box line)] [r (box row)])
           (list (exact (rectangle-height l))
                 (- (+ (rectangle-x l) (rectangle-width l)) (+ (rectangle-x r) (rectangle-width r))))))
       (lines) (rows)))

(test "a span covering the tree's rows, as flash's backdrop or a preview's highlight does, leaves every row its height and its columns at the line's end"
  (layout-tree:show)
  (applied)
  (let ([before (geometry)] [layer (buffers:layer tree covering)] [value (list (cons 'face faces:highlight))])
    (check (pair? before))
    (buffers:add-span! layer 0 (document:length (buffers:document tree)) value)
    (applied)
    (check-equal? before (geometry))
    (buffers:remove-span! layer value)
    (applied)
    (check-equal? before (geometry))))

(define (widths class) (test-browser:call (lambda () (map (lambda (e) (rectangle-width (element-box e))) (page-query page class)))))

(define (in-columns n)
  (layout-tabs-test/parts:set-screen!
    (layout-split:container '()
      (layout:region `((depth . 50) (size columns ,n) (unsplittable . #t) (dedicated . #t)) (layout-tabs-test/parts:atom (views:make tree)))
      (layout-tabs-test/parts:yours (layout-tabs-test/parts:atom (views:make (buffers:find "*scratch*"))))))
  (applied)
  (map widths '(".layout-tree-title" ".layout-tree-badge" ".layout-tree-columns")))

(test "in a view too narrow for a row, its badges and columns are cut and its title is whole"
  (let* ([wide (in-columns 80)] [narrow (in-columns 21)])
    (check-equal? (car wide) (car narrow))
    (check (exists < (cadr narrow) (cadr wide)))
    (check (exists < (caddr narrow) (caddr wide)))))
