#!tuna
(import (buffers) (options) (layout) (layout-tabs) (layout-split) (document) (views))

(define (%panel name title)
  (or (buffers:find name)
      (let ([b (buffers:make name (string-append title "\n"))])
        (buffers:with-buffer b (options:set-local! layout:view-title title))
        b)))

(define (files) (%panel " *Files*" "Files"))
(define (outline) (%panel " *Symbols*" "Symbols"))
(define (notes) (%panel " *Notes*" "Notes"))

(define (tabs)
  (let ([bar (layout-tabs:side-tabs (layout:direction left) 50)]) (if bar (layout-tabs:tabs bar) '())))

(define (%atoms part)
  (if (document:atom? part) (list part) (apply append (map %atoms (layout:parts part)))))

(define (panels)
  (map (lambda (tab)
         (list (document:node-attribute tab 'title #f) (document:node-attribute tab 'icon #f)
               (map (lambda (atom)
                      (let ([name (layout:part-title atom)]) (if (layout-split:collapsed? atom) (list name) name)))
                    (%atoms tab))))
       (tabs)))

(define (view b)
  (find (lambda (v) (eq? (views:buffer v) b)) (map layout:part-view (apply append (map %atoms (tabs))))))

(define (attribute b key) (document:node-attribute (layout:view-node (view b)) key #f))
