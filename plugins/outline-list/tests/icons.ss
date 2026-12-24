#!tuna
(import (tuna) (test) (test-user) (haml) (modes) (buffers) (layout) (tables) (icons) (faces) (codicons) (lucide) (outline) (outline-list) (outline-test toy))

(define cart (buffers:make "cart.toy" "class Cart\n  method total\nplant fern\ntree oak\n"))
(modes:set-major-mode outline-test/toy:mode cart)

(define (drawn)
  (map (lambda (e)
         (let ([icons (test-user:elements e "outline-list-icon")])
           (list (test-user:element-text (car (test-user:elements e "outline-list-name")))
                 (and (pair? icons) (test-user:element-attribute (car (test-user:elements-with (car icons) "data-icon")) "data-icon"))
                 (and (pair? icons) (test-user:element-attribute (car icons) "data-face")))))
       (test-user:elements (test-user:screen) "ui-tree-row")))

(test "a row draws its kind's icon in the kind's face, and nothing for a kind that names none, that no set draws or that is not known"
  (layout:switch-to-buffer cart)
  (tables:set! outline:kinds 'plant (outline:make-kind "Plants" faces:type 'no-set-draws-this))
  (outline-list:show)
  (test-user:settle)
  (check-equal? '(("Cart" "symbol-class" "type") ("total" "symbol-method" "function.method") ("fern" #f #f) ("oak" #f #f)) (drawn))
  (tables:set! outline:kinds 'plant (outline:make-kind "Plants" faces:type 'symbol-field))
  (test-user:settle)
  (check-equal? '("fern" "symbol-field" "type") (caddr (drawn))))

(test "both icon sets draw the icon of every kind"
  (for-each
    (lambda (set)
      (tables:set! icons:ranks set 1)
      (check-equal? '()
        (filter values
          (map (lambda (e)
                 (let* ([icon (outline:kind-icon (cdr e))] [drawn (and icon (cadr (html->sxml (icons:icon icon))))])
                   (and icon (not (equal? (symbol->string set) (test-user:element-attribute drawn "data-icon-set"))) icon)))
               (tables:entries outline:kinds))))
      (tables:remove! icons:ranks set))
    (list codicons:codicons lucide:lucide)))
