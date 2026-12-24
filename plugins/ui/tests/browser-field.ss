#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (haml) (design-tokens) (editing) (layout) (layout-split) (views) (buffers) (document) (ui)
        (layout-split-test parts) (views-test box) (views-test settled))

(define page (test-browser:open (page-options [width 500] [height 600] [color-scheme (color-scheme light)])))

(views-test/settled:evaluate page views-test/settled:install-js)

(define b (buffers:make "*message*" ""))

(define (text) (document:text (buffers:document b)))

(advice-add! layout:draw-view-atom
  (lambda (draw-view-atom node view client)
    (if (and view (eq? b (views:buffer view)))
        (list (ui:draw-field (draw-view-atom node view client) (and (string=? "" (text)) "A message") (list (haml (:p.below "Below")))))
        (draw-view-atom node view client))))

;; A view no part shows goes at the end of its batch, so both are placed
;; as they are made.
(define-values (field file)
  (let ([field (views:make b)] [file (views:make (buffers:make "*file*" "text\n"))])
    (layout-split-test/parts:set-parts!
      (layout-split:container '((direction . column)) (layout-split-test/parts:atom field '(size . content)) (layout-split-test/parts:atom file)))
    (layout:select! file)
    (values field file)))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id field)))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))
(define (the selector) (car (query selector)))
(define (box e) (test-browser:call (lambda () (element-box e))))
(define (style e property) (test-browser:call (lambda () (element-style e property))))
(define (bottom r) (+ (rectangle-y r) (rectangle-height r)))
(define (caret) (test-browser:call (lambda () (views-test/box:caret page (views:id field)))))

(define line 20)

(test "an empty field is a line high and shows its placeholder where the text will start, with what stands below it"
  (settle!)
  (check-equal? line (exact (round (rectangle-height (box (the ".ui-field > .view"))))))
  (check-equal? "A message" (test-browser:call (lambda () (element-text (the ".ui-field-placeholder")))))
  (check (<= (bottom (box (the ".ui-field"))) (rectangle-y (box (the ".below"))))))

(test "a click in a field, on its placeholder or on its edge, selects its view, whose outline then has the focus colour"
  (define (edge) (style (the ".ui-field") "border-top-color"))
  (let ([unselected (edge)])
    (test-browser:click! page (the ".ui-field"))
    (settle!)
    (check (eq? field (layout:selected-view)))
    (check (not (equal? unselected (edge))))
    (layout:select! file)
    (settle!)
    (check-equal? unselected (edge))
    (let ([r (box (the ".ui-field"))])
      (test-browser:call (lambda () (element-hover! (the ".ui-field"))))
      (for-each
        (lambda (type)
          (test-browser:call
            (lambda ()
              (cdp-call (page-session page) "Input.dispatchMouseEvent"
                (list (cons "type" type) (cons "x" (+ (rectangle-x r) 40.0)) (cons "y" (+ (rectangle-y r) 2.0)) (cons "button" "left") (cons "clickCount" 1))))))
        '("mousePressed" "mouseReleased"))
      (settle!)
      (check (eq? field (layout:selected-view))))))

(test "typing takes the placeholder away, and the field grows with its lines and shows the cursor"
  (test-browser:type! page "a")
  (settle!)
  (check-equal? '() (query ".ui-field-placeholder"))
  (test-browser:press! page "RET")
  (test-browser:type! page "b")
  (settle!)
  (check-equal? (* 2 line) (exact (round (rectangle-height (box (the ".ui-field > .view"))))))
  (check (caret)))

(define (caret-inside?)
  (let ([c (caret)] [r (box (the ".ui-field > .view"))])
    (and c (<= (- (rectangle-y r) 1) (rectangle-y c)) (<= (bottom c) (+ (bottom r) 1)))))

(test "past ten lines the text scrolls inside the field, which keeps its height, and follows the cursor down and back up"
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 14))))
  (views:set-point! field 1)
  (settle!)
  (check-equal? '(200 #t) (list (exact (round (rectangle-height (box (the ".ui-field > .view"))))) (caret-inside?)))
  (test-browser:press! page "M->")
  (settle!)
  (check-equal? '(200 #t) (list (exact (round (rectangle-height (box (the ".ui-field > .view"))))) (caret-inside?)))
  (test-browser:press! page "M-<")
  (settle!)
  (check (caret-inside?)))

(test "under forced colours the field of the selected view differs from another's"
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (vector (list (cons "name" "forced-colors") (cons "value" "active"))))))))
  (let ([selected (style (the ".ui-field") "border-top-color")])
    (layout:select! file)
    (settle!)
    (check (not (equal? selected (style (the ".ui-field") "border-top-color"))))
    (check-equal? "solid" (style (the ".ui-field") "border-top-style"))))
