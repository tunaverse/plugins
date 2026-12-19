(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (layout-tree) (views) (buffers) (document) (ui))

(define a (or (buffers:find "a.txt") (buffers:make "a.txt" "a\n")))

(define side (buffers:make " *side*" "side\n"))

(define (heading-title tree section)
  (let* ([doc (buffers:document tree)] [heading (document:token doc (+ (document:node-start section) 1))]
         [row (document:token doc (+ (document:node-start heading) 1))])
    (document:text doc (+ (document:node-start row) 1) (- (document:node-end row) 1))))

(define (outline tree)
  (let walk ([sections (ui:top-sections tree)])
    (map (lambda (s) (cons (heading-title tree s) (walk (ui:section-children s)))) sections)))

(define (titles tree)
  (let flat ([o (outline tree)])
    (if (null? o) '() (cons (caar o) (append (flat (cdar o)) (flat (cdr o)))))))

(test "the windows tree holds the user's region alone, beside the full tree, each in its own buffer"
  (layout:switch-to-buffer a)
  ((layout-split:display-at-side (layout:direction left) 50 '(columns 20)) side)
  (let ([full (layout-tree:buffer)] [windows (layout-tree:buffer layout-tree:windows)])
    (check (not (eq? full windows)))
    (check (eq? windows (layout-tree:buffer layout-tree:windows)))
    (check (and (layout-tree:buffer? full) (layout-tree:buffer? windows)))
    (check (eq? (document:node-start (layout:region-of (layout:find-view a)))
                (document:node-start (layout-split:user-region))))
    (layout:display-buffer windows layout:display-in-other-view)
    (test-user:settle)
    (check (member "a.txt" (titles windows)))
    (check (not (member " *side*" (titles windows))))
    (layout:display-buffer full layout:display-in-other-view)
    (test-user:settle)
    (check (member " *side*" (titles full)))
    (check-equal? "Screen" (car (titles full)))))

(test "a tree whose chooser finds no node is empty"
  (let ([empty (layout-tree:buffer (lambda () #f))])
    (layout:display-buffer empty layout:display-in-other-view)
    (test-user:settle)
    (check-equal? '() (outline empty))))
