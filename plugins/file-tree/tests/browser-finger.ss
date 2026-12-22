(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (design-tokens) (options) (views) (layout) (files) (files-test) (ui) (file-tree) (file-tree-test))

(define names (map (lambda (n) (format "~~/app/f~a.txt" n)) (iota 100)))
(apply file-tree-test:make! "~/app/to/" names)

(options:set! file-tree:roots '("~/app"))
(define tree (file-tree:buffer))
(layout:switch-to-buffer tree)
(define view (layout:selected-view))

;; No mouse event is sent to this page: Chromium answers no touch after
;; a wheel made through the same session.
(define page (test-browser:open (page-options [width 390] [height 844])))
(file-tree-test:wait-shown tree (cons* "~/app" "~/app/to" names))
(test-browser:wait-for-applied page)

(define (call method parameters) (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(call "Emulation.setTouchEmulationEnabled" (list (cons "enabled" #t) (cons "maxTouchPoints" 5)))

(define (touch! type . at)
  (call "Input.dispatchTouchEvent"
    (list (cons "type" type)
          (cons "touchPoints" (list->vector (map (lambda (p) (list (cons "x" (inexact (car p))) (cons "y" (inexact (cdr p))) (cons "id" 1))) at))))))

(define (row n) (list-ref (test-browser:call (lambda () (page-query page ".ui-tree-row"))) n))
(define (middle-of n)
  (let ([r (test-browser:call (lambda () (element-box (row n))))])
    (cons (+ (rectangle-x r) (/ (rectangle-width r) 2)) (+ (rectangle-y r) (/ (rectangle-height r) 2)))))
(define (top) (cdr (middle-of 0)))

(test "a finger's tap on a folder opens it, and on a file shows the file"
  (touch! "touchStart" (middle-of 1))
  (touch! "touchEnd")
  (test-runner:wait-for-value '("~/app" "~/app/to") (lambda () (file-tree-test:open-folders tree)))
  (file-tree-test:quiet!)
  (test-browser:wait-for-applied page)
  (touch! "touchStart" (middle-of 3))
  (touch! "touchEnd")
  (test-runner:wait-until (lambda () (files:buffer-visiting (files-test:expand "~/app/f1.txt")))))

(test "a finger that moves over the rows scrolls them, and drags, marks and opens nothing"
  (layout:select! view)
  (views:set-buffer! view tree)
  (views:set-point! view (file-tree-test:label-start tree "~/app/f16.txt"))
  (file-tree-test:quiet!)
  (test-browser:wait-for-applied page)
  (let* ([before (top)] [at (middle-of 12)] [point (views:point view)])
    (touch! "touchStart" at)
    (do ([i 1 (+ i 1)]) ((> i 10)) (touch! "touchMove" (cons (car at) (- (cdr at) (* i 20)))))
    (test-runner:wait-until (lambda () (< (top) (- before 100))))
    (touch! "touchEnd")
    (file-tree-test:quiet!)
    (test-browser:wait-for-applied page)
    (check-equal? '(0 #t) (list (length (test-browser:call (lambda () (page-query page "[data-ui-drop]")))) (eq? tree (views:buffer view))))
    (check-equal? point (views:point view))))
