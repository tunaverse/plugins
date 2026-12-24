#!tuna
(plugin (syntax-tree-panel-test panel))
(import (test-runner) (test-user) (buffers) (document) (views) (layout) (layout-tabs) (syntax-tree-panel) (syntax-tree-panel-test toy))

(define user (layout:selected-view))

(define %place
  (layout-tabs:display-in-side-tabs (layout:direction left) 50 '(columns 30) '((unsplittable . #t) (dedicated . #t))
    `((strip . ,(layout-tabs:strip left)) (labels . ,(layout-tabs:labels icon)) (collapsible . #t))))

(define %panel #f)

;; The panel is a side tab that keeps its place while it is collapsed.
(define (view)
  (unless %panel (set! %panel (layout:display-buffer (syntax-tree-panel:buffer) %place)))
  %panel)

(define (collapse! on?) (layout-tabs:set-collapsed! (layout-tabs:side-tabs (layout:direction left)) on?))

(define (%part row class)
  (let ([es (test-user:elements row class)]) (and (pair? es) (test-user:element-text (car es)))))

(define (label row) (%part row "ui-tree-label"))

;; A row as a line: > on the row at point, a dot a level, - on an open
;; branch and + on a closed one, the role, the kind, the code.
(define (%line row)
  (string-append
    (if (equal? "true" (test-user:element-attribute row "aria-current")) ">" " ")
    (make-string (- (string->number (test-user:element-attribute row "aria-level")) 1) #\.)
    (let ([open (test-user:element-attribute row "aria-expanded")])
      (cond [(equal? open "true") "- "] [(equal? open "false") "+ "] [else ""]))
    (let ([role (%part row "syntax-tree-panel-role")]) (if role (string-append role ": ") ""))
    (label row)
    (let ([text (%part row "syntax-tree-panel-text")]) (if text (string-append " " text) ""))))

(define (elements) (test-user:elements (test-user:screen) "ui-tree-row"))

(define (rows) (map %line (elements)))

(define (element text) (find (lambda (e) (string=? text (label e))) (elements)))

(define (wait-for expected)
  (test-runner:wait-until (lambda () (test-user:settle) (equal? expected (rows))) rows))

(define (move! v text) (views:set-point! v (syntax-tree-panel-test/toy:position (views:buffer v) text)))

;; Puts point in the panel on the first row below point, or the first of
;; all, whose line, but for its mark, is the text given.
(define (go-to-row! text)
  (let ([index (let loop ([rows (rows)] [i 0])
                 (cond
                   [(null? rows) (assertion-violation 'go-to-row! "no such row" text)]
                   [(string=? text (let ([r (car rows)]) (substring r 1 (string-length r)))) i]
                   [else (loop (cdr rows) (+ i 1))]))])
    (layout:select! (view))
    (views:set-point! (view) (+ 2 (document:line-start (buffers:document (syntax-tree-panel:buffer)) (+ index 1))))
    (test-user:settle)))
