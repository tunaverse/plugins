#!tuna
(plugin file-tree-test)
(import (test-runner) (test-user) (eval-test caught-reports) (files-test) (files-test trash) (options) (hooks) (files) (layout) (views) (buffers) (document) (ui)
        (file-watch) (file-tree))

(define expand files-test:expand)

(define (make! . paths)
  (for-each
    (lambda (path)
      (let* ([full (expand path)] [folder? (char=? (string-ref path (- (string-length path) 1)) #\/)]
             [full (if folder? (substring full 0 (- (string-length full) 1)) full)])
        (let above ([folder (if folder? full (path-parent full))])
          (unless (file-exists? folder)
            (above (path-parent folder))
            (mkdir folder)))
        (unless folder? (files-test:write-text! path (string-append (path-last path) "\n")))))
    paths))

;; A link is deleted, not followed, which would delete what it leads to.
(define (delete! path)
  (let delete ([path (expand path)])
    (if (file-directory? path #f)
        (begin (for-each (lambda (n) (delete (string-append path "/" n))) (directory-list path)) (delete-directory path))
        (delete-file path))))

(define (view) (layout:selected-view))

(define (shown-buffer) (views:buffer (view)))

(define (quiet!)
  (test-user:settle)
  (when (exists (lambda (t) (memq (task-state t) '(queued woken))) (live-tasks))
    (quiet!)))

(define (short path) (files:abbreviated-path path))

(define (rows b) (map ui:tree-row-key (ui:tree-rows b)))

(define (labels b)
  (let ([p (open-string-input-port (document:text (buffers:document b)))])
    (let loop ([acc '()]) (let ([line (get-line p)]) (if (eof-object? line) (reverse acc) (loop (cons line acc)))))))

(define (shown b) (map short (rows b)))

(define (open-folders b) (map (lambda (row) (short (ui:tree-row-key row))) (ui:tree-expanded-rows b)))

(define (marked b char) (map (lambda (row) (short (ui:tree-row-key row))) (ui:tree-marked-rows b char)))

(define at
  (case-lambda
    [() (at (view))]
    [(v) (let ([row (ui:tree-row-at v)]) (and row (short (ui:tree-row-key row))))]))

(define (wait-shown b expected) (test-runner:wait-for-value expected (lambda () (shown b))) (quiet!))

(define (wait-at path) (test-runner:wait-for-value path at) (quiet!))

(define (wait-visiting path)
  (test-runner:wait-for-value path
    (lambda () (let ([p (files:path (shown-buffer))]) (and p (short p)))))
  (quiet!))

(define (plant! name roots expected)
  (let ([b (file-tree:buffer name)])
    (buffers:with-buffer b (options:set-local! file-tree:roots roots))
    (views:set-buffer! (view) b)
    (wait-shown b expected)
    b))

(define (label-start b path)
  (let ([doc (buffers:document b)] [key (expand path)])
    (let loop ([p 0])
      (let ([t (document:token doc p)])
        (cond
          [(eof-object? t) (assertion-violation 'file-tree-test:label-start "no row" path)]
          [(and (document:node? t) (equal? key (document:node-attribute t 'key #f))) (+ p 1)]
          [else (loop (+ p 1))])))))

(define go!
  (case-lambda
    [(path) (go! (view) path)]
    [(v path) (views:set-point! v (label-start (views:buffer v) path))]))

(define (open! b path expected)
  (ui:expand-tree-row! b (expand path))
  (wait-shown b expected))

(define (visit! path)
  (layout:switch-to-buffer (files:visit (expand path)))
  (quiet!))

(define (press! keys) (test-user:press! keys) (quiet!))

(define (said-after keys)
  (files-test:take-said!)
  (press! keys)
  (let ([said '()])
    (test-runner:wait-until (lambda () (set! said (append said (files-test:take-said!))) (pair? said)))
    (quiet!)
    (append said (files-test:take-said!))))

(define (faded)
  (test-user:settle)
  (map test-user:element-text
       (filter (lambda (e) (pair? (test-user:elements e "ui-tree-label"))) (test-user:elements (test-user:screen) "file-tree-cut"))))

(define (messages thunk)
  (map (lambda (c) (if (message-condition? c) (condition-message c) c)) (eval-test/caught-reports:during thunk)))

(define (awaited-messages n thunk)
  (map (lambda (c) (if (message-condition? c) (condition-message c) c)) (eval-test/caught-reports:awaited n thunk)))

(define (row-element path)
  (let ([label (path-last path)])
    (find (lambda (e) (equal? label (test-user:element-text (car (test-user:elements e "ui-tree-label")))))
          (test-user:elements (test-user:screen) "ui-tree-row"))))

(define click!
  (case-lambda
    [(path) (click! path "<mouse-1>")]
    [(path key)
     (test-user:settle)
     (test-user:click-element! (car (test-user:elements (row-element path) "ui-tree-row-content")) key)
     (quiet!)]))

(options:set! file-watch:delay 0.01)
