#!tuna
(plugin (ui-test forest))
(import (test-runner) (test-user) (layout) (views) (buffers) (document) (ui))

;; Rows a test changes, holds and reads the reads of. An item is a key; a
;; symbol before it makes it a branch, open or closed at first.
(define-record-type forest
  (fields items labels keymaps failing (mutable held) (mutable waiting) (mutable reads) (mutable running) (mutable overlapped?)))

(define (grow . below)
  (let ([f (make-forest (make-hashtable equal-hash equal?) (make-hashtable equal-hash equal?) (make-hashtable equal-hash equal?)
                        (make-hashtable equal-hash equal?) '() '() '() '() #f)])
    (for-each (lambda (b) (set-below! f (car b) (cdr b))) below)
    f))

(define (set-below! f key items) (hashtable-set! (forest-items f) key items))
(define (set-label! f key label) (hashtable-set! (forest-labels f) key label))
(define (set-keymap! f key keymap) (hashtable-set! (forest-keymaps f) key keymap))
(define (set-failing! f key condition) (hashtable-set! (forest-failing f) key condition))

(define (hold! f key) (forest-held-set! f (cons key (forest-held f))))

(define (held? f key) (and (assoc key (forest-waiting f)) #t))

(define (release-once! f key)
  (let ([w (assoc key (forest-waiting f))])
    (forest-waiting-set! f (remq w (forest-waiting f)))
    ((cdr w) void)
    (quiet!)))

(define (release! f key)
  (forest-held-set! f (remove key (forest-held f)))
  (release-once! f key))

(define (wait-held f key) (test-runner:wait-until (lambda () (held? f key))))

(define (reads f)
  (let ([keys (reverse (forest-reads f))])
    (forest-reads-set! f '())
    keys))

(define (row-of f item)
  (let* ([key (if (and (pair? item) (memq (car item) '(open closed))) (cdr item) item)]
         [label (hashtable-ref (forest-labels f) key (if (string? key) key (format "~a" key)))]
         [keymap (hashtable-ref (forest-keymaps f) key #f)])
    (cond
      [(eq? key item) (ui:tree-leaf key label keymap)]
      [(eq? (car item) 'open) (ui:tree-open-branch key label keymap)]
      [else (ui:tree-branch key label keymap)])))

(define (children f)
  (lambda (row)
    (let ([key (and row (ui:tree-row-key row))])
      (when (member key (forest-running f)) (forest-overlapped?-set! f #t))
      (forest-running-set! f (cons key (forest-running f)))
      (forest-reads-set! f (cons key (forest-reads f)))
      (let ([items (hashtable-ref (forest-items f) key '())])
        (when (member key (forest-held f))
          (suspend (lambda (resume) (forest-waiting-set! f (cons (cons key resume) (forest-waiting f))))))
        (forest-running-set! f (remove key (forest-running f)))
        (let ([c (hashtable-ref (forest-failing f) key #f)])
          (when c (raise c)))
        (if (procedure? items) (items) (map (lambda (item) (row-of f item)) items))))))

(define (parent f)
  (lambda (key)
    (let-values ([(keys below) (hashtable-entries (forest-items f))])
      (let loop ([i 0])
        (and (< i (vector-length keys))
             (if (and (list? (vector-ref below i))
                      (exists (lambda (item) (or (equal? item key) (and (pair? item) (memq (car item) '(open closed)) (equal? (cdr item) key))))
                              (vector-ref below i)))
                 (vector-ref keys i)
                 (loop (+ i 1))))))))

(define (tree f name) (ui:make-tree name (children f) (lambda (row view label open?) (list label)) (parent f)))

(define (quiet!)
  (test-user:settle)
  (when (exists (lambda (t) (memq (task-state t) '(queued woken))) (live-tasks))
    (quiet!)))

(define (show! b)
  (views:set-buffer! (layout:selected-view) b)
  (quiet!)
  b)

(define (plant! f name) (show! (tree f name)))

(define (refresh! b . key)
  (apply ui:refresh-tree! b key)
  (quiet!))

(define (text b) (document:text (buffers:document b)))

(define (keys b) (map ui:tree-row-key (ui:tree-rows b)))

(define at
  (case-lambda
    [() (at (layout:selected-view))]
    [(view) (let ([row (ui:tree-row-at view)]) (and row (ui:tree-row-key row)))]))

(define (label-start b key)
  (let ([doc (buffers:document b)])
    (let loop ([p 0])
      (let ([t (document:token doc p)])
        (if (and (document:node? t) (equal? key (document:node-attribute t 'key #f))) (+ p 1) (loop (+ p 1)))))))

(define go!
  (case-lambda
    [(key) (go! (layout:selected-view) key)]
    [(view key) (views:set-point! view (label-start (views:buffer view) key))]))
