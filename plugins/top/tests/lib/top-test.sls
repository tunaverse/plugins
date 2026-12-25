#!tuna
(plugin top-test)
(import (tuna) (test-runner) (test-user) (top) (system-processes) (processes) (sampler) (buffers) (views) (layout) (options))

(define (ignore-output bytes end) (void))

;; Every process a test starts has MARK in its command line, which no other
;; test's processes have.
(define mark (format "86400.~a" (get-process-id)))

(define %started '())

(define (start! program . arguments)
  (let ([p (processes:start program arguments ignore-output)])
    (test-runner:wait-until (lambda () (processes:pid p)))
    (set! %started (cons p %started))
    p))

(define (start-sleep!) (start! "sleep" mark))

(define (start-busy!) (start! "sh" "-c" (string-append "while :; do :; done; sleep " mark)))

;; COUNT sleeping processes and the shell that waits for them.
(define (start-many! count)
  (start! "sh" "-c" (format "i=0; while [ $i -lt ~a ]; do sleep ~a & i=$((i+1)); done; wait" count mark)))

(define (open!)
  (test-user:press! "M-x")
  (test-user:type! "top:show")
  (test-user:press! "RET")
  (wait-for-screen (lambda () (pair? (shown-pids)))))

(define (view) (find (lambda (v) (eq? (views:buffer v) (top:buffer))) (layout:views)))

(define (elements class) (test-user:elements (test-user:screen) class))

(define (texts class) (map test-user:element-text (elements class)))

(define (wait-for-screen shown?)
  (test-runner:wait-until (lambda () (test-user:settle) (shown?)) (lambda () (map test-user:element-text (elements "top-page")))))

(define (wait-for-reading)
  (let ([before (sampler:last-time system-processes:source)])
    (test-runner:wait-until (lambda () (not (eqv? before (sampler:last-time system-processes:source)))))
    (test-user:settle)))

;; A row's mark names its process, and a heading's its column.
(define (%pid-of row)
  (let* ([mark (or (test-user:element-attribute row "data-tuna-at") "")] [n (string-length mark)])
    (let loop ([i 0])
      (cond
        [(> (+ i 5) n) #f]
        [(string=? "part:" (substring mark i (+ i 5)))
         (let ([end (let to ([j (+ i 5)]) (if (or (= j n) (char=? #\space (string-ref mark j))) j (to (+ j 1))))])
           (string->number (substring mark (+ i 5) end)))]
        [else (loop (+ i 1))]))))

(define (rows) (filter %pid-of (elements "top-row")))

(define (shown-pids) (map %pid-of (rows)))

(define (row-of p) (let ([pid (processes:pid p)]) (find (lambda (r) (eqv? pid (%pid-of r))) (rows))))

(define (selected-pid)
  (let ([row (find (lambda (r) (test-user:element-attribute r "aria-current")) (rows))]) (and row (%pid-of row))))

(define (filter-by! text)
  (test-user:press! "/")
  (test-user:type! text)
  (test-user:press! "RET"))

(define (only-ours!) (filter-by! mark))

(define (wait-for-pids pids)
  (wait-for-screen (lambda () (equal? (list-sort < pids) (list-sort < (shown-pids))))))

(define (setting option) (buffers:with-buffer (top:buffer) (option)))

(define (button title)
  (or (find (lambda (e) (equal? title (test-user:element-attribute e "aria-label"))) (elements "top-action"))
      (find (lambda (e) (equal? title (test-user:element-text e))) (elements "top-button"))))

(define (message)
  (test-user:settle)
  (let ([m (elements "echo-area-message")]) (and (pair? m) (test-user:element-text (car m)))))
