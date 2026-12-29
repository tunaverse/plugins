#!tuna
(plugin denote-test)

(define (%fields line)
  (let loop ([i (string-length line)] [end (string-length line)] [fields '()])
    (cond
      [(= i 0) (cons (substring line 0 end) fields)]
      [(char=? (string-ref line (- i 1)) #\tab) (loop (- i 1) (- i 1) (cons (substring line i end) fields))]
      [else (loop (- i 1) end fields)])))

;; The outputs are what Emacs's Denote 4 was observed to give.
(define (%rows)
  (call-with-input-file (string-append (path-parent (module-file '(denote-test))) "/denote-test/observed.tsv")
    (lambda (port)
      (let loop ([rows '()])
        (let ([line (get-line port)])
          (if (eof-object? line)
              (reverse rows)
              (let ([fields (%fields line)])
                (loop (cons (list (car fields)
                                  (read (open-input-string (cadr fields)))
                                  (read (open-input-string (caddr fields))))
                            rows)))))))))

(define (cases kind)
  (let ([rows (filter (lambda (row) (string=? (car row) kind)) (%rows))])
    (assert (pair? rows))
    (map (lambda (row) (cons (cadr row) (caddr row))) rows)))

(define (value alist key)
  (let ([found (assq key alist)])
    (assert found)
    (cdr found)))

(define (expected observed differences)
  (for-each (lambda (difference) (assert (assoc (car difference) observed))) differences)
  (map (lambda (row)
         (cond
           [(assoc (car row) differences) => values]
           [else row]))
       observed))
