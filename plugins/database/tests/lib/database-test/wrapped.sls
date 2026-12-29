#!tuna
(plugin (database-test wrapped))
(import (database driver) (database postgres) (database sqlite) (database-test server) (database-test both))

(define %fields
  '(name dialect prepare connect close abandon interrupt failure run read-only check check-place transaction changes holds? about catalogue parameter-types touched watch))

(define (part driver name)
  (let loop ([fields %fields] [i 0]) (if (eq? name (car fields)) ((record-accessor (record-rtd driver) i) driver) (loop (cdr fields) (+ i 1)))))

(define (driver s) (if (database-test/both:postgres? s) postgres-driver sqlite-driver))

(define (settings s)
  (if (database-test/both:postgres? s)
      (database-test/server:settings (database-test/both:side-database s))
      (list (cons "path" (database-test/both:side-file s)))))

(define link-around
  (case-lambda
    [(s around) (%link-around s around (settings s))]
    [(s around user) (%link-around s around (cons (cons "user" user) (remp (lambda (e) (string=? "user" (car e))) (settings s))))]))

(define (%link-around s around settings)
  (let* ([own (driver s)]
         [wrapped (apply make-driver
                    (map (lambda (name)
                           (if (eq? name 'run)
                               (lambda (h sql . more) (around h sql (lambda () (apply (part own 'run) h sql more))))
                               (part own name)))
                         %fields))]
         [link (make-link wrapped (make-opening settings 'rows #f #f))])
    (link-connect! link)
    link))
