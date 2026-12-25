#!tuna
(plugin (scratch-test kept))
(import (saved) (test-runner) (undo-log disk) (scratch))

(define (folder) (string-append (getenv "HOME") "/.local/share/tuna/scratch"))

(define (kept-files)
  (let ([root (folder)])
    (if (file-directory? root)
        (apply append
          (map (lambda (sub)
                 (map (lambda (f) (string-append root "/" sub "/" f)) (directory-list (string-append root "/" sub))))
               (directory-list root)))
        '())))

(define (saved-index)
  (let ([file (string-append (getenv "HOME") "/.local/share/tuna/saved/" (saved:relative-file '(scratch) '%scratches))])
    (if (file-exists? file) (call-with-input-file file read) '())))

(define (id-of name)
  (test-runner:wait-until (lambda () (find (lambda (e) (string=? name (vector-ref e 0))) (saved-index))))
  (vector-ref (find (lambda (e) (string=? name (vector-ref e 0))) (saved-index)) 1))

(define (files-of id)
  (filter (lambda (f) (string=? id (path-root (path-last f)))) (kept-files)))

(define (file-of id extension)
  (find (lambda (f) (string=? (path-last f) (string-append id extension))) (kept-files)))

(define (groups id)
  (let ([log (file-of id ".log")])
    (if log
        (let-values ([(records torn?) (read-log log)])
          (length (filter (lambda (r) (eq? (car r) 'group)) records)))
        0)))

(define (edits id)
  (let ([log (file-of id ".log")])
    (if log
        (let-values ([(records torn?) (read-log log)])
          (fold-left
            (lambda (n r)
              (case (car r)
                [(group) (+ n (length (list-tail r 6)))]
                [(more) (+ n (length (cdddr r)))]
                [else n]))
            0 records))
        0)))

(define (settle) (test-runner:wait-for-batch) (test-runner:wait-for-batch))

;; The writer takes what is queued as one round, whose appends may come
;; last, so the second buffer's text, sent once the first's is written, is
;; written in a round after every earlier write.
(define (wait-for-writes)
  (settle)
  (for-each
    (lambda (name)
      (scratch:make name)
      (let ([id (id-of name)])
        (test-runner:wait-until (lambda () (file-of id ".txt")))))
    '("*written*" "*written after*")))
