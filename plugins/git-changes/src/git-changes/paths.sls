(library (git-changes paths)
  (export path-parts parts<? tree-of folder? folder-name folder-path folder-rows folder-files)
  (import (chezscheme) (files order))

  ;; A folder's path ends in a slash, as git gives a folder with nothing
  ;; tracked in it, and that slash starts no further part.
  (define (path-parts path)
    (let ([n (string-length path)])
      (let loop ([i 0] [start 0])
        (cond
          [(fx>= i (fx- n 1)) (list (substring path start n))]
          [(char=? (string-ref path i) #\/) (cons (substring path start i) (loop (fx+ i 1) (fx+ i 1)))]
          [else (loop (fx+ i 1) start)]))))

  (define (parts<? a b)
    (cond
      [(null? (cdr a)) (or (pair? (cdr b)) (numbered-name<? (car a) (car b)))]
      [(null? (cdr b)) #f]
      [(string=? (car a) (car b)) (parts<? (cdr a) (cdr b))]
      [else (numbered-name<? (car a) (car b))]))

  (define-record-type folder
    (sealed #t)
    (fields name path rows files))

  (define (joined name path rows files)
    (if (and (pair? rows) (null? (cdr rows)) (folder? (car rows)))
        (make-folder (string-append name "/" (folder-name (car rows))) (folder-path (car rows)) (folder-rows (car rows)) files)
        (make-folder name path rows files)))

  (define (tree-of files parts-of order-files)
    (define (first-part entry) (caar entry))
    (define (level entries above)
      (let loop ([entries entries] [files '()] [folders '()])
        (cond
          [(null? entries) (append (reverse folders) (order-files (reverse files)))]
          [(null? (cdaar entries)) (loop (cdr entries) (cons (cdar entries) files) folders)]
          [else
           (let ([name (first-part (car entries))])
             (let same ([entries entries] [below '()])
               (if (and (pair? entries) (pair? (cdaar entries)) (string=? (first-part (car entries)) name))
                   (same (cdr entries) (cons (cons (cdaar entries) (cdar entries)) below))
                   (let ([below (reverse below)] [path (string-append above name "/")])
                     (loop entries files (cons (joined name path (level below path) (map cdr below)) folders))))))])))
    (level (map (lambda (f) (cons (parts-of f) f)) files) "")))
