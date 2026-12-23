(library (file-picker folders)
  (export name-starts restarted-name folder-entries list-folder existing-files)
  (import (chezscheme) (completion matcher) (files attributes) (only (paths text) computer-length))

  ;; As in Emacs, a // or /~/ starts the name again on the computer it
  ;; names, and a /// or //~/ leaves that computer.
  (define (name-starts text)
    (let ([n (string-length text)])
      (define (slash? i) (char=? (string-ref text i) #\/))
      (define (restart? i)
        (and (slash? (fx- i 1))
             (or (slash? i)
                 (and (char=? (string-ref text i) #\~) (or (fx= (fx+ i 1) n) (slash? (fx+ i 1)))))))
      (let start-at ([start 0])
        (let ([computer-end (fx+ start (computer-length (substring text start n)))])
          (let loop ([i (fx+ computer-end 1)] [name-start computer-end])
            (cond
              [(fx>= i n) (values start computer-end name-start)]
              [(not (restart? i)) (loop (fx+ i 1) name-start)]
              [(or (fx= start computer-end) (and (fx>= (fx- i 2) computer-end) (slash? (fx- i 2)))) (start-at i)]
              [else (loop (fx+ i 1) i)]))))))

  (define (restarted-name text)
    (let-values ([(start computer-end name-start) (name-starts text)])
      (string-append (substring text start computer-end) (substring text name-start (string-length text)))))

  (define (expand-name start typed)
    (cond
      [(and (fx> (string-length typed) 0) (char=? (string-ref typed 0) #\~))
       (string-append (or (getenv "HOME") "") (substring typed 1 (string-length typed)))]
      [(and (fx> (string-length typed) 0) (char=? (string-ref typed 0) #\/)) typed]
      [else (string-append start typed)]))

  (define (directory? path) (guard (c [#t #f]) (file-directory? path)))

  (define (names dir) (guard (c [#t '()]) (list-sort string<? (directory-list (if (string=? dir "") "." dir)))))

  ;; A file removed since its folder was listed, or one the user may not
  ;; read, has no attributes and so no details.
  (define (attributes path owners)
    (guard (c [(i/o-error? c) #f]) (read-file-attributes path owners)))

  ;; Reading attributes looks up each file's owner and group unless one
  ;; cache serves the listing, and in a folder of one owner that lookup
  ;; costs more than the rest of the listing. A link's type is its own,
  ;; so only a link is asked again whether it leads to a folder.
  (define (folder-entries dir shown)
    (let ([owners (make-owner-names)])
      (map (lambda (name)
             (let* ([path (string-append dir name)]
                    [a (attributes path owners)]
                    [details (and a (cons (file-attributes-size a) (file-attributes-modified a)))])
               (if (if (and a (not (eq? (file-attributes-type a) (file-type link))))
                       (eq? (file-attributes-type a) (file-type folder))
                       (directory? path))
                   (cons (string-append shown name "/") details)
                   (cons (string-append shown name) details))))
           (names dir))))

  (define (prefix-base-length start prefix)
    (let loop ([i (fx- (string-length prefix) 1)])
      (cond
        [(fx< i 0) 0]
        [(and (char=? (string-ref prefix i) #\/) (directory? (expand-name start (substring prefix 0 (fx+ i 1)))))
         (fx+ i 1)]
        [else (loop (fx- i 1))])))

  (define (components text)
    (let loop ([cs (string->list text)] [part '()] [acc '()])
      (cond
        [(null? cs) (reverse (if (null? part) acc (cons (list->string (reverse part)) acc)))]
        [(char=? (car cs) #\/) (loop (cdr cs) '() (if (null? part) acc (cons (list->string (reverse part)) acc)))]
        [else (loop (cdr cs) (cons (car cs) part) acc)])))

  (define (partial-expansions folder parts)
    (fold-left
      (lambda (found component)
        (let ([matches? (pattern-matcher (partial-pattern component))])
          (apply append
            (map (lambda (dir)
                   (let ([path (car dir)] [shown (cdr dir)])
                     (map (lambda (name) (cons (string-append path name "/") (string-append shown name "/")))
                          (filter (lambda (name) (and (matches? name) (directory? (string-append path name))))
                                  (names path)))))
                 found))))
      (list (cons folder ""))
      (components parts)))

  (define (list-folder start typed partial?)
    (let ([folder (expand-name start typed)])
      (cond
        [(directory? folder) (vector (string-length typed) folder (list->vector (folder-entries folder "")))]
        [partial?
         (let* ([n (prefix-base-length start typed)] [folder (expand-name start (substring typed 0 n))])
           (vector n folder
             (list->vector
               (apply append (map (lambda (dir) (folder-entries (car dir) (cdr dir)))
                                  (partial-expansions folder (substring typed n (string-length typed))))))))]
        [else #f])))

  (define (existing-files items details?)
    (let ([owners (make-owner-names)])
      (list->vector
        (fold-right
          (lambda (item kept)
            (let ([a (attributes (vector-ref item 0) owners)])
              (if a
                  (cons (if details?
                            (vector (vector-ref item 1) (vector-ref item 2) (cons (file-attributes-size a) (file-attributes-modified a)))
                            (cons (vector-ref item 1) (vector-ref item 2)))
                        kept)
                  kept)))
          '() items)))))
