#!tuna
(import (web) (haml) (tables))

(tables:define-table ranks "Maps a set of icons to its rank: of the sets that draw a name, the lowest-ranked draws it.")

(tables:define-table %sets)

(module %internals
  (check-main-thread make-picture-set make-stylesheet-set drawing-sets set-name set-draws? set-attributes)

  (define main-thread (get-thread-id))

  (define (check-main-thread who)
    (unless (fx= (get-thread-id) main-thread)
      (assertion-violation who "not on the main thread")))

  (define-record-type icon-set
    (sealed #t)
    (fields name pictures light-pictures))

  (define (make-stylesheet-set name names)
    (let ([table (make-eq-hashtable)])
      (for-each (lambda (n) (hashtable-set! table n #t)) names)
      (make-icon-set name table #f)))

  (define (svg-base file)
    (let ([n (string-length file)])
      (and (fx> n 4) (string=? (substring file (fx- n 4) n) ".svg") (substring file 0 (fx- n 4)))))

  (define (ends-with? s suffix)
    (let ([n (string-length s)] [k (string-length suffix)])
      (and (fx> k 0) (fx> n k) (string=? (substring s (fx- n k) n) suffix) (substring s 0 (fx- n k)))))

  (define (make-picture-set who name files light aliases)
    (let ([pictures (make-eq-hashtable)] [light-pictures (make-hashtable string-hash string=?)] [found (make-hashtable string-hash string=?)])
      (for-each
        (lambda (base)
          (let ([dark (and light (ends-with? base light))])
            (if dark
                (hashtable-set! light-pictures dark base)
                (hashtable-set! found base #t))))
        (filter values (map svg-base files)))
      (vector-for-each (lambda (base) (hashtable-set! pictures (string->symbol base) base)) (hashtable-keys found))
      (for-each
        (lambda (alias)
          (let ([base (symbol->string (cdr alias))])
            (unless (hashtable-contains? found base)
              (assertion-violation who "no picture in the folder for the alias" (car alias) (cdr alias)))
            (hashtable-set! pictures (car alias) base)))
        aliases)
      (make-icon-set name pictures light-pictures)))

  (define (set-draws? s icon) (hashtable-contains? (icon-set-pictures s) icon))

  (define (set-name s) (icon-set-name s))

  (define ordered '())
  (define ordered-versions #f)
  (define bad-ranks '())

  (define (rank-of s bad)
    (let ([r (tables:ref ranks (icon-set-name s) 50)])
      (if (real? r)
          (values r bad)
          (let ([entry (cons (icon-set-name s) r)])
            (unless (member entry bad-ranks)
              (report-warning 'icons:ranks "~s's rank ~s is not a real number, so it ranks 50" (car entry) r))
            (values 50 (cons entry bad))))))

  ;; Equal ranks keep the order the sets were defined in, since list-sort
  ;; is stable.
  (define (drawing-sets)
    (let ([versions (cons (tables:version %sets) (tables:version ranks))])
      (unless (equal? versions ordered-versions)
        (let loop ([sets (map cdr (tables:entries %sets))] [ranked '()] [bad '()])
          (if (null? sets)
              (begin
                (set! ordered (map car (list-sort (lambda (a b) (< (cdr a) (cdr b))) (reverse ranked))))
                (set! bad-ranks bad)
                (set! ordered-versions versions))
              (let-values ([(r bad) (rank-of (car sets) bad)])
                (loop (cdr sets) (cons (cons (car sets) r) ranked) bad)))))
      ordered))

  (define (picture-url s base)
    (string-append "url(\"" (web:file-url (icon-set-name s) (string-append base ".svg")) "\")"))

  (define (set-attributes s icon)
    (let ([base (hashtable-ref (icon-set-pictures s) icon #f)])
      (and (string? base)
           (let ([light (hashtable-ref (icon-set-light-pictures s) base #f)])
             (string-append "--icons-url:" (picture-url s base)
                            (if light (string-append ";--icons-light-url:" (picture-url s light)) "")))))))

(import %internals)

(define (%set-name owner id)
  (if (member owner '((init) (repl)))
      id
      (string->symbol (format "~{~a~^/~}:~a" owner id))))

(define (%define-picture-set! id folder light aliases)
  (unless (string? folder)
    (assertion-violation 'icons:define-set "not a string" folder))
  (unless (or (not light) (and (string? light) (fx> (string-length light) 0)))
    (assertion-violation 'icons:define-set "not a non-empty string" light))
  (let ([name (%set-name (current-owner) id)])
    (tables:set! web:files name folder)
    (let ([files (directory-list (web:file-path name))])
      (tables:set! %sets name (make-picture-set 'icons:define-set name files light aliases)))
    name))

(define (%define-stylesheet-set! id stylesheet names)
  (unless (string? stylesheet)
    (assertion-violation 'icons:define-set "not a string" stylesheet))
  (let ([name (%set-name (current-owner) id)])
    (tables:set! web:stylesheets name stylesheet)
    (tables:set! %sets name (make-stylesheet-set name names))
    name))

(define-syntax define-set
  (lambda (x)
    (define (invalid c) (syntax-violation 'icons:define-set "invalid clause" x c))
    (define (names-of c)
      (syntax-case c ()
        [(_ n ...) (for-all identifier? #'(n ...)) (syntax->datum #'(n ...))]
        [_ (invalid c)]))
    (define (aliases-of c)
      (syntax-case c ()
        [(_ (n file) ...) (for-all identifier? #'(n ... file ...)) (syntax->datum #'((n . file) ...))]
        [_ (invalid c)]))
    (define (expression-of c)
      (syntax-case c () [(_ e) #'e] [_ (invalid c)]))
    (syntax-case x ()
      [(_ id clause ...)
       (identifier? #'id)
       (let loop ([clauses #'(clause ...)] [found '()])
         (if (null? clauses)
             (let ([given (lambda (k) (let ([c (assq k found)]) (and c (cdr c))))])
               (cond
                 [(and (given 'folder) (given 'stylesheet))
                  (syntax-violation 'icons:define-set "a set has a folder or a stylesheet, not both" x)]
                 [(given 'folder)
                  (when (given 'names)
                    (syntax-violation 'icons:define-set "a folder's names are its pictures' names; names goes with a stylesheet" x))
                  #`(define-public id
                      (%define-picture-set! 'id #,(expression-of (given 'folder))
                        #,(if (given 'light) (expression-of (given 'light)) #'#f)
                        '#,(datum->syntax #'id (if (given 'aliases) (aliases-of (given 'aliases)) '()))))]
                 [(given 'stylesheet)
                  (when (or (given 'light) (given 'aliases))
                    (syntax-violation 'icons:define-set "light and aliases go with a folder" x))
                  (unless (given 'names)
                    (syntax-violation 'icons:define-set "a stylesheet's set needs a names clause" x))
                  #`(define-public id
                      (%define-stylesheet-set! 'id #,(expression-of (given 'stylesheet))
                        '#,(datum->syntax #'id (names-of (given 'names)))))]
                 [else (syntax-violation 'icons:define-set "a folder or a stylesheet clause is required" x)]))
             (let* ([c (car clauses)]
                    [k (syntax-case c () [(k . _) (identifier? #'k) (syntax->datum #'k)] [_ (invalid c)])])
               (unless (memq k '(folder light aliases stylesheet names))
                 (invalid c))
               (when (assq k found)
                 (syntax-violation 'icons:define-set "clause given twice" x c))
               (loop (cdr clauses) (cons (cons k c) found)))))]
      [_ (syntax-violation 'icons:define-set "expected (icons:define-set id clause ...)" x)])))

(define (%drawing-set who icon)
  (check-main-thread who)
  (unless (symbol? icon)
    (assertion-violation who "not an icon's name" icon))
  (find (lambda (s) (set-draws? s icon)) (drawing-sets)))

(define (has? icon) (and (%drawing-set 'icons:has? icon) #t))

(define icon
  (case-lambda
    [(name) (icon name "")]
    [(name fallback)
     (unless (string? fallback)
       (assertion-violation 'icons:icon "not a string" fallback))
     (let ([s (%drawing-set 'icons:icon name)])
       (if s
           (haml (:span ([data-icon (symbol->string name)] [data-icon-set (symbol->string (set-name s))]
                         [style (set-attributes s name)] [aria-hidden "true"])
                   fallback))
           fallback))]))

(tables:set! web:stylesheets 'icons "icons/icons.css")
