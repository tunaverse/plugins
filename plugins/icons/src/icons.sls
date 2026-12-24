#!tuna
(plugin icons)
(import (web) (haml) (tables))

(tables:define-table ranks "Maps a set of icons to its rank: of the sets of one kind that draw a name, the lowest-ranked draws it.")

(tables:define-table %sets)

(module %internals
  (check-main-thread make-set drawing-set loaded? draw)

  (define main-thread (get-thread-id))

  (define (check-main-thread who)
    (unless (fx= (get-thread-id) main-thread)
      (assertion-violation who "not on the main thread")))

  (define-record-type icon-set
    (sealed #t)
    (fields name kind monochrome? pictures light-pictures))

  (define (svg-base file)
    (let ([n (string-length file)])
      (and (fx> n 4) (string=? (substring file (fx- n 4) n) ".svg") (substring file 0 (fx- n 4)))))

  (define (ends-with? s suffix)
    (let ([n (string-length s)] [k (string-length suffix)])
      (and (fx> k 0) (fx> n k) (string=? (substring s (fx- n k) n) suffix) (substring s 0 (fx- n k)))))

  (define (make-set who name kind monochrome? files light aliases)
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
      (make-icon-set name kind monochrome? pictures light-pictures)))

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

  (define (drawing-set kind icon)
    (find (lambda (s) (and (eq? (icon-set-kind s) kind) (hashtable-contains? (icon-set-pictures s) icon))) (drawing-sets)))

  (define (loaded? kind) (exists (lambda (s) (eq? (icon-set-kind s) kind)) (drawing-sets)))

  (define (picture-url s base)
    (string-append "url(\"" (web:file-url (icon-set-name s) (string-append base ".svg")) "\")"))

  (define (draw s icon fallback)
    (let* ([base (hashtable-ref (icon-set-pictures s) icon #f)] [light (hashtable-ref (icon-set-light-pictures s) base #f)])
      (haml (:span ([data-icon (symbol->string icon)] [data-icon-set (symbol->string (icon-set-name s))]
                    [data-icon-monochrome (icon-set-monochrome? s)]
                    [style "--icons-url:" (picture-url s base) (if light (string-append ";--icons-light-url:" (picture-url s light)) "")]
                    [aria-hidden "true"])
              fallback)))))

(import %internals)

(define (%set-name owner id)
  (if (member owner '((init) (repl)))
      id
      (string->symbol (format "~{~a~^/~}:~a" owner id))))

(define (%define-set! id kind folder monochrome? light aliases)
  (unless (string? folder)
    (assertion-violation 'icons:define-set "not a string" folder))
  (unless (or (not light) (and (string? light) (fx> (string-length light) 0)))
    (assertion-violation 'icons:define-set "not a non-empty string" light))
  (let ([name (%set-name (current-owner) id)])
    (tables:set! web:files name folder)
    (let ([files (directory-list (web:file-path name))])
      (tables:set! %sets name (make-set 'icons:define-set name kind monochrome? files light aliases)))
    name))

(define-syntax define-set
  (lambda (x)
    (define (parse c)
      (syntax-case c ()
        [(k kind)
         (and (eq? (syntax->datum #'k) 'for) (memq (syntax->datum #'kind) '(interface files)))
         (cons 'for #''kind)]
        [(k e) (memq (syntax->datum #'k) '(folder light)) (cons (syntax->datum #'k) #'e)]
        [(k) (eq? (syntax->datum #'k) 'monochrome) (cons 'monochrome #'#t)]
        [(k (name file) ...)
         (and (eq? (syntax->datum #'k) 'aliases) (for-all identifier? #'(name ... file ...)))
         (cons 'aliases #''((name . file) ...))]
        [_ (syntax-violation 'icons:define-set "invalid clause" x c)]))
    (syntax-case x ()
      [(_ id clause ...)
       (identifier? #'id)
       (let loop ([clauses #'(clause ...)] [found '()])
         (if (pair? clauses)
             (let ([c (parse (car clauses))])
               (when (assq (car c) found)
                 (syntax-violation 'icons:define-set "clause given twice" x (car clauses)))
               (loop (cdr clauses) (cons c found)))
             (let ([given (lambda (k default) (cond [(assq k found) => cdr] [else default]))])
               (unless (and (given 'for #f) (given 'folder #f))
                 (syntax-violation 'icons:define-set "a set needs a for clause and a folder clause" x))
               (when (and (given 'monochrome #f) (given 'light #f))
                 (syntax-violation 'icons:define-set "a monochrome set takes no light clause" x))
               #`(define-public id
                   (%define-set! 'id #,(given 'for #f) #,(given 'folder #f) #,(given 'monochrome #'#f)
                     #,(given 'light #'#f) #,(given 'aliases #''()))))))]
      [_ (syntax-violation 'icons:define-set "expected (icons:define-set id clause ...)" x)])))

(define (%drawing-set who kind icon)
  (check-main-thread who)
  (unless (symbol? icon)
    (assertion-violation who "not an icon's name" icon))
  (drawing-set kind icon))

(define (has? icon) (and (%drawing-set 'icons:has? 'interface icon) #t))

(define (has-file-icon? icon) (and (%drawing-set 'icons:has-file-icon? 'files icon) #t))

(define %warned (make-eq-hashtable))

(define (%warn-of-undrawn! icon)
  (when (and (loaded? 'interface) (not (hashtable-contains? %warned icon)))
    (hashtable-set! %warned icon #t)
    (report-warning 'icons:icon "no loaded set of interface icons has ~s" icon)))

(define icon
  (case-lambda
    [(name) (icon name "")]
    [(name fallback)
     (unless (string? fallback)
       (assertion-violation 'icons:icon "not a string" fallback))
     (cond
       [(%drawing-set 'icons:icon 'interface name) => (lambda (s) (draw s name fallback))]
       [else (%warn-of-undrawn! name) fallback])]))

(define (file-icon name)
  (let ([s (%drawing-set 'icons:file-icon 'files name)])
    (and s (draw s name ""))))

(tables:set! web:stylesheets 'icons "icons/icons.css")
