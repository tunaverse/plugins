(library (remote sources)
  (export library-sources)
  (import (chezscheme))

  (define built-in '((host) (cbor) (net) (net private) (net unix) (process) (remote-server job)))

  (define (built-in? name) (or (member name built-in) (memq (car name) '(chezscheme rnrs scheme))))

  (define (library-of spec)
    (if (and (pair? (cdr spec)) (memq (car spec) '(only except prefix rename add-prefix drop-prefix alias for library)))
        (library-of (cadr spec))
        spec))

  (define (form-of name folders)
    (let ([file (string-append (fold-left (lambda (path part) (string-append path "/" (symbol->string part))) "" name) ".sls")])
      (or (exists
            (lambda (folder)
              (let ([path (string-append folder file)])
                (and (file-regular? path) (call-with-input-file path read))))
            folders)
          (error 'library-sources "a library a job imports has no source" name))))

  (define (imports-of form)
    (map library-of (apply append (map cdr (filter (lambda (part) (and (pair? part) (eq? (car part) 'import))) (cddr form))))))

  (define (library-sources specs sent folders)
    (let add-all ([names (map library-of specs)] [found '()])
      (fold-left
        (lambda (found name)
          (if (or (built-in? name) (member name sent) (assoc name found))
              found
              (let ([form (form-of name folders)])
                (append (add-all (imports-of form) found) (list (cons name form))))))
        found names))))
