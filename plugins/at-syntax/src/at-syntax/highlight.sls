(library (at-syntax highlight)
  (export make-at-highlight)
  (import (chezscheme) (document) (at-syntax lexer))

  (define (digit-or-sign? c) (or (char<=? #\0 c #\9) (memv c '(#\+ #\- #\.))))

  (define (prefix? prefix s)
    (and (fx<= (string-length prefix) (string-length s)) (string=? prefix (substring s 0 (string-length prefix)))))

  (define (code-role atom)
    (let ([c (string-ref atom 0)])
      (cond
        [(prefix? "#:" atom) 'keyword]
        [(prefix? "#\\" atom) 'character]
        [(member (string-downcase atom) '("#t" "#f" "#true" "#false")) 'boolean]
        [(and (or (digit-or-sign? c)
                  (and (char=? c #\#) (fx> (string-length atom) 1) (memv (string-ref atom 1) '(#\x #\X #\b #\B #\o #\O))))
              (string->number atom))
         'number]
        [else #f])))

  (define (make-at-highlight read-scheme header)
    (lambda (doc input edits)
      (let*-values ([(faces brackets? datum) (apply values input)]
                    [(text) (values (document:text doc))]
                    [(found) (values (or (header datum (substring text 0 (fxmin header-limit (string-length text))))
                                         (make-header #\@ #t '())))])
        (define values-by-role
          (map (lambda (entry) (cons (car entry) (list (cons 'face (cdr entry))))) faces))
        (define spans '())
        (define brackets '())
        (define (face! start end role)
          (let ([value (assq role values-by-role)])
            (when value (set! spans (cons (list start end (cdr value)) spans)))))
        (define (emit! class start end depth open-ended? mismatched? role)
          (case role
            [(bracket)
             (set! brackets
               (cons (let ([at (if (eq? class 'open) (fx- end 1) start)])
                       (list at (fx+ at 1)
                             (list (cons 'bracket (cond [mismatched? 'mismatched] [(fx= depth 0) 'unmatched] [else depth])))))
                     brackets))]
            [(code) (let ([role (code-role (substring text start end))]) (when role (face! start end role)))]
            [else (face! start end role)]))
        (lex text #f found read-scheme #t (lambda (i) i) emit! (lambda (index state) #f))
        (values (list (list->vector (reverse spans))
                      (if brackets? (list->vector (reverse brackets)) '#()))
                #f)))))
