(library (remote configuration)
  (export configured-names)
  (import (chezscheme) (only (paths text) computer-length))

  ;; ssh also takes = between a keyword and its value; no name holds one.
  (define (words line)
    (let loop ([cs (string->list line)] [word '()] [found '()])
      (define (close) (if (null? word) found (cons (list->string (reverse word)) found)))
      (cond
        [(or (null? cs) (and (char=? (car cs) #\#) (null? word))) (reverse (close))]
        [(memv (car cs) '(#\space #\tab #\return #\=)) (loop (cdr cs) '() (close))]
        [else (loop (cdr cs) (cons (car cs) word) found)])))

  ;; A pattern, and a name that no path can hold, is no computer to offer.
  (define (plain? name)
    (let ([path (string-append "/ssh:" name ":")]) (fx= (computer-length path) (string-length path))))

  (define (configured-names file)
    (if (file-regular? file)
        (call-with-input-file file
          (lambda (port)
            (let loop ([names '()])
              (let ([line (get-line port)])
                (if (eof-object? line)
                    (reverse names)
                    (let ([words (words line)])
                      (loop (if (and (pair? words) (string-ci=? (car words) "host"))
                                (fold-left (lambda (names name) (if (and (plain? name) (not (member name names))) (cons name names) names))
                                           names (cdr words))
                                names))))))))
        '())))
