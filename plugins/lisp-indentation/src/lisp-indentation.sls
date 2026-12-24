#!tuna
(plugin lisp-indentation)
(import (buffers) (document) (syntax) (indentation) (comment-syntax))

(define-record-type (sexp %make-sexp sexp?)
  (sealed #t)
  (fields start lexeme))

(define (%class? lexeme class) (eq? (syntax:lexeme-class lexeme) class))

(define (%check who buffer position)
  (unless (buffers:buffer? buffer)
    (assertion-violation who "not a buffer" buffer))
  (unless (and (fixnum? position) (fx<= 0 position (document:length (buffers:document buffer))))
    (assertion-violation who "not a position in the buffer" position)))

(define (%check-list who buffer open children)
  (unless (buffers:buffer? buffer)
    (assertion-violation who "not a buffer" buffer))
  (unless (and (syntax:lexeme? open) (%class? open (syntax:class open)))
    (assertion-violation who "not an opening bracket's lexeme" open))
  (unless (and (pair? children) (list? children) (for-all sexp? children))
    (assertion-violation who "not a list of at least one sexp" children)))

(define (%line-of buffer position) (document:line (buffers:document buffer) position))

(define (%step buffer) (buffers:with-buffer buffer (indentation:step)))

(define (children buffer from to)
  (%check 'lisp-indentation:children buffer from)
  (%check 'lisp-indentation:children buffer to)
  (let loop ([ls (syntax:lexemes buffer from to)] [nest 0] [prefix #f] [acc '()])
    (if (null? ls)
        (reverse acc)
        (let ([l (car ls)])
          (cond
            [(%class? l (syntax:class comment)) (loop (cdr ls) nest prefix acc)]
            [(fx> nest 0)
             (loop (cdr ls)
                   (cond [(%class? l (syntax:class open)) (fx+ nest 1)] [(%class? l (syntax:class close)) (fx- nest 1)] [else nest])
                   prefix acc)]
            [(%class? l (syntax:class prefix)) (loop (cdr ls) 0 (or prefix (syntax:lexeme-start l)) acc)]
            [(%class? l (syntax:class close)) (loop (cdr ls) 0 #f acc)]
            [else
             (loop (cdr ls) (if (%class? l (syntax:class open)) 1 0) #f
                   (cons (%make-sexp (or prefix (syntax:lexeme-start l)) l) acc))])))))

(define (name buffer sexp)
  (unless (buffers:buffer? buffer)
    (assertion-violation 'lisp-indentation:name "not a buffer" buffer))
  (unless (sexp? sexp)
    (assertion-violation 'lisp-indentation:name "not a sexp" sexp))
  (let ([l (sexp-lexeme sexp)])
    (and (%class? l (syntax:class atom))
         (document:text (buffers:document buffer) (syntax:lexeme-start l) (syntax:lexeme-end l)))))

(define (%in-string-or-comment? buffer position)
  (let ([within (syntax:lexeme-at buffer position)])
    (and within (or (%class? within (syntax:class string)) (%class? within (syntax:class comment))))))

(define (%list-column buffer position list-column)
  (let ([openings (syntax:openings buffer position)])
    (if (null? openings)
        0
        (let* ([open (car (last-pair openings))]
               [found (children buffer (syntax:lexeme-end open) position)])
          (if (null? found)
              (indentation:column buffer (syntax:lexeme-end open))
              (list-column open found))))))

(define (calculate buffer position list-column)
  (%check 'lisp-indentation:calculate buffer position)
  (and (not (%in-string-or-comment? buffer position))
       (%list-column buffer position list-column)))

(define (%semicolons doc position)
  (let ([n (document:length doc)])
    (let skip ([p position])
      (if (and (fx< p n) (indentation:blank? (document:token doc p)))
          (skip (fx+ p 1))
          (let count ([p p] [k 0])
            (if (and (fx< p n) (eqv? (document:token doc p) #\;)) (count (fx+ p 1) (fx+ k 1)) k))))))

(define (line buffer position list-column)
  (%check 'lisp-indentation:line buffer position)
  (and (not (%in-string-or-comment? buffer position))
       ;; Outside a string or comment, a ; after the blanks starts a
       ;; comment, so the line is read as text: a question about the
       ;; lexemes after the position would read the whole form that a
       ;; line starting with an opening bracket starts, as the line
       ;; break before a list makes until the line is indented.
       (let ([semicolons (%semicolons (buffers:document buffer) position)])
         (cond
           [(fx>= semicolons 3) #f]
           [(fx= semicolons 1) (buffers:with-buffer buffer (comment-syntax:column))]
           [else (%list-column buffer position list-column)]))))

(define (first-on-line? buffer position)
  (%check 'lisp-indentation:first-on-line? buffer position)
  (let* ([doc (buffers:document buffer)] [start (indentation:text-start doc (document:line doc position))])
    (fx= (indentation:blanks-start doc start position) start)))

;; As Emacs, the first sexp on a line is read from the line's start
;; whatever list holds it.
(define (%first-sexp-column buffer p)
  (let* ([doc (buffers:document buffer)] [line (document:line doc p)] [start (document:line-start doc line)])
    (let loop ([ls (syntax:lexemes buffer start (fx+ p 1))])
      (cond
        [(null? ls) (indentation:column buffer p)]
        [(or (fx< (syntax:lexeme-start (car ls)) start)
             (%class? (car ls) (syntax:class comment))
             (%class? (car ls) (syntax:class close)))
         (loop (cdr ls))]
        [else (indentation:column buffer (syntax:lexeme-start (car ls)))]))))

(define (%later-line? buffer children)
  (fx> (%line-of buffer (sexp-start (car (last-pair children)))) (%line-of buffer (sexp-start (car children)))))

(define (normal-column buffer open children)
  (%check-list 'lisp-indentation:normal-column buffer open children)
  (let ([head (car children)])
    (cond
      [(%later-line? buffer children) (%first-sexp-column buffer (sexp-start (car (last-pair children))))]
      [(or (null? (cdr children))
           (indentation:blank? (document:token (buffers:document buffer) (syntax:lexeme-end open))))
       (indentation:column buffer (sexp-start head))]
      [else (indentation:column buffer (sexp-start (cadr children)))])))

(define (data-column buffer open children)
  (%check-list 'lisp-indentation:data-column buffer open children)
  (if (%later-line? buffer children)
      (normal-column buffer open children)
      (indentation:column buffer (sexp-start (car children)))))

;; Emacs's lisp-indent-specform: the first two distinguished arguments go
;; two steps in, so they stand apart from the body at one.
(define (%special-column count bracket-column k normal step)
  (let ([body (fx+ bracket-column step)])
    (cond
      [(fx< k count) (if (fx<= k 1) (fx+ bracket-column (fx* 2 step)) normal)]
      [(and (fx= count 0) (fx= k 0)) body]
      [(and (fx= k count) (fx<= body normal)) body]
      [else normal])))

(define (method-column buffer open children method)
  (%check-list 'lisp-indentation:method-column buffer open children)
  (unless (or (not method) (eq? method 'defun) (fixnum? method))
    (assertion-violation 'lisp-indentation:method-column "not a method" method))
  (let ([bracket (fx- (syntax:lexeme-end open) 1)])
    (cond
      [(eq? method 'defun)
       (and (fx= (%line-of buffer (sexp-start (car (last-pair children)))) (%line-of buffer bracket))
            (fx+ (indentation:column buffer bracket) (%step buffer)))]
      [method
       (%special-column method (indentation:column buffer bracket) (fx- (length children) 1)
         (normal-column buffer open children) (%step buffer))]
      [else #f])))
