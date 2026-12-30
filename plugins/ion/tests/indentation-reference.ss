#!tuna
(import (tuna) (test) (test-runner) (ion) (indentation) (modes) (buffers) (document) (syntax) (processes))

;; Ion's own formatter is the reference for indentation; it is not
;; distributed, so the comparison runs where a user names it and a folder
;; of .ion files.
(define program (getenv "ION_PROGRAM"))
(define folder (getenv "ION_FILES"))
(unless (and program folder (path-absolute? program) (file-regular? program) (file-directory? folder))
  (test-runner:skip-file "set ION_PROGRAM to the absolute path of an ion program and ION_FILES to a folder of .ion files"))

(define (files-under path)
  (cond
    [(file-directory? path)
     (apply append (map (lambda (name) (files-under (string-append path "/" name))) (list-sort string<? (directory-list path))))]
    [(and (file-regular? path) (> (string-length path) 4) (string=? ".ion" (substring path (- (string-length path) 4) (string-length path))))
     (list path)]
    [else '()]))

(define (lines text)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length text))
       (reverse (if (= i start) acc (cons (substring text start i) acc)))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) acc))]
      [else (loop (+ i 1) start acc)])))

(define (formatted path)
  (let-values ([(status out err) (processes:run program (list "--format" (path-last path)) #f
                                   (processes:options [directory (path-parent path)] [separate-stderr #t]))])
    (and (eqv? status 0) (lines (utf8->string out)))))

(define (ion-buffer ls)
  (let ([b (buffers:make (buffers:free-name "reference.ion")
                         (fold-left (lambda (text line) (string-append text "\n" line)) (car ls) (cdr ls)))])
    (modes:set-major-mode ion:mode b)
    b))

;; The numbers of the lines that start inside a string that in? accepts.
(define (string-lines b in?)
  (let ([doc (buffers:document b)])
    (let loop ([n (document:line doc (document:length doc))] [acc '()])
      (if (< n 1)
          acc
          (let* ([s (indentation:text-start doc n)] [l (syntax:string-or-comment-at b s)])
            (loop (- n 1)
                  (if (and l (eq? (syntax:lexeme-class l) (syntax:class string)) (< (syntax:lexeme-start l) s) (in? doc l))
                      (cons n acc)
                      acc)))))))

;; "…" and '''…''' keep their blanks as text, so their lines are never moved.
(define (literal? doc l)
  (let ([start (syntax:lexeme-start l)])
    (or (eqv? (document:token doc start) #\") (eqv? (document:token doc (+ start 1)) #\'))))

(define (blanks line)
  (let loop ([i 0]) (if (and (< i (string-length line)) (char=? #\space (string-ref line i))) (loop (+ i 1)) i)))

;; The lines Tuna gives the formatted lines, each changed first, but for
;; those of literal strings.
(define (indented want literal change)
  (let ([b (ion-buffer (let loop ([ls want] [n 1])
                         (if (null? ls)
                             '()
                             (cons (if (memv n literal) (car ls) (change (car ls))) (loop (cdr ls) (+ n 1))))))])
    (indentation:lines! b)
    (lines (document:text (buffers:document b)))))

(define examples
  (filter values
    (map (lambda (path)
           (let ([want (formatted path)])
             (and want (pair? want)
                  (let ([b (ion-buffer want)])
                    (list path want (string-lines b literal?) (string-lines b (lambda (doc l) #t)))))))
      (files-under folder))))

(define (differing path want got)
  (let loop ([want want] [got got] [n 1] [found '()])
    (cond
      [(null? want) (reverse found)]
      [(string=? (car want) (car got)) (loop (cdr want) (cdr got) (+ n 1) found)]
      [else (loop (cdr want) (cdr got) (+ n 1) (cons (list path n (car got)) found))])))

(test "indenting each file as ion --format wrote it leaves every line"
  (check (pair? examples))
  (for-each
    (lambda (example)
      (apply (lambda (path want literal strings)
               (check-equal? '() (differing path want (indented want literal values))))
        example))
    examples))

(test "each file moved 4 columns right comes back as ion --format wrote it"
  (for-each
    (lambda (example)
      (apply (lambda (path want literal strings)
               (check-equal? '() (differing path want
                                   (indented want literal
                                     (lambda (line) (if (= (blanks line) (string-length line)) line (string-append "    " line)))))))
        example))
    examples))

;; A line that goes on with a statement is one only because of its
;; indentation, so stripped of it the line reads as a statement, and the
;; lines in its brackets move with it.
(test "each file stripped of its indentation has no line indented further than ion --format indents it"
  (let ([compared 0] [agreeing 0] [in-string 0] [further '()])
    (for-each
      (lambda (example)
        (apply (lambda (path want literal strings)
                 (let loop ([want want] [got (indented want literal (lambda (line) (substring line (blanks line) (string-length line))))] [n 1])
                   (unless (null? want)
                     (let ([w (blanks (car want))] [g (blanks (car got))])
                       (unless (or (memv n literal) (= w (string-length (car want))))
                         (set! compared (+ compared 1))
                         (cond
                           [(= g w) (set! agreeing (+ agreeing 1))]
                           [(memv n strings) (set! in-string (+ in-string 1))])
                         (when (and (> g w) (not (memv n strings)))
                           (set! further (cons (list path n (car got)) further)))))
                     (loop (cdr want) (cdr got) (+ n 1)))))
          example))
      examples)
    (printf "~a files, ~a of ~a lines agree; ~a of the rest are in a '…' string, the others lost a statement's continuation\n"
      (length examples) agreeing compared in-string)
    (check-equal? '() further)))
