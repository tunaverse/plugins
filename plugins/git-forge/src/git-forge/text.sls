#!tuna
(plugin (git-forge text))
(import (markdown) (rich-text))

;; The forge hides an HTML comment, such as a template's instructions; in
;; code it is text.

(define (%find s part from)
  (let ([n (string-length s)] [m (string-length part)])
    (let loop ([i from])
      (cond
        [(fx> (fx+ i m) n) #f]
        [(string=? part (substring s i (fx+ i m))) i]
        [else (loop (fx+ i 1))]))))

(define (%openers text from)
  (let loop ([from from] [found '()])
    (let ([i (%find text "<!--" from)])
      (if i (loop (fx+ i 4) (cons i found)) (reverse found)))))

;; Only the parser knows what is code, so it reads the text with the opener of
;; each numbered, and the numbers it puts in code are read back.
(define (%in-code text openers)
  (let ([found (make-eqv-hashtable)]
        [marked
          (call-with-string-output-port
            (lambda (port)
              (let loop ([from 0] [rest openers] [n 0])
                (if (null? rest)
                    (put-string port (substring text from (string-length text)))
                    (let ([end (fx+ (car rest) 4)])
                      (put-string port (substring text from end))
                      (put-char port #\x1)
                      (put-datum port n)
                      (put-char port #\x2)
                      (loop end (cdr rest) (fx+ n 1)))))))])
    (define (read-back s)
      (let loop ([from 0])
        (let ([i (%find s "\x1;" from)])
          (when i
            (let ([end (%find s "\x2;" i)])
              (when end
                (hashtable-set! found (string->number (substring s (fx+ i 1) end) 10) #t)
                (loop end)))))))
    (let walk ([datum (markdown:blocks marked)] [code? #f])
      (cond
        [(string? datum) (when code? (read-back datum))]
        [(not (pair? datum)) (void)]
        [(symbol? (car datum))
         (let ([code? (or code? (and (memq (car datum) '(rich-text:code rich-text:code-block)) #t))])
           (for-each (lambda (child) (walk child code?)) (cddr datum)))]
        [else (for-each (lambda (child) (walk child code?)) datum)]))
    found))

(define (%line-start? text i)
  (let loop ([j (fx- i 1)])
    (cond
      [(fx< j 0) #t]
      [(char=? (string-ref text j) #\newline) #t]
      [else (and (char=? (string-ref text j) #\space) (loop (fx- j 1)))])))

;; An unclosed comment hides the rest only where it starts a line.
(define (%without-comments text from)
  (let* ([openers (%openers text from)]
         [in-code (if (null? openers) (make-eqv-hashtable) (%in-code text openers))]
         [n (string-length text)])
    (let loop ([rest openers] [number 0] [kept '()] [start 0])
      (define (joined tail) (apply string-append (reverse (cons tail kept))))
      (if (null? rest)
          (joined (substring text start n))
          (let* ([at (car rest)]
                 [close (and (fx>= at start) (not (hashtable-ref in-code number #f)) (%find text "-->" (fx+ at 2)))]
                 [end (cond
                        [(or (fx< at start) (hashtable-ref in-code number #f)) #f]
                        [close (fx+ close 3)]
                        [(%line-start? text at) n]
                        [else #f])])
            (cond
              [(not end) (loop (cdr rest) (fx+ number 1) kept start)]
              ;; A backtick or a fence in the comment paired with what follows
              ;; it, so that is read again.
              [(exists (lambda (c) (memv c '(#\` #\~))) (string->list (substring text at end)))
               (let ([before (joined (substring text start at))])
                 (%without-comments (string-append before (substring text end n)) (string-length before)))]
              [else (loop (cdr rest) (fx+ number 1) (cons (substring text start at) kept) end)]))))))

(define (%without-returns text)
  (list->string (remv #\return (string->list text))))

(define (%word-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))

(define (%name-char? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\-)))

(define (%path-char? c) (or (%word-char? c) (memv c '(#\- #\. #\/))))

(define (%run s i keep?)
  (let loop ([i i])
    (if (and (fx< i (string-length s)) (keep? (string-ref s i))) (loop (fx+ i 1)) i)))

(define (%run-back s i keep?)
  (let loop ([i i])
    (if (and (fx> i 0) (keep? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i)))

(define (%slashes s)
  (length (filter (lambda (c) (char=? c #\/)) (string->list s))))

(define (%number-at s i from repository)
  (let* ([n (string-length s)] [end (%run s (fx+ i 1) char-numeric?)] [start (%run-back s i %path-char?)]
         [before (substring s start i)])
    (and (fx> end (fx+ i 1))
         (fx>= start from)
         (not (and (fx< end n) (%word-char? (string-ref s end))))
         (cond
           [(string=? before "") (list i end repository (string->number (substring s (fx+ i 1) end) 10))]
           [(and (fx= (%slashes before) 1) (not (char=? (string-ref before 0) #\/))
                 (not (char=? (string-ref before (fx- (string-length before) 1)) #\/)))
            (list start end before (string->number (substring s (fx+ i 1) end) 10))]
           [else #f]))))

;; An @ after a word is part of an address.
(define (%name-at s i host)
  (let* ([n (string-length s)] [end (%run s (fx+ i 1) %name-char?)])
    (and (fx> end (fx+ i 1))
         (not (and (fx> i 0) (let ([c (string-ref s (fx- i 1))]) (or (%word-char? c) (memv c '(#\. #\/ #\@))))))
         (not (and (fx< end n) (char=? (string-ref s end) #\_)))
         (let* ([team-end (and (fx< end n) (char=? (string-ref s end) #\/) (%run s (fx+ end 1) %name-char?))]
                [team? (and team-end (fx> team-end (fx+ end 1)))]
                [name (substring s (fx+ i 1) end)])
           (if team?
               (list i team-end
                     (string-append "https://" host "/orgs/" name "/teams/" (substring s (fx+ end 1) team-end)))
               (list i end (string-append "https://" host "/" name)))))))

(define (%linked s host repository reference)
  (let ([n (string-length s)])
    (define (keep from to rest)
      (if (fx< from to) (cons (substring s from to) rest) rest))
    (let loop ([i 0] [from 0] [done '()])
      (define (link start end datum)
        (loop end end (cons datum (keep from start done))))
      (cond
        [(fx= i n) (reverse (keep from n done))]
        [(and (char=? (string-ref s i) #\#) (%number-at s i from repository))
         => (lambda (found)
              (let-values ([(start end where number) (apply values found)])
                (link start end (reference (list (cons 'repository where) (cons 'number number) (cons 'host host))
                                  (substring s start end)))))]
        [(and (char=? (string-ref s i) #\@) (%name-at s i host))
         => (lambda (found)
              (let-values ([(start end address) (apply values found)])
                (link start end (rich-text:link (list (cons 'href address)) (substring s start end)))))]
        [else (loop (fx+ i 1) from done)]))))

(define %verbatim-kinds '(rich-text:code rich-text:code-block rich-text:link))

(define (%with-links datum host repository reference)
  (cond
    [(string? datum) (%linked datum host repository reference)]
    ;; An atom, as a horizontal rule, is a vector with no text.
    [(not (pair? datum)) (list datum)]
    [(memq (car datum) %verbatim-kinds) (list datum)]
    [else
     (list (cons* (car datum) (cadr datum)
             (apply append (map (lambda (child) (%with-links child host repository reference)) (cddr datum)))))]))

;; The forge breaks a line where the writer did.
(define (blocks text host repository reference)
  "Returns the blocks of TEXT, Markdown written on HOST about REPOSITORY, \"owner/name\", its #N and @name linked; REFERENCE makes the link to a #N from its attributes and label."
  (apply append
    (map (lambda (block) (%with-links block host repository reference))
      (markdown:blocks (%without-comments (%without-returns text) 0) #t))))

(define (inline text host repository reference)
  "Returns TEXT, one line of plain words, with its #N and @name linked."
  (%linked text host repository reference))
