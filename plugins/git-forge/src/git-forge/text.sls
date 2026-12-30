#!tuna
(plugin (git-forge text))
(import (markdown) (rich-text))

;; The forge hides an HTML comment, such as a template's instructions; inside
;; a fenced block it is text.
(define (%without-comments text)
  (let ([n (string-length text)] [out (open-output-string)])
    (define (at? i part)
      (let ([m (string-length part)])
        (and (fx<= (fx+ i m) n) (string=? part (substring text i (fx+ i m))))))
    (define (after i part)
      (cond
        [(fx>= i n) n]
        [(at? i part) (fx+ i (string-length part))]
        [else (after (fx+ i 1) part)]))
    (let loop ([i 0] [line-start? #t] [fence #f])
      (cond
        [(fx>= i n) (get-output-string out)]
        [(and line-start? (or (at? i "```") (at? i "~~~")))
         (let ([mark (substring text i (fx+ i 3))])
           (put-string out mark)
           (loop (fx+ i 3) #f (cond [(not fence) mark] [(string=? mark fence) #f] [else fence])))]
        [(and (not fence) (at? i "<!--")) (loop (after (fx+ i 4) "-->") #f fence)]
        [else
         (let ([c (string-ref text i)])
           (unless (char=? c #\return)
             (write-char c out))
           ;; A fence may be indented.
           (loop (fx+ i 1) (or (char=? c #\newline) (and line-start? (char=? c #\space))) fence))]))))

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

;; #N, or owner/name#N: returns the reference's start, end, repository and number.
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

;; @name, or @organisation/team; one after a word is part of an address.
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
      (markdown:blocks (%without-comments text) #t))))

(define (inline text host repository reference)
  "Returns TEXT, one line of plain words, with its #N and @name linked."
  (%linked text host repository reference))
