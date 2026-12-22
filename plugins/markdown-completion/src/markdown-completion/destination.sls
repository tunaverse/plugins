(library (markdown-completion destination)
  (export destination-start prefix-split link-text listed-names file-anchors)
  (import (chezscheme) (document) (only (files disk) read-file contents-document contents-missing?)
          (only (markdown highlight) heading-anchors) (only (file-picker folders) folder-entries))

  (define (escaped-at? s i)
    (let loop ([j (fx- i 1)] [odd? #f])
      (if (and (fx>= j 0) (char=? (string-ref s j) #\\)) (loop (fx- j 1) (not odd?)) odd?)))

  (define (unescaped? s i c) (and (char=? (string-ref s i) c) (not (escaped-at? s i))))

  (define (blank? c) (or (char=? c #\space) (char=? c #\tab)))

  (define (skip-blanks s i)
    (if (and (fx< i (string-length s)) (blank? (string-ref s i))) (skip-blanks s (fx+ i 1)) i))

  ;; A destination being typed has no closing ) or > yet, so it is read
  ;; from its start, as VS Code reads it.
  (define (prefix-start s i)
    (let ([n (string-length s)])
      (if (and (fx< i n) (char=? (string-ref s i) #\<))
          (let loop ([j (fx+ i 1)])
            (cond
              [(fx= j n) (fx+ i 1)]
              [(or (unescaped? s j #\<) (unescaped? s j #\>)) #f]
              [else (loop (fx+ j 1))]))
          (let loop ([j i])
            (cond
              [(fx= j n) i]
              [(char-whitespace? (string-ref s j)) #f]
              [(or (unescaped? s j #\() (unescaped? s j #\))) #f]
              [else (loop (fx+ j 1))])))))

  (define (matching-bracket s close)
    (let loop ([j (fx- close 1)] [depth 1])
      (cond
        [(fx< j 0) #f]
        [(unescaped? s j #\]) (loop (fx- j 1) (fx+ depth 1))]
        [(unescaped? s j #\[) (if (fx= depth 1) j (loop (fx- j 1) (fx- depth 1)))]
        [else (loop (fx- j 1) depth)])))

  (define (inline-start s)
    (let loop ([i (fx- (string-length s) 1)])
      (and (fx> i 0)
           (or (and (unescaped? s i #\() (unescaped? s (fx- i 1) #\])
                    (let* ([start (prefix-start s (skip-blanks s (fx+ i 1)))] [open (and start (matching-bracket s (fx- i 1)))])
                      (and open (cons start (and (fx> open 0) (unescaped? s (fx- open 1) #\!))))))
               (loop (fx- i 1))))))

  ;; A footnote's definition, [^label]:, holds text, not an address.
  (define (definition-start s)
    (let ([n (string-length s)] [i (skip-blanks s 0)])
      (and (fx< (fx+ i 1) n) (char=? (string-ref s i) #\[) (not (char=? (string-ref s (fx+ i 1)) #\^))
           (let loop ([j (fx+ i 1)])
             (cond
               [(fx= j n) #f]
               [(unescaped? s j #\[) #f]
               [(unescaped? s j #\])
                (and (fx> j (fx+ i 1)) (fx< (fx+ j 1) n) (char=? (string-ref s (fx+ j 1)) #\:)
                     (let ([start (prefix-start s (skip-blanks s (fx+ j 2)))])
                       (and start (cons start #f))))]
               [else (loop (fx+ j 1))])))))

  (define (destination-start line)
    (unless (string? line)
      (assertion-violation 'destination-start "not a string" line))
    (let ([found (or (inline-start line) (definition-start line))])
      (if found (values (car found) (cdr found)) (values #f #f))))

  (define (prefix-split input)
    (unless (string? input)
      (assertion-violation 'prefix-split "not a string" input))
    (let ([n (string-length input)])
      (define (after-last c)
        (let loop ([i n]) (cond [(fx= i 0) #f] [(char=? (string-ref input (fx- i 1)) c) i] [else (loop (fx- i 1))])))
      (or (after-last #\#) (after-last #\/) 0)))

  (define (ascii-punctuation? c)
    (and (char<=? #\! c #\~) (not (char-alphabetic? c)) (not (char-numeric? c))))

  (define (link-text prefix)
    (unless (string? prefix)
      (assertion-violation 'link-text "not a string" prefix))
    (let ([n (string-length prefix)])
      (call-with-string-output-port
        (lambda (out)
          (let loop ([i 0])
            (when (fx< i n)
              (let ([c (string-ref prefix i)])
                (if (and (char=? c #\\) (fx< (fx+ i 1) n) (ascii-punctuation? (string-ref prefix (fx+ i 1))))
                    (begin (put-char out (string-ref prefix (fx+ i 1))) (loop (fx+ i 2)))
                    (begin (put-char out c) (loop (fx+ i 1)))))))))))

  (define (balanced? name)
    (let loop ([cs (string->list name)] [depth 0])
      (cond
        [(null? cs) (fx= depth 0)]
        [(char=? (car cs) #\() (loop (cdr cs) (fx+ depth 1))]
        [(char=? (car cs) #\)) (and (fx> depth 0) (loop (cdr cs) (fx- depth 1)))]
        [else (loop (cdr cs) depth)])))

  ;; Markdown's link following cuts the path at the first # or ? and
  ;; reads a name with a : as an address with a scheme before it decodes
  ;; %XX, the parse reads & as an entity's start and \ as an escape, and
  ;; < or > opens or closes a destination, so these are written as %XX,
  ;; as a bare destination's white space is.
  (define (escaped-name name angle?)
    (unless (string? name)
      (assertion-violation 'escaped-name "not a string" name))
    (let ([parens? (not (or angle? (balanced? name)))] [digits "0123456789ABCDEF"])
      (call-with-string-output-port
        (lambda (out)
          (string-for-each
            (lambda (c)
              (cond
                [(or (memv c '(#\% #\# #\? #\: #\\ #\& #\< #\>)) (char<? c #\space) (char=? c #\delete)
                     (and (not angle?) (char-whitespace? c)))
                 (bytevector-for-each
                   (lambda (u8)
                     (put-char out #\%)
                     (put-char out (string-ref digits (fxsrl u8 4)))
                     (put-char out (string-ref digits (fxand u8 15))))
                   (string->utf8 (string c)))]
                [(and parens? (memv c '(#\( #\))))
                 (put-char out #\\)
                 (put-char out c)]
                [else (put-char out c)]))
            name)))))

  (define (bytevector-for-each f bv)
    (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bv))) (f (bytevector-u8-ref bv i))))

  ;; Only the last * tried takes one more character on a mismatch, so the
  ;; time grows with the lengths of the name and the pattern, not
  ;; exponentially with the number of *.
  (define (name-matches? pattern name)
    (let ([p (string-length pattern)] [n (string-length name)])
      (let match ([i 0] [j 0] [star #f] [from 0])
        (cond
          [(and (fx< i p) (char=? (string-ref pattern i) #\*)) (match (fx+ i 1) j i j)]
          [(and (fx< i p) (fx< j n) (char=? (string-ref pattern i) (string-ref name j))) (match (fx+ i 1) (fx+ j 1) star from)]
          [(and (fx= i p) (fx= j n)) #t]
          [(and star (fx< from n)) (match (fx+ star 1) (fx+ from 1) star (fx+ from 1))]
          [else #f]))))

  (define (listed-names folder excluded angle?)
    (unless (string? folder)
      (assertion-violation 'listed-names "not a string" folder))
    (unless (and (list? excluded) (for-all string? excluded))
      (assertion-violation 'listed-names "not a list of strings" excluded))
    (list->vector
      (fold-right
        (lambda (entry acc)
          (let* ([shown (vector-ref entry 0)] [n (string-length shown)]
                 [folder? (and (fx> n 0) (char=? (string-ref shown (fx- n 1)) #\/))]
                 [name (if folder? (substring shown 0 (fx- n 1)) shown)])
            (if (exists (lambda (pattern) (name-matches? pattern name)) excluded)
                acc
                (cons (vector (string-append (escaped-name name angle?) (if folder? "/" "")) (vector-ref entry 1) (vector-ref entry 2))
                      acc))))
        '()
        (folder-entries folder ""))))

  ;; A folder or a file that cannot be read has no anchors; any other
  ;; condition is a fault to report.
  (define (file-anchors path reading)
    (unless (string? path)
      (assertion-violation 'file-anchors "not a string" path))
    (guard (c [(i/o-error? c) (vector)])
      (let ([contents (read-file path)])
        (if (contents-missing? contents)
            (vector)
            (list->vector (heading-anchors (document:text (contents-document contents)) reading)))))))
