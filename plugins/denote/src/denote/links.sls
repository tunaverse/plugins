(library (denote links)
  (export find-links parse-target link-context link-contexts format-link format-query-link)
  (import (chezscheme))

  (define (starts-at? text i s)
    (let ([n (string-length s)])
      (and (fx<= 0 i)
           (fx<= (fx+ i n) (string-length text))
           (let loop ([k 0])
             (or (fx= k n)
                 (and (char-ci=? (string-ref text (fx+ i k)) (string-ref s k)) (loop (fx+ k 1))))))))

  (define (at? text i c)
    (and (fx< i (string-length text)) (char=? (string-ref text i) c)))

  (define (punctuation? c)
    (and (memv c (string->list "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~")) #t))

  (define (org-target text i)
    (let ([out (open-output-string)] [n (string-length text)])
      (let loop ([k i] [slashes 0])
        (define (write-slashes count) (do ([j 0 (fx+ j 1)]) ((fx= j count)) (write-char #\\ out)))
        (if (fx= k n)
            (values #f #f)
            (let ([c (string-ref text k)])
              (case c
                [(#\\) (loop (fx+ k 1) (fx+ slashes 1))]
                [(#\[ #\])
                 (write-slashes (fxquotient slashes 2))
                 (if (fxodd? slashes)
                     (begin (write-char c out) (loop (fx+ k 1) 0))
                     (values (get-output-string out) k))]
                [(#\newline) (values #f #f)]
                [else
                 (write-slashes slashes)
                 (write-char c out)
                 (loop (fx+ k 1) 0)]))))))

  ;; The description ends in the first run of ], as in Org, so no later ]] on
  ;; the line can take it on.
  (define (org-description-end text i)
    (let loop ([k i] [open 0])
      (cond
        [(or (fx>= k (string-length text)) (at? text k #\newline)) #f]
        [(starts-at? text k "]]")
         (let run ([k k] [open open])
           (if (and (fx> open 0) (at? text (fx+ k 2) #\]))
               (run (fx+ k 1) (fx- open 1))
               k))]
        [(at? text k #\[) (loop (fx+ k 1) (fx+ open 1))]
        [(at? text k #\]) (loop (fx+ k 1) (fxmax 0 (fx- open 1)))]
        [else (loop (fx+ k 1) open)])))

  (define (org-link text i)
    (let-values ([(target k) (org-target text (fx+ i 7))])
      (cond
        [(not target) #f]
        [(starts-at? text k "]]") (link (fx- i 2) (fx+ k 2) target #f #f)]
        [(starts-at? text k "][")
         (let ([end (org-description-end text (fx+ k 2))])
           (and end (link (fx- i 2) (fx+ end 2) target (substring text (fx+ k 2) end) (cons (fx+ k 2) end))))]
        [else #f])))

  (define (escaped? text k)
    (let loop ([p (fx- k 1)] [n 0])
      (if (and (fx>= p 0) (char=? (string-ref text p) #\\))
          (loop (fx- p 1) (fx+ n 1))
          (fxodd? n))))

  (define (opening-bracket text j)
    (and (not (escaped? text j))
         (let loop ([k (fx- j 1)] [depth 0])
           (and (fx>= k 0)
                (let ([c (string-ref text k)])
                  (cond
                    [(char=? c #\newline) #f]
                    [(and (memv c '(#\[ #\])) (escaped? text k)) (loop (fx- k 1) depth)]
                    [(char=? c #\]) (loop (fx- k 1) (fx+ depth 1))]
                    [(char=? c #\[) (if (fx= depth 0) k (loop (fx- k 1) (fx- depth 1)))]
                    [else (loop (fx- k 1) depth)]))))))

  (define (markdown-address text i close?)
    (let ([out (open-output-string)] [n (string-length text)])
      (let loop ([k i] [depth 0])
        (if (or (fx= k n) (at? text k #\newline))
            (values #f #f)
            (let ([c (string-ref text k)])
              (cond
                [(and (char=? c #\\) (fx< (fx+ k 1) n) (punctuation? (string-ref text (fx+ k 1))))
                 (write-char (string-ref text (fx+ k 1)) out)
                 (loop (fx+ k 2) depth)]
                [(close? c depth) (values (get-output-string out) k)]
                [else
                 (write-char c out)
                 (loop (fx+ k 1) (case c [(#\() (fx+ depth 1)] [(#\)) (fx- depth 1)] [else depth]))]))))))

  (define (without-link-title address)
    (let ([n (string-length address)])
      (if (and (fx> n 1) (char=? (string-ref address (fx- n 1)) #\"))
          (let loop ([k (fx- n 2)])
            (cond
              [(fx<= k 0) address]
              [(and (char=? (string-ref address k) #\") (char=? (string-ref address (fx- k 1)) #\space))
               (substring address 0 (fx- k 1))]
              [else (loop (fx- k 1))]))
          address)))

  (define (unescaped s)
    (let ([out (open-output-string)] [n (string-length s)])
      (let loop ([i 0])
        (cond
          [(fx= i n) (get-output-string out)]
          [(and (char=? (string-ref s i) #\\) (fx< (fx+ i 1) n) (punctuation? (string-ref s (fx+ i 1))))
           (write-char (string-ref s (fx+ i 1)) out)
           (loop (fx+ i 2))]
          [else (write-char (string-ref s i) out) (loop (fx+ i 1))]))))

  (define (markdown-link text bracket target end)
    (let ([start (opening-bracket text bracket)])
      (and start
           (link start end target (unescaped (substring text (fx+ start 1) bracket)) (cons (fx+ start 1) bracket)))))

  (define (bare-link text i)
    (let-values ([(address k) (markdown-address text (fx+ i 7) (lambda (c depth) (and (char=? c #\)) (fx= depth 0))))])
      (and address (markdown-link text (fx- i 2) (without-link-title address) (fx+ k 1)))))

  (define (angle-link text i)
    (let-values ([(address k) (markdown-address text (fx+ i 7) (lambda (c depth) (char=? c #\>)))])
      (and address
           (let close ([j (fx+ k 1)])
             (cond
               [(at? text j #\)) (markdown-link text (fx- i 3) address (fx+ j 1))]
               [(or (at? text j #\space) (at? text j #\tab)) (close (fx+ j 1))]
               [(at? text j #\")
                (let title ([p (fx+ j 1)])
                  (cond
                    [(or (fx>= p (string-length text)) (at? text p #\newline)) #f]
                    [(at? text p #\") (close (fx+ p 1))]
                    [else (title (fx+ p 1))]))]
               [else #f])))))

  (define (search-in s sub)
    (let ([n (string-length s)])
      (let loop ([i 0])
        (cond
          [(fx>= i n) #f]
          [(starts-at? s i sub) i]
          [else (loop (fx+ i 1))]))))

  (define (parse-target target)
    (define (query-of prefix)
      (and (starts-at? target 0 prefix) (substring target (string-length prefix) (string-length target))))
    (assert (string? target))
    (cond
      [(query-of "query-contents:") => (lambda (words) (values #f #f 'contents words))]
      [(query-of "query-filenames:") => (lambda (words) (values #f #f 'filenames words))]
      [else
       (let ([split (search-in target "::")])
         (values (if split (substring target 0 split) target)
                 (and split (substring target (fx+ split 2) (string-length target)))
                 #f
                 #f))]))

  (define (link start end target description span)
    (let-values ([(identifier search query words) (parse-target target)])
      (and (not (equal? identifier ""))
           (list (cons 'start start) (cons 'end end) (cons 'identifier identifier) (cons 'search search)
                 (cons 'description description) (cons 'description-start (and span (car span)))
                 (cons 'description-end (and span (cdr span))) (cons 'query query) (cons 'words words)))))

  (define (find-links text)
    (unless (string? text) (assertion-violation 'find-links "not a string" text))
    (let ([n (string-length text)])
      (let loop ([i 0] [found '()])
        (if (fx>= i n)
            (in-order (reverse found))
            (let ([l (and (starts-at? text i "denote:")
                          (cond
                            [(starts-at? text (fx- i 2) "[[") (org-link text i)]
                            [(starts-at? text (fx- i 2) "](") (bare-link text i)]
                            [(starts-at? text (fx- i 3) "](<") (angle-link text i)]
                            [else #f]))])
              (loop (fx+ i 1) (if l (cons l found) found)))))))

  ;; A link inside another one's text is that text.
  (define (in-order links)
    (let loop ([links (list-sort (lambda (a b) (fx< (cdr (assq 'start a)) (cdr (assq 'start b)))) links)]
               [end 0]
               [kept '()])
      (cond
        [(null? links) (reverse kept)]
        [(fx< (cdr (assq 'start (car links))) end) (loop (cdr links) end kept)]
        [else (loop (cdr links) (cdr (assq 'end (car links))) (cons (car links) kept))])))

  (define-record-type line
    (fields start text (mutable heading) (mutable front?) (mutable paragraph) (mutable offset)))

  ;; Its text and links are read once, however many links it holds.
  (define-record-type paragraph
    (fields first (mutable last) (mutable text) (mutable links)))

  (define (lines-of text)
    (let ([n (string-length text)])
      (let loop ([start 0] [out '()])
        (let find ([k start])
          (if (and (fx< k n) (not (char=? (string-ref text k) #\newline)))
              (find (fx+ k 1))
              (let* ([end (if (and (fx> k start) (char=? (string-ref text (fx- k 1)) #\return)) (fx- k 1) k)]
                     [out (cons (make-line start (substring text start end) #f #f #f 0) out)])
                (if (fx< k n)
                    (loop (fx+ k 1) out)
                    (list->vector (reverse out)))))))))

  (define (trimmed s)
    (let* ([n (string-length s)]
           [start (let loop ([k 0]) (if (and (fx< k n) (char-whitespace? (string-ref s k))) (loop (fx+ k 1)) k))]
           [end (let loop ([k n]) (if (and (fx> k start) (char-whitespace? (string-ref s (fx- k 1)))) (loop (fx- k 1)) k))])
      (substring s start end)))

  (define (blank? s) (string=? (trimmed s) ""))

  (define (run-length s i c)
    (let loop ([k i])
      (if (and (fx< k (string-length s)) (char=? (string-ref s k) c)) (loop (fx+ k 1)) (fx- k i))))

  (define (space-at? s i)
    (and (fx< i (string-length s)) (memv (string-ref s i) '(#\space #\tab)) #t))

  (define (heading-of s markdown?)
    (let ([marks (run-length s 0 (if markdown? #\# #\*))])
      (and (fx> marks 0)
           (or (not markdown?) (fx<= marks 6))
           (space-at? s marks)
           (let ([words (trimmed (substring s marks (string-length s)))])
             (if markdown?
                 (let loop ([end (string-length words)])
                   (cond
                     [(and (fx> end 0) (char=? (string-ref words (fx- end 1)) #\#)) (loop (fx- end 1))]
                     [(or (fx= end 0) (space-at? words (fx- end 1))) (trimmed (substring words 0 end))]
                     [else words]))
                 words)))))

  (define (fence-of s)
    (let ([t (trimmed s)])
      (cond
        [(starts-at? t 0 "```") #\`]
        [(starts-at? t 0 "~~~") #\~]
        [else #f])))

  (define (list-item? s)
    (let* ([n (string-length s)]
           [i (let loop ([k 0]) (if (space-at? s k) (loop (fx+ k 1)) k))])
      (and (fx< i n)
           (let ([c (string-ref s i)])
             (cond
               [(memv c '(#\- #\+ #\*)) (space-at? s (fx+ i 1))]
               [(char<=? #\0 c #\9)
                (let digits ([k i])
                  (cond
                    [(and (fx< k n) (char<=? #\0 (string-ref s k) #\9)) (digits (fx+ k 1))]
                    [else (and (fx< k n) (memv (string-ref s k) '(#\. #\))) (space-at? s (fx+ k 1)))]))]
               [else #f])))))

  (define (markdown? type) (and (memq type '(markdown-yaml markdown-toml)) #t))

  (define (outline text type)
    (let* ([lines (lines-of text)] [n (vector-length lines)] [md? (markdown? type)])
      (define (fenced-front-matter)
        (let* ([start (let loop ([i 0])
                        (if (and (fx< i n) (blank? (line-text (vector-ref lines i)))) (loop (fx+ i 1)) i))]
               [first (if (fx< start n) (trimmed (line-text (vector-ref lines start))) "")])
          (if (and md? (member first '("---" "+++")))
              (let loop ([i (fx+ start 1)])
                (cond
                  [(fx= i n) 0]
                  [(string=? (trimmed (line-text (vector-ref lines i))) first) (fx+ i 1)]
                  [else (loop (fx+ i 1))]))
              0)))
      (define body (fenced-front-matter))
      (do ([i 0 (fx+ i 1)]) ((fx= i body))
        (line-front?-set! (vector-ref lines i) #t))
      (let loop ([i body] [heading #f] [fence #f])
        (when (fx< i n)
          (let* ([line (vector-ref lines i)]
                 [s (line-text line)]
                 [mark (and md? (fence-of s))]
                 [found (and (not fence) (not mark) (not (eq? type 'text)) (heading-of s md?))]
                 [heading (or found heading)])
            (line-heading-set! line heading)
            (loop (fx+ i 1) heading (cond [(not mark) fence] [(not fence) mark] [(eqv? mark fence) #f] [else fence])))))
      (paragraphs! lines type)
      lines))

  (define (paragraphs! lines type)
    (define md? (markdown? type))
    ;; A line that is its paragraph alone.
    (define (bound? line)
      (let ([s (line-text line)])
        (or (blank? s)
            (line-front? line)
            (and (not (eq? type 'text)) (heading-of s md?) #t))))
    (let loop ([k 0] [current #f] [length 0] [after-bound? #t])
      (when (fx< k (vector-length lines))
        (let* ([line (vector-ref lines k)]
               [bound (bound? line)]
               [new? (or bound after-bound? (list-item? (line-text line)))]
               [paragraph (if new? (make-paragraph k k #f #f) current)]
               [offset (if new? 0 length)])
          (paragraph-last-set! paragraph k)
          (line-paragraph-set! line paragraph)
          (line-offset-set! line offset)
          (loop (fx+ k 1) paragraph (fx+ offset (string-length (line-text line)) 1) bound)))))

  (define (paragraph-string lines paragraph)
    (or (paragraph-text paragraph)
        (let ([out (open-output-string)])
          (do ([k (paragraph-first paragraph) (fx+ k 1)]) ((fx> k (paragraph-last paragraph)))
            (unless (fx= k (paragraph-first paragraph)) (write-char #\newline out))
            (put-string out (line-text (vector-ref lines k))))
          (let ([text (get-output-string out)])
            (paragraph-text-set! paragraph text)
            text))))

  (define (line-at lines position)
    (let loop ([low 0] [high (fx- (vector-length lines) 1)])
      (if (fx= low high)
          low
          (let ([middle (fxquotient (fx+ low high 1) 2)])
            (if (fx<= (line-start (vector-ref lines middle)) position)
                (loop middle high)
                (loop low (fx- middle 1)))))))

  (define paragraph-limit 500)

  ;; The heading above POSITION, at most paragraph-limit characters of its
  ;; paragraph around it, where POSITION is in them, its line, its
  ;; paragraph and where it is in that.
  (define (context lines position)
    (let* ([i (line-at lines position)]
           [line (vector-ref lines i)]
           [whole (line-paragraph line)]
           [offset (fx+ (line-offset line) (fx- position (line-start line)))]
           [paragraph (paragraph-string lines whole)]
           [length (string-length paragraph)]
           [from (if (fx> length paragraph-limit)
                     (fxmax 0 (fxmin (fx- offset 200) (fx- length paragraph-limit)))
                     0)])
      (values (line-heading line)
              (substring paragraph from (fxmin length (fx+ from paragraph-limit)))
              (fx- offset from)
              (fx+ i 1)
              whole
              offset)))

  (define (link-context text type start)
    (unless (string? text) (assertion-violation 'link-context "not a string" text))
    (unless (and (fixnum? start) (fx<= 0 start (string-length text)))
      (assertion-violation 'link-context "not a position in the text" start))
    (let-values ([(heading paragraph at line whole offset) (context (outline text type) start)])
      (values heading paragraph)))

  (define (field link key) (cdr (assq key link)))

  (define (links-of lines paragraph)
    (or (paragraph-links paragraph)
        (let ([links (list->vector (find-links (paragraph-string lines paragraph)))])
          (paragraph-links-set! paragraph links)
          links)))

  ;; The index of the link of LINKS starting at OFFSET, or #f.
  (define (index-at links offset)
    (let loop ([low 0] [high (fx- (vector-length links) 1)])
      (and (fx<= low high)
           (let* ([middle (fxquotient (fx+ low high) 2)]
                  [start (field (vector-ref links middle) 'start)])
             (cond
               [(fx= start offset) middle]
               [(fx< start offset) (loop (fx+ middle 1) high)]
               [else (loop low (fx- middle 1))])))))

  ;; What a link reads as: its text, else a query's words, else a list of
  ;; the identifier whose note's title it shows.
  (define (link-segment link)
    (let ([description (field link 'description)])
      (cond
        [(and description (not (string=? description ""))) description]
        [(field link 'words) => values]
        [else (list (field link 'identifier))])))

  (define (segment-length segment)
    (if (string? segment) (string-length segment) 20))

  ;; The segments of TEXT before the link at index I of LINKS, about MOST
  ;; characters of them, links read as their text.
  (define (segments-before text links i most)
    (let loop ([i i] [end (field (vector-ref links i) 'start)] [left most] [out '()])
      (let* ([previous (and (fx> i 0) (vector-ref links (fx- i 1)))]
             [from (if previous (field previous 'end) 0)]
             [start (fxmax from (fx- end left))]
             [out (cons (substring text start end) out)]
             [left (fx- left (fx- end start))])
        (if (or (not previous) (fx<= left 0))
            out
            (let ([segment (link-segment previous)])
              (loop (fx- i 1) (field previous 'start) (fx- left (segment-length segment)) (cons segment out)))))))

  (define (segments-after text links i most)
    (let loop ([i i] [start (field (vector-ref links i) 'end)] [left most] [out '()])
      (let* ([next (and (fx< (fx+ i 1) (vector-length links)) (vector-ref links (fx+ i 1)))]
             [to (if next (field next 'start) (string-length text))]
             [end (fxmin to (fx+ start left))]
             [out (cons (substring text start end) out)]
             [left (fx- left (fx- end start))])
        (if (or (not next) (fx<= left 0))
            (reverse out)
            (let ([segment (link-segment next)])
              (loop (fx+ i 1) (field next 'end) (fx- left (segment-length segment)) (cons segment out)))))))

  ;; Each link gets heading, paragraph, at, line, and before and after, the
  ;; segments around it with every link read as its text.
  (define (link-contexts text type links)
    (if (null? links)
        '()
        (let ([lines (outline text type)])
          (map (lambda (l)
                 (let-values ([(heading paragraph at line whole offset) (context lines (field l 'start))])
                   (let* ([inside (links-of lines whole)]
                          [i (index-at inside offset)]
                          [all (paragraph-string lines whole)])
                     (append l (list (cons 'heading heading) (cons 'paragraph paragraph) (cons 'at at) (cons 'line line)
                                     (cons 'before (if i (segments-before all inside i 200) '()))
                                     (cons 'after (if i (segments-after all inside i 300) '())))))))
               links))))

  (define (on-one-line s)
    (trimmed (list->string (map (lambda (c) (if (memv c '(#\newline #\return #\x2028 #\x2029)) #\space c))
                                (string->list s)))))

  (define (org-escaped s)
    (let ([out (open-output-string)] [n (string-length s)])
      (let loop ([i 0] [slashes 0])
        (define (write-slashes count) (do ([j 0 (fx+ j 1)]) ((fx= j count)) (write-char #\\ out)))
        (if (fx= i n)
            (begin (write-slashes (fx* 2 slashes)) (get-output-string out))
            (let ([c (string-ref s i)])
              (case c
                [(#\\) (loop (fx+ i 1) (fx+ slashes 1))]
                [(#\[ #\])
                 (write-slashes (fx+ (fx* 2 slashes) 1))
                 (write-char c out)
                 (loop (fx+ i 1) 0)]
                [else
                 (write-slashes slashes)
                 (write-char c out)
                 (loop (fx+ i 1) 0)]))))))

  ;; ]] would end the description, and Org reads a final ] with the ]]
  ;; after it.
  (define (org-description s)
    (let ([out (open-output-string)] [n (string-length s)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n))
        (let ([c (string-ref s i)])
          (write-char c out)
          (when (and (char=? c #\]) (or (fx= (fx+ i 1) n) (char=? (string-ref s (fx+ i 1)) #\])))
            (write-char #\space out))))
      (get-output-string out)))

  (define (unpaired-brackets s)
    (let loop ([i 0] [open '()] [unpaired '()])
      (if (fx= i (string-length s))
          (append open unpaired)
          (case (string-ref s i)
            [(#\[) (loop (fx+ i 1) (cons i open) unpaired)]
            [(#\])
             (if (null? open)
                 (loop (fx+ i 1) open (cons i unpaired))
                 (loop (fx+ i 1) (cdr open) unpaired))]
            [else (loop (fx+ i 1) open unpaired)]))))

  (define (escaped s escape?)
    (let ([out (open-output-string)] [n (string-length s)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n))
        (let ([c (string-ref s i)])
          (when (or (escape? c i)
                    (and (char=? c #\\) (or (fx= (fx+ i 1) n) (punctuation? (string-ref s (fx+ i 1))))))
            (write-char #\\ out))
          (write-char c out)))
      (get-output-string out)))

  (define (markdown-description s)
    (let ([unpaired (if (or (search-in s "](denote:") (search-in s "](<denote:") (search-in s "[[denote:"))
                        #f
                        (unpaired-brackets s))])
      (escaped s (lambda (c i)
                   (and (memv c '(#\[ #\])) (or (not unpaired) (memv i unpaired)) #t)))))

  (define (markdown-target target)
    (define (angled?)
      (or (exists (lambda (c) (memv c '(#\space #\tab #\< #\>))) (string->list target))
          (exists (lambda (c) (memv c '(#\( #\)))) (string->list target))))
    (if (angled?)
        (string-append "<denote:" (escaped target (lambda (c i) (and (memv c '(#\< #\>)) #t))) ">")
        (string-append "denote:" (escaped target (lambda (c i) #f)))))

  (define (org? type)
    (case type
      [(org text) #t]
      [(markdown-yaml markdown-toml) #f]
      [else (assertion-violation 'format-link "not a front matter type" type)]))

  (define (formatted type target description)
    (if (org? type)
        (string-append "[[denote:" (org-escaped target) "][" (org-description description) "]]")
        (string-append "[" (markdown-description description) "](" (markdown-target target) ")")))

  (define (format-link type identifier description)
    (unless (and (string? identifier) (not (string=? identifier "")))
      (assertion-violation 'format-link "not an identifier" identifier))
    (unless (string? description)
      (assertion-violation 'format-link "not a string" description))
    (let ([description (on-one-line description)])
      (cond
        [(string=? description "")
         (org? type)
         (string-append "[[denote:" (org-escaped identifier) "]]")]
        [else (formatted type identifier description)])))

  (define (format-query-link type query words)
    (unless (memq query '(contents filenames))
      (assertion-violation 'format-query-link "not contents or filenames" query))
    (unless (string? words)
      (assertion-violation 'format-query-link "not a string" words))
    (let ([words (on-one-line words)])
      (formatted type (string-append "query-" (symbol->string query) ":" words) words))))
