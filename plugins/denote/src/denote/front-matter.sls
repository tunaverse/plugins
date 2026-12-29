(library (denote front-matter)
  (export front-matter-type type-extension read-front-matter new-front-matter edit-front-matter
          front-matter-place front-matter-unreadable?)
  (import (chezscheme) (denote names))

  (define types '(markdown-yaml markdown-toml org text))

  (define (check-type who type)
    (unless (memq type types) (assertion-violation who "not a front matter type" type)))

  ;; Past a byte order mark and the blank lines before the text.
  (define (start-of text)
    (let loop ([k (if (and (fx> (string-length text) 0) (char=? (string-ref text 0) #\xFEFF)) 1 0)])
      (if (and (fx< k (string-length text)) (blank-line? text k))
          (loop (after-line text k))
          k)))

  (define (starts-at? text i s)
    (let ([n (string-length s)])
      (and (fx<= (fx+ i n) (string-length text))
           (let loop ([k 0])
             (or (fx= k n)
                 (and (char-ci=? (string-ref text (fx+ i k)) (string-ref s k)) (loop (fx+ k 1))))))))

  (define (front-matter-type extension text default)
    (check-type 'front-matter-type default)
    (cond
      [(string-ci=? extension ".org") 'org]
      [(string-ci=? extension ".txt") 'text]
      [(string-ci=? extension ".md")
       (cond
         [(starts-at? text (start-of text) "---") 'markdown-yaml]
         [(starts-at? text (start-of text) "+++") 'markdown-toml]
         [(memq default '(markdown-yaml markdown-toml)) default]
         [else 'markdown-yaml])]
      [else #f]))

  (define (type-extension type)
    (check-type 'type-extension type)
    (case type
      [(markdown-yaml markdown-toml) ".md"]
      [(org) ".org"]
      [else ".txt"]))

  (define (line-end text i)
    (let loop ([k i])
      (if (or (fx= k (string-length text)) (char=? (string-ref text k) #\newline)) k (loop (fx+ k 1)))))

  (define (after-line text i)
    (fxmin (string-length text) (fx+ (line-end text i) 1)))

  (define (blank-char? c) (and (memv c '(#\space #\tab #\return)) #t))

  (define (trimmed-end text start end)
    (let loop ([k end])
      (if (and (fx> k start) (blank-char? (string-ref text (fx- k 1)))) (loop (fx- k 1)) k)))

  (define (skip-blanks text i end)
    (let loop ([k i])
      (if (and (fx< k end) (blank-char? (string-ref text k))) (loop (fx+ k 1)) k)))

  (define (content-end text i)
    (let ([end (line-end text i)])
      (if (and (fx> end i) (char=? (string-ref text (fx- end 1)) #\return)) (fx- end 1) end)))

  (define (line-is? text i s)
    (let ([end (trimmed-end text i (line-end text i))])
      (and (fx= (fx- end i) (string-length s)) (starts-at? text i s))))

  (define (blank-line? text i)
    (fx= (trimmed-end text i (line-end text i)) i))

  (define (indented? text i)
    (and (fx< i (string-length text))
         (memv (string-ref text i) '(#\space #\tab))
         (not (blank-line? text i))))

  (define (item-line? text i)
    (and (starts-at? text i "-")
         (let ([next (fx+ i 1)])
           (or (fx= next (content-end text i)) (blank-char? (string-ref text next))))))

  (define (key-names type)
    (if (eq? type 'org)
        '(("title" . title) ("date" . date) ("filetags" . keywords) ("identifier" . identifier) ("signature" . signature))
        '(("title" . title) ("date" . date) ("tags" . keywords) ("filetags" . keywords) ("identifier" . identifier)
          ("signature" . signature))))

  (define (separator type) (if (eq? type 'markdown-toml) #\= #\:))

  (define (key-of text i type)
    (let* ([end (content-end text i)]
           ;; YAML and TOML keys may be quoted.
           [mark (and (memq type '(markdown-yaml markdown-toml))
                      (fx< i end)
                      (memv (string-ref text i) '(#\" #\'))
                      (string-ref text i))]
           [name-start (cond [(eq? type 'org) (and (starts-at? text i "#+") (fx+ i 2))] [mark (fx+ i 1)] [else i])])
      (let loop ([names (if name-start (key-names type) '())])
        (if (null? names)
            (values #f #f)
            (let* ([name (caar names)]
                   [after (fx+ name-start (string-length name))])
              (if (and (starts-at? text name-start name)
                       (or (not mark) (and (fx< after end) (char=? (string-ref text after) mark))))
                  (let ([k (skip-blanks text (if mark (fx+ after 1) after) end)])
                    (if (and (fx< k end) (char=? (string-ref text k) (separator type)))
                        (values (cdar names) (fx+ k 1))
                        (loop (cdr names))))
                  (loop (cdr names))))))))

  ;; A --- may also be a rule in a note's text, so a YAML block holds only
  ;; lines YAML can have there.
  (define (yaml-line? text i)
    (let ([end (content-end text i)])
      (or (blank-line? text i)
          (memv (string-ref text i) '(#\space #\tab #\# #\] #\}))
          (item-line? text i)
          (let loop ([k i])
            (and (fx< k end)
                 (or (and (char=? (string-ref text k) #\:)
                          (or (fx= (fx+ k 1) end) (blank-char? (string-ref text (fx+ k 1)))))
                     (loop (fx+ k 1)))))
          (let-values ([(key after) (key-of text i 'markdown-yaml)])
            key))))

  (define (quoted-end text i limit type)
    (let* ([mark (string-ref text i)]
           [triple (and (eq? type 'markdown-toml) (starts-at? text i (make-string 3 mark)) (make-string 3 mark))])
      (let loop ([k (fx+ i (if triple 3 1))])
        (cond
          [(fx>= k limit) #f]
          [(and (char=? mark #\") (char=? (string-ref text k) #\\)) (loop (fx+ k 2))]
          [triple (if (starts-at? text k triple) (fx+ k 3) (loop (fx+ k 1)))]
          [(char=? (string-ref text k) mark)
           (if (and (eq? type 'markdown-yaml) (char=? mark #\') (fx< (fx+ k 1) limit) (char=? (string-ref text (fx+ k 1)) #\'))
               (loop (fx+ k 2))
               (fx+ k 1))]
          [else (loop (fx+ k 1))]))))

  (define (comment-at? text k)
    (and (char=? (string-ref text k) #\#)
         (or (fx= k 0) (memv (string-ref text (fx- k 1)) '(#\space #\tab #\return #\newline #\[ #\,)))))

  (define (flow-end text i limit type)
    (let loop ([k i] [depth 0])
      (if (fx>= k limit)
          #f
          (case (string-ref text k)
            [(#\[ #\{) (loop (fx+ k 1) (fx+ depth 1))]
            [(#\] #\}) (if (fx= depth 1) (fx+ k 1) (loop (fx+ k 1) (fx- depth 1)))]
            [(#\" #\')
             (let ([end (quoted-end text k limit type)])
               (if end (loop end depth) #f))]
            [(#\#) (if (comment-at? text k) (loop (line-end text k) depth) (loop (fx+ k 1) depth))]
            [else (loop (fx+ k 1) depth)]))))

  (define (before-comment text i end)
    (let loop ([k i])
      (cond
        [(fx>= k end) (trimmed-end text i end)]
        [(and (fx> k i) (comment-at? text k)) (trimmed-end text i k)]
        [else (loop (fx+ k 1))])))

  ;; YAML lets a list's items sit at their key's own indentation.
  (define (continuation-end text i limit items?)
    (let loop ([k (after-line text i)] [last #f])
      (cond
        [(fx>= k limit) last]
        [(or (indented? text k) (and items? (item-line? text k)))
         (loop (after-line text k) (content-end text k))]
        [(or (blank-line? text k) (and items? (starts-at? text k "#")))
         (loop (after-line text k) last)]
        [else last])))

  (define-record-type entry
    (fields key
            first-line-start
            last-line-end
            after-separator
            value-start
            value-end))

  (define (read-entry text i limit type key after)
    (let* ([end (content-end text i)]
           [start (skip-blanks text after end)])
      (define (make value-start value-end)
        (make-entry key i (content-end text (line-start text value-end i)) after value-start value-end))
      (define (markdown-yaml?) (eq? type 'markdown-yaml))
      (cond
        [(memq type '(org text))
         (if (fx= start end) (make end end) (make start (trimmed-end text start end)))]
        [(or (fx= start end) (char=? (string-ref text start) #\#))
         (let ([last (and (markdown-yaml?) (continuation-end text i limit #t))])
           (cond
             [last (make start last)]
             [else (make start start)]))]
        [(memv (string-ref text start) '(#\" #\'))
         (make start (or (quoted-end text start limit type) (trimmed-end text start end)))]
        [(memv (string-ref text start) '(#\[ #\{))
         (make start (or (flow-end text start limit type) (trimmed-end text start end)))]
        [(and (markdown-yaml?) (memv (string-ref text start) '(#\| #\>)))
         (make start (or (continuation-end text i limit #f) (trimmed-end text start end)))]
        [else
         (let ([last (and (markdown-yaml?) (continuation-end text i limit #f))])
           (make start (or last (before-comment text start end))))])))

  (define (line-start text k floor)
    (let loop ([k k])
      (if (or (fx<= k floor) (char=? (string-ref text (fx- k 1)) #\newline)) k (loop (fx- k 1)))))

  (define-record-type block
    (fields entries first-line body-start))

  (define (body-after text i)
    (let loop ([k i])
      (if (and (fx< k (string-length text)) (blank-line? text k)) (loop (after-line text k)) k)))

  ;; A TOML table's keys are not the file's.
  (define (read-entries text i limit type)
    (let loop ([k i] [entries '()])
      (cond
        [(or (fx>= k limit) (and (eq? type 'markdown-toml) (starts-at? text k "[")))
         (reverse entries)]
        [else
         (let-values ([(key after) (key-of text k type)])
           (if key
               (let ([entry (read-entry text k limit type key after)])
                 (loop (after-line text (entry-last-line-end entry)) (cons entry entries)))
               (let ([next (and (eq? type 'markdown-toml) (skipped-value text k limit))])
                 (loop (or next (after-line text k)) entries))))])))

  ;; A TOML value of several lines under another key may hold lines that
  ;; look like keys or tables.
  (define (skipped-value text i limit)
    (let ([end (content-end text i)])
      (let loop ([k i])
        (cond
          [(fx>= k end) #f]
          [(char=? (string-ref text k) #\=)
           (let ([v (skip-blanks text (fx+ k 1) end)])
             (and (fx< v end)
                  (let ([close (case (string-ref text v)
                                 [(#\[ #\{) (flow-end text v limit 'markdown-toml)]
                                 [(#\" #\') (quoted-end text v limit 'markdown-toml)]
                                 [else #f])])
                    (and close (after-line text close)))))]
          [else (loop (fx+ k 1))]))))

  (define (fenced-block text type fence)
    (let ([start (start-of text)])
      (and (line-is? text start fence)
           (let ([inner (after-line text start)])
             (let loop ([k inner])
               (cond
                 [(fx>= k (string-length text)) #f]
                 [(or (line-is? text k fence) (and (eq? type 'markdown-yaml) (line-is? text k "...")))
                  (make-block (read-entries text inner k type) inner (body-after text (after-line text k)))]
                 [(and (eq? type 'markdown-yaml) (not (yaml-line? text k))) #f]
                 [else (loop (after-line text k))]))))))

  (define (leading-block text type start member?)
    (let loop ([k start])
      (if (and (fx< k (string-length text)) (member? k))
          (loop (after-line text k))
          (let ([entries (read-entries text start k type)])
            (and (pair? entries)
                 (let ([after (if (and (eq? type 'text) (rule-line? text k)) (after-line text k) k)])
                   (make-block entries start (body-after text after))))))))

  (define (trimmed-line-is? text i s)
    (line-is? text (skip-blanks text i (content-end text i)) s))

  ;; Org wants a file's property drawer first, so its block follows it. The
  ;; position after the drawer at START, START with none, or #f for a
  ;; drawer that does not end.
  (define (after-drawer text start)
    (if (and (fx< start (string-length text)) (trimmed-line-is? text start ":PROPERTIES:"))
        (let loop ([k (after-line text start)])
          (cond
            [(fx>= k (string-length text)) #f]
            [(trimmed-line-is? text k ":END:") (after-line text k)]
            [else (loop (after-line text k))]))
        start))

  (define (rule-line? text i)
    (and (fx< i (string-length text))
         (let ([end (trimmed-end text i (line-end text i))])
           (and (fx>= (fx- end i) 3)
                (let loop ([k i])
                  (or (fx= k end) (and (char=? (string-ref text k) #\-) (loop (fx+ k 1)))))))))

  (define (find-block text type)
    (case type
      [(markdown-yaml) (fenced-block text type "---")]
      [(markdown-toml) (fenced-block text type "+++")]
      [(org)
       (let ([drawer (after-drawer text (start-of text))])
         (and drawer
              (leading-block text type (body-after text drawer)
                (lambda (k)
                  (let ([i (skip-blanks text k (content-end text k))])
                    (and (starts-at? text i "#") (not (starts-at? text i "#+begin"))))))))]
      [else
       (leading-block text type (start-of text)
         (lambda (k)
           (let-values ([(key after) (key-of text k type)])
             key)))]))

  (define (front-matter-place text type)
    (unless (string? text) (assertion-violation 'front-matter-place "not a string" text))
    (check-type 'front-matter-place type)
    (let ([start (start-of text)])
      (if (eq? type 'org)
          (let ([drawer (after-drawer text start)])
            (if (and drawer (fx> drawer start)) drawer 0))
          0)))

  (define (fenced? text)
    (let* ([start (start-of text)]
           [fence (find (lambda (fence) (line-is? text start fence)) '("---" "+++"))])
      (and fence
           (let loop ([k (after-line text start)])
             (and (fx< k (string-length text))
                  (or (line-is? text k fence)
                      (and (string=? fence "---") (line-is? text k "..."))
                      (loop (after-line text k))))))))

  (define (holds-nul? text)
    (let loop ([i 0])
      (and (fx< i (string-length text))
           (or (char=? (string-ref text i) #\nul) (loop (fx+ i 1))))))

  (define (front-matter-unreadable? text type)
    (unless (string? text) (assertion-violation 'front-matter-unreadable? "not a string" text))
    (check-type 'front-matter-unreadable? type)
    (or (holds-nul? text)
        (and (not (find-block text type))
             (or (fenced? text)
                 (and (eq? type 'org) (not (after-drawer text (start-of text))))))))

  (define (trimmed s)
    (let* ([start (let loop ([k 0])
                    (if (and (fx< k (string-length s)) (char-whitespace? (string-ref s k))) (loop (fx+ k 1)) k))]
           [end (let loop ([k (string-length s)])
                  (if (and (fx> k start) (char-whitespace? (string-ref s (fx- k 1)))) (loop (fx- k 1)) k))])
      (substring s start end)))

  (define (split s separator?)
    (let loop ([i (string-length s)] [end (string-length s)] [parts '()])
      (define (with-part)
        (if (fx< i end) (cons (substring s i end) parts) parts))
      (cond
        [(fx= i 0) (with-part)]
        [(separator? (string-ref s (fx- i 1))) (loop (fx- i 1) (fx- i 1) (with-part))]
        [else (loop (fx- i 1) end parts)])))

  (define (lines-of s)
    (map trimmed (split s (lambda (c) (char=? c #\newline)))))

  (define (joined-lines s)
    (let ([lines (remove "" (lines-of s))])
      (if (null? lines)
          ""
          (apply string-append (car lines) (map (lambda (line) (string-append " " line)) (cdr lines))))))

  (define (hex-char s i n)
    (and (fx<= (fx+ i n) (string-length s))
         (let ([code (string->number (substring s i (fx+ i n)) 16)])
           (and code (integer? code) (exact? code)
                (or (< -1 code #xD800) (< #xDFFF code #x110000))
                (integer->char code)))))

  (define (unescaped s)
    (let ([out (open-output-string)] [n (string-length s)])
      (let loop ([i 0])
        (cond
          [(fx= i n) (get-output-string out)]
          [(and (char=? (string-ref s i) #\\) (fx< (fx+ i 1) n))
           (let* ([c (string-ref s (fx+ i 1))]
                  [digits (case c [(#\x) 2] [(#\u) 4] [(#\U) 8] [else #f])]
                  [code (and digits (hex-char s (fx+ i 2) digits))])
             (cond
               [code (write-char code out) (loop (fx+ i (fx+ 2 digits)))]
               [else
                (case c
                  [(#\\ #\" #\/ #\space) (write-char c out)]
                  [(#\t) (write-char #\tab out)]
                  [(#\n) (write-char #\newline out)]
                  [(#\r) (write-char #\return out)]
                  [(#\b) (write-char #\backspace out)]
                  [(#\f) (write-char #\page out)]
                  [else (write-char #\\ out) (write-char c out)])
                (loop (fx+ i 2))]))]
          [else (write-char (string-ref s i) out) (loop (fx+ i 1))]))))

  (define (doubled-quotes-undone s)
    (let ([out (open-output-string)] [n (string-length s)])
      (let loop ([i 0])
        (cond
          [(fx= i n) (get-output-string out)]
          [else
           (write-char (string-ref s i) out)
           (loop (fx+ i (if (and (char=? (string-ref s i) #\') (fx< (fx+ i 1) n) (char=? (string-ref s (fx+ i 1)) #\')) 2 1)))]))))

  (define (string-value s type)
    (let ([n (string-length s)])
      (define (inside k) (substring s k (fx- n k)))
      (cond
        [(memq type '(org text)) s]
        [(and (eq? type 'markdown-toml) (fx>= n 6) (starts-at? s 0 "\"\"\"")) (unescaped (trimmed (inside 3)))]
        [(and (eq? type 'markdown-toml) (fx>= n 6) (starts-at? s 0 "'''")) (trimmed (inside 3))]
        [(and (fx>= n 2) (char=? (string-ref s 0) #\") (char=? (string-ref s (fx- n 1)) #\"))
         (unescaped (if (eq? type 'markdown-yaml) (joined-lines (inside 1)) (inside 1)))]
        [(and (fx>= n 2) (char=? (string-ref s 0) #\') (char=? (string-ref s (fx- n 1)) #\'))
         (if (eq? type 'markdown-yaml) (doubled-quotes-undone (joined-lines (inside 1))) (inside 1))]
        [(member s '("null" "~")) ""]
        [(eq? type 'markdown-yaml) (joined-lines s)]
        [else s])))

  (define (flow-items s type)
    (let ([n (fx- (string-length s) 1)])
      (let loop ([k 1] [item (open-output-string)] [items '()])
        (define (close)
          (let ([text (trimmed (get-output-string item))])
            (if (string=? text "") items (cons (string-value text type) items))))
        (if (fx>= k n)
            (reverse (close))
            (let ([c (string-ref s k)])
              (cond
                [(char=? c #\,) (let ([items (close)]) (loop (fx+ k 1) (open-output-string) items))]
                [(memv c '(#\" #\'))
                 (let ([end (or (quoted-end s k n type) n)])
                   (put-string item s k (fx- end k))
                   (loop end item items))]
                [(comment-at? s k) (loop (line-end s k) item items)]
                [else (write-char c item) (loop (fx+ k 1) item items)]))))))

  (define (flow? s)
    (and (fx>= (string-length s) 2) (memv (string-ref s 0) '(#\[ #\{)) #t))

  (define (words s brackets?)
    (let ([parts (split s (lambda (c) (or (char-whitespace? c) (memv c '(#\: #\,)))))])
      (if brackets?
          (remove ""
            (map (lambda (word)
                   (list->string (remp (lambda (c) (memv c '(#\[ #\] #\" #\'))) (string->list word))))
                 parts))
          parts)))

  (define (nested-value s)
    (let ([lines (remp (lambda (line) (or (string=? line "") (starts-at? line 0 "#"))) (lines-of s))])
      (cond
        [(null? lines) (values '() "")]
        [(starts-at? (car lines) 0 "-")
         (values (filter values
                   (map (lambda (line)
                          (and (starts-at? line 0 "-")
                               (let ([item (trimmed (substring line 1 (string-length line)))])
                                 (string-value (substring item 0 (before-comment item 0 (string-length item)))
                                               'markdown-yaml))))
                        lines))
                 #f)]
        [else (values #f (joined-lines s))])))

  (define (entry-text text entry)
    (let ([s (substring text (entry-value-start entry) (entry-value-end entry))])
      (values s
              (and (fx> (entry-value-end entry) (content-end text (entry-first-line-start entry)))
                   (let ([start (entry-value-start entry)])
                     (or (fx= start (content-end text (entry-first-line-start entry)))
                         (char=? (string-ref text start) #\#)))))))

  (define (string-of text entry type)
    (let-values ([(s nested?) (entry-text text entry)])
      (cond
        [nested?
         (let-values ([(items scalar) (nested-value s)])
           (if scalar (string-value scalar type) ""))]
        [(and (eq? type 'markdown-yaml) (fx> (string-length s) 0) (memv (string-ref s 0) '(#\| #\>)))
         (let ([lines (lines-of s)])
           (if (null? lines) "" (joined-lines (apply string-append (map (lambda (l) (string-append l "\n")) (cdr lines))))))]
        [(and (eq? type 'markdown-yaml) (fx> (string-length s) 0) (char=? (string-ref s 0) #\#)) ""]
        [else (string-value s type)])))

  (define (keywords-of text entry type)
    (let-values ([(s nested?) (entry-text text entry)])
      (remove ""
        (cond
          [(memq type '(org text)) (words s #t)]
          [nested?
           (let-values ([(items scalar) (nested-value s)])
             (cond
               [items items]
               [(flow? scalar) (flow-items scalar type)]
               [else (words (string-value scalar type) #f)]))]
          [(flow? s) (flow-items s type)]
          [(and (fx> (string-length s) 0) (char=? (string-ref s 0) #\#)) '()]
          [else (words (string-value s type) #f)]))))

  (define (number-of s i n)
    (and (fx<= (fx+ i n) (string-length s))
         (let loop ([k i] [v 0])
           (if (fx= k (fx+ i n))
               v
               (let ([c (string-ref s k)])
                 (and (char<=? #\0 c #\9)
                      (loop (fx+ k 1) (fx+ (fx* v 10) (fx- (char->integer c) 48)))))))))

  (define (date-value s)
    (let* ([s (trimmed s)]
           [org? (and (fx> (string-length s) 0) (memv (string-ref s 0) '(#\[ #\<)) #t)]
           [s (if org? (substring s 1 (string-length s)) s)]
           [n (string-length s)])
      (define (at? k c) (and (fx< k n) (char=? (string-ref s k) c)))
      (define (digit? k) (and (fx< k n) (char<=? #\0 (string-ref s k) #\9)))
      (define (skip k pred) (if (and (fx< k n) (pred (string-ref s k))) (skip (fx+ k 1) pred) k))
      (let ([year (number-of s 0 4)] [month (number-of s 5 2)] [day (number-of s 8 2)])
        (and year month day (at? 4 #\-) (at? 7 #\-)
             (let* ([k 10]
                    [k (if org?
                           (let ([name (skip k char-whitespace?)])
                             (if (and (fx< name n) (char-alphabetic? (string-ref s name)))
                                 (skip name char-alphabetic?)
                                 k))
                           k)]
                    [time (cond [(at? k #\T) (fx+ k 1)] [else (skip k char-whitespace?)])]
                    [time? (and (fx> time k) (digit? time) (at? (fx+ time 2) #\:))]
                    [hour (if time? (number-of s time 2) 0)]
                    [minute (if time? (number-of s (fx+ time 3) 2) 0)]
                    [seconds? (and time? (at? (fx+ time 5) #\:))]
                    [second (if seconds? (number-of s (fx+ time 6) 2) 0)]
                    [k (cond [seconds? (fx+ time 8)] [time? (fx+ time 5)] [else k])]
                    [k (if (at? k #\.) (skip (fx+ k 1) char-numeric?) k)]
                    [zone (skip k char-whitespace?)])
               (define (offset)
                 (cond
                   [(or (at? zone #\Z) (at? zone #\z)) 0]
                   [(or (at? zone #\+) (at? zone #\-))
                    (let* ([hours (number-of s (fx+ zone 1) 2)]
                           [m (if (at? (fx+ zone 3) #\:) (fx+ zone 4) (fx+ zone 3))]
                           [minutes (or (number-of s m 2) 0)])
                      (and hours
                           (* (if (at? zone #\-) -1 1) (+ (* hours 3600) (* minutes 60)))))]
                   [else #f]))
               (and hour minute second
                    (or org? (fx= zone n) (offset))
                    (local-date year month day hour minute second (and (not org?) time? (offset)))))))))

  (define (date-of text entry type)
    (date-value (string-of text entry type)))

  (define (find-entry block key)
    (find (lambda (entry) (eq? (entry-key entry) key)) (block-entries block)))

  (define (read-front-matter text type)
    (unless (string? text) (assertion-violation 'read-front-matter "not a string" text))
    (check-type 'read-front-matter type)
    (let ([block (find-block text type)])
      (and block
           (let ()
             (define (value key read none)
               (cond [(find-entry block key) => (lambda (entry) (read text entry type))] [else none]))
             (list (cons 'title (value 'title string-of #f))
                   (cons 'signature (value 'signature string-of #f))
                   (cons 'identifier (value 'identifier string-of #f))
                   (cons 'keywords (value 'keywords keywords-of '()))
                   (cons 'date (value 'date date-of #f))
                   (cons 'present (map entry-key (block-entries block)))
                   (cons 'end (block-body-start block)))))))

  (define template-order '(title date keywords identifier signature))

  (define (key-prefix type key)
    (case type
      [(org)
       (case key
         [(title) "#+title:      "]
         [(date) "#+date:       "]
         [(keywords) "#+filetags:   "]
         [(identifier) "#+identifier: "]
         [else "#+signature:  "])]
      [(markdown-toml)
       (case key
         [(title) "title      = "]
         [(date) "date       = "]
         [(keywords) "tags       = "]
         [(identifier) "identifier = "]
         [else "signature  = "])]
      [else
       (case key
         [(title) "title:      "]
         [(date) "date:       "]
         [(keywords) "tags:       "]
         [(identifier) "identifier: "]
         [else "signature:  "])]))

  (define (quoted s)
    (let ([out (open-output-string)])
      (write-char #\" out)
      (string-for-each
        (lambda (c)
          (cond
            [(memv c '(#\\ #\")) (write-char #\\ out) (write-char c out)]
            [(or (char<? c #\space) (char=? c #\delete)) (fprintf out "\\u~4,'0x" (char->integer c))]
            [else (write-char c out)]))
        s)
      (write-char #\" out)
      (get-output-string out)))

  (define (joined strings separator)
    (if (null? strings)
        ""
        (apply string-append (car strings) (map (lambda (s) (string-append separator s)) (cdr strings)))))

  (define weekdays '#("Sun" "Mon" "Tue" "Wed" "Thu" "Fri" "Sat"))

  (define (date-string type date)
    (case type
      [(org)
       (format "[~4,'0d-~2,'0d-~2,'0d ~a ~2,'0d:~2,'0d]"
               (date-year date) (date-month date) (date-day date)
               (vector-ref weekdays (date-week-day date)) (date-hour date) (date-minute date))]
      [(text) (format "~4,'0d-~2,'0d-~2,'0d" (date-year date) (date-month date) (date-day date))]
      [else
       (let* ([offset (date-zone-offset date)] [minutes (quotient (abs offset) 60)])
         (format "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d~a~2,'0d:~2,'0d"
                 (date-year date) (date-month date) (date-day date)
                 (date-hour date) (date-minute date) (date-second date)
                 (if (< offset 0) "-" "+") (quotient minutes 60) (remainder minutes 60)))]))

  (define (without-repeats strings)
    (if (null? strings)
        '()
        (cons (car strings) (without-repeats (remove (car strings) (cdr strings))))))

  (define (keyword-slugs keywords)
    (without-repeats (remove "" (map keyword-slug keywords))))

  (define (normalized who key value)
    (define (check ok?) (unless ok? (assertion-violation who "not a value for this field" key value)))
    (case key
      [(title) (check (string? value)) (one-line value)]
      [(keywords) (check (and (list? value) (for-all string? value))) (keyword-slugs value)]
      [(signature) (check (string? value)) (signature-slug value)]
      [(identifier) (check (string? value)) (one-line value)]
      [(date) (check (date? value)) value]
      [else (assertion-violation who "not a field" key)]))

  (define (empty-value? value) (or (equal? value "") (null? value)))

  (define (value-string type key value)
    (define (markdown?) (memq type '(markdown-yaml markdown-toml)))
    (case key
      [(date) (date-string type value)]
      [(keywords)
       (case type
         [(org) (if (null? value) "" (string-append ":" (joined value ":") ":"))]
         [(text) (joined value "  ")]
         [else (string-append "[" (joined (map quoted value) ", ") "]")])]
      [else (if (markdown?) (quoted value) value)]))

  (define (new-front-matter type title date keywords identifier signature)
    (check-type 'new-front-matter type)
    (let ([values (map (lambda (key value) (cons key (normalized 'new-front-matter key value)))
                       template-order
                       (list title date keywords identifier signature))]
          [out (open-output-string)])
      (define fence (case type [(markdown-yaml) "---\n"] [(markdown-toml) "+++\n"] [else ""]))
      (put-string out fence)
      (for-each
        (lambda (field)
          (let ([key (car field)] [value (cdr field)])
            (unless (and (eq? key 'signature) (string=? value ""))
              (put-string out (key-prefix type key))
              (put-string out (value-string type key value))
              (newline out))))
        values)
      (put-string out fence)
      (when (eq? type 'text) (put-string out "---------------------------\n"))
      (newline out)
      (get-output-string out)))

  (define (without-returns s)
    (list->string (remv #\return (string->list s))))

  (define (same-value? text entry type key value)
    (case key
      [(title identifier) (string=? (one-line (string-of text entry type)) value)]
      [(signature) (string=? (signature-slug (string-of text entry type)) value)]
      [(keywords) (equal? (keyword-slugs (keywords-of text entry type)) value)]
      [else
       (let ([old (date-of text entry type)])
         (and old (string=? (date-string type old) (date-string type value))))]))

  (define (removal text entry)
    (let* ([after (after-line text (entry-last-line-end entry))])
      (list (entry-first-line-start entry) after ""
            (without-returns (substring text (entry-first-line-start entry) (entry-last-line-end entry)))
            #f)))

  (define (comment-before-value text entry)
    (let ([start (entry-value-start entry)] [first (content-end text (entry-first-line-start entry))])
      (and (fx< start first)
           (fx> (entry-value-end entry) first)
           (char=? (string-ref text start) #\#)
           (substring text start first))))

  (define (replacement text entry type key value)
    (let* ([start (entry-value-start entry)]
           [end (entry-value-end entry)]
           [new (value-string type key value)]
           [new (cond [(comment-before-value text entry) => (lambda (c) (string-append new " " c))] [else new])]
           [new (if (and (fx= start (entry-after-separator entry))
                         (not (string=? new ""))
                         (not (eq? type 'markdown-toml)))
                    (string-append " " new)
                    new)]
           [new (if (and (fx< end (string-length text)) (char=? (string-ref text end) #\#))
                    (string-append new " ")
                    new)]
           [last (entry-last-line-end entry)])
      (list start end new
            (without-returns (substring text (entry-first-line-start entry) last))
            (without-returns
              (string-append (substring text (entry-first-line-start entry) start) new (substring text end last))))))

  (define (insertion-point text block key)
    (let ([earlier (let loop ([keys template-order] [found #f])
                     (if (eq? (car keys) key)
                         found
                         (loop (cdr keys) (or (find-entry block (car keys)) found))))]
          [later (exists (lambda (k) (find-entry block k)) (cdr (memq key template-order)))])
      (cond
        [earlier (values (after-line text (entry-last-line-end earlier)) (entry-last-line-end earlier))]
        [later (values (entry-first-line-start later) (entry-last-line-end later))]
        [else (values (block-first-line block) (block-first-line block))])))

  (define (insertion text block type key value)
    (let-values ([(at near) (insertion-point text block key)])
      (let* ([line (string-append (key-prefix type key) (value-string type key value))]
             [eol (if (let ([end (line-end text near)])
                        (and (fx> end 0) (char=? (string-ref text (fx- end 1)) #\return)))
                      "\r\n"
                      "\n")]
             [open? (and (fx= at (string-length text))
                         (fx> at 0)
                         (not (char=? (string-ref text (fx- at 1)) #\newline)))])
        (list at at (if open? (string-append eol line) (string-append line eol)) #f line))))

  ;; Apart, two lines added at one place would end up in reverse order.
  (define (merged edits)
    (fold-right
      (lambda (edit rest)
        (if (and (pair? rest)
                 (fx= (car edit) (cadr edit))
                 (fx= (car (car rest)) (cadr (car rest)))
                 (fx= (car edit) (car (car rest))))
            (let ([next (car rest)])
              (cons (list (car edit) (car edit)
                          (string-append (caddr edit) (caddr next))
                          #f
                          (string-append (list-ref edit 4) "\n" (list-ref next 4)))
                    (cdr rest)))
            (cons edit rest)))
      '()
      edits))

  ;; Edits are made last first. Of two at one place, one that removes text
  ;; goes first, then an added line, so a value written there comes before
  ;; the line.
  (define (later-edit? a b)
    (define (added? edit) (not (list-ref edit 3)))
    (or (fx> (car a) (car b))
        (and (fx= (car a) (car b))
             (or (fx> (cadr a) (cadr b))
                 (and (fx= (cadr a) (cadr b)) (added? a) (not (added? b)))))))

  (define (edit-front-matter text type fields)
    (unless (string? text) (assertion-violation 'edit-front-matter "not a string" text))
    (check-type 'edit-front-matter type)
    (unless (and (list? fields) (for-all pair? fields)
                 (for-all (lambda (field) (memq (car field) template-order)) fields))
      (assertion-violation 'edit-front-matter "not an alist of fields" fields))
    (let ([block (find-block text type)])
      (if (not block)
          '()
          (let loop ([keys template-order] [changes '()] [insertions '()])
            (if (null? keys)
                (list-sort later-edit? (append changes (merged (reverse insertions))))
                (let* ([key (car keys)]
                       [field (assq key fields)]
                       [value (and field (normalized 'edit-front-matter key (cdr field)))]
                       [entry (and field (find-entry block key))])
                  (cond
                    [(not field) (loop (cdr keys) changes insertions)]
                    [(not entry)
                     (loop (cdr keys) changes
                           (if (empty-value? value)
                               insertions
                               (cons (insertion text block type key value) insertions)))]
                    [(same-value? text entry type key value) (loop (cdr keys) changes insertions)]
                    [(and (eq? key 'signature) (string=? value ""))
                     (loop (cdr keys) (cons (removal text entry) changes) insertions)]
                    [else
                     (loop (cdr keys) (cons (replacement text entry type key value) changes) insertions)]))))))))
