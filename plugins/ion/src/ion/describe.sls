(library (ion describe)
  (export describe-docs describe-markdown entry-markdown doc-comment join)
  (import (chezscheme))

  (define (ref v . keys)
    (let loop ([v v] [keys keys])
      (cond
        [(null? keys) v]
        [(and (list? v) (assoc (car keys) v)) => (lambda (p) (loop (cdr p) (cdr keys)))]
        [else #f])))

  (define (items v) (if (vector? v) (vector->list v) '()))

  (define (text v) (if (string? v) v ""))

  (define (empty? s) (string=? (text s) ""))

  (define (join strings separator)
    (if (null? strings) "" (apply string-append (car strings) (fold-right (lambda (s rest) (cons* separator s rest)) '() (cdr strings)))))

  (define (concat strings) (apply string-append strings))

  (define (lines s)
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
        [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
        [else (loop (fx+ i 1) start acc)])))

  (define (prefix? prefix s)
    (and (fx<= (string-length prefix) (string-length s)) (string=? prefix (substring s 0 (string-length prefix)))))

  (define (find-from s part i)
    (let ([n (string-length s)] [m (string-length part)])
      (let loop ([i i])
        (cond
          [(fx> (fx+ i m) n) #f]
          [(string=? part (substring s i (fx+ i m))) i]
          [else (loop (fx+ i 1))]))))

  (define (blanks s) (let loop ([i 0]) (if (and (fx< i (string-length s)) (char=? (string-ref s i) #\space)) (loop (fx+ i 1)) i)))

  (define (ascii-lower? c) (char<=? #\a c #\z))

  (define (ascii-alphanumeric? c) (or (ascii-lower? c) (char<=? #\A c #\Z) (char<=? #\0 c #\9)))

  (define (field-line line)
    (let ([n (string-length line)])
      (and (fx> n 0) (ascii-lower? (string-ref line 0))
           (let loop ([i 1])
             (cond
               [(fx= i n) #f]
               [(char=? (string-ref line i) #\:)
                (let ([j (if (and (fx< (fx+ i 1) n) (char=? (string-ref line (fx+ i 1)) #\space)) (fx+ i 2) (fx+ i 1))])
                  (cons (substring line 0 i) (substring line j n)))]
               [(ascii-alphanumeric? (string-ref line i)) (loop (fx+ i 1))]
               [else #f])))))

  (define (bullet line)
    (let ([n (string-length line)])
      (cond
        [(and (fx>= n 2) (memv (string-ref line 0) '(#\- #\*)) (char=? (string-ref line 1) #\space)) (substring line 2 n)]
        [else
         (let loop ([i 0])
           (cond
             [(and (fx< i n) (char<=? #\0 (string-ref line i) #\9)) (loop (fx+ i 1))]
             [(and (fx> i 0) (fx< (fx+ i 1) n) (char=? (string-ref line i) #\.) (char=? (string-ref line (fx+ i 1)) #\space))
              (substring line (fx+ i 2) n)]
             [else #f]))])))

  ;; Ion's editors read a doc comment as prose blocks and fields. A blank
  ;; line ends both. A line indented two spaces or more continues the
  ;; field above it, else a list item, else it is code. Returns the
  ;; blocks, each (text line ...), (list item ...) or (code line ...), and
  ;; the fields, each (key value code-line ...). A list's items are kept as
  ;; their lines, last first, until all are read.
  (define (doc-comment s)
    (let loop ([ls (lines (text s))] [blocks '()] [fields '()] [block #f] [field #f])
      (define (unindented line) (substring line 2 (string-length line)))
      (if (null? ls)
          (values (reverse (map (lambda (b)
                                  (cons (car b)
                                        (reverse (if (eq? (car b) 'list) (map (lambda (item) (join (reverse item) " ")) (cdr b)) (cdr b)))))
                                blocks))
                  (reverse (map (lambda (f) (cons* (car f) (cadr f) (reverse (cddr f)))) fields)))
          (let* ([line (car ls)] [rest (cdr ls)] [n (blanks line)]
                 [indented? (and (fx>= n 2) (fx< n (string-length line)))])
            (cond
              [(fx= (string-length (string-trim line)) 0) (loop rest blocks fields #f #f)]
              [(and (not indented?) (field-line line))
               => (lambda (f) (let ([new (list (car f) (cdr f))]) (loop rest blocks (cons new fields) #f new)))]
              [(and indented? field)
               (set-cdr! (cdr field) (cons (unindented line) (cddr field)))
               (loop rest blocks fields block field)]
              [(bullet line)
               => (lambda (item)
                    (if (and block (eq? (car block) 'list))
                        (begin (set-cdr! block (cons (list item) (cdr block))) (loop rest blocks fields block #f))
                        (let ([new (list 'list (list item))]) (loop rest (cons new blocks) fields new #f))))]
              [(and indented? block (eq? (car block) 'list))
               (set-car! (cdr block) (cons (string-trim line) (cadr block)))
               (loop rest blocks fields block #f)]
              [else
               (let ([kind (if indented? 'code 'text)] [line (if indented? (unindented line) line)])
                 (if (and block (eq? (car block) kind))
                     (begin (set-cdr! block (cons line (cdr block))) (loop rest blocks fields block #f))
                     (let ([new (list kind line)]) (loop rest (cons new blocks) fields new #f))))])))))

  (define (string-trim s)
    (let* ([n (string-length s)]
           [a (let loop ([i 0]) (if (and (fx< i n) (char-whitespace? (string-ref s i))) (loop (fx+ i 1)) i))]
           [b (let loop ([i n]) (if (and (fx> i a) (char-whitespace? (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
      (substring s a b)))

  (define (trim-end s)
    (let loop ([n (string-length s)])
      (if (and (fx> n 0) (char-whitespace? (string-ref s (fx- n 1)))) (loop (fx- n 1)) (substring s 0 n))))

  (define (markup-char? c) (memv c '(#\\ #\* #\_ #\[ #\] #\< #\> #\| #\~ #\# #\&)))

  (define (escape-with escaped? s)
    (call-with-string-output-port
      (lambda (out)
        (string-for-each
          (lambda (c)
            (when (escaped? c) (put-char out #\\))
            (put-char out c))
          s))))

  ;; Backquotes are kept: Ion's doc comments write code between them.
  (define (escape s) (escape-with markup-char? s))

  (define (escape-all s) (escape-with (lambda (c) (or (char=? c #\`) (markup-char? c))) s))

  ;; A line that starts like a list item, a heading underline or a number
  ;; followed by a dot would be read as one.
  (define (line-safe line)
    (let ([n (string-length line)])
      (define (digits i) (if (and (fx< i n) (char<=? #\0 (string-ref line i) #\9)) (digits (fx+ i 1)) i))
      (cond
        [(and (fx> n 0) (memv (string-ref line 0) '(#\- #\+ #\=))) (string-append "\\" line)]
        [(let ([i (digits 0)]) (and (fx> i 0) (fx< i n) (memv (string-ref line i) '(#\. #\))) i))
         => (lambda (i) (string-append (substring line 0 i) "\\" (substring line i n)))]
        [else line])))

  (define (paragraph s)
    (if (string=? (string-trim s) "") "" (string-append (join (map line-safe (lines s)) "\n") "\n\n")))

  (define (one-line s)
    (let loop ([i 0] [acc '()])
      (cond
        [(fx= i (string-length s)) (list->string (reverse acc))]
        [(and (char=? (string-ref s i) #\\) (fx< (fx+ i 1) (string-length s)) (char=? (string-ref s (fx+ i 1)) #\newline))
         (loop (fx+ i 2) (cons #\space acc))]
        [(memv (string-ref s i) '(#\newline #\return)) (loop (fx+ i 1) (cons #\space acc))]
        [else (loop (fx+ i 1) (cons (string-ref s i) acc))])))

  (define (longest-backquotes s)
    (let loop ([i 0] [run 0] [longest 0])
      (cond
        [(fx= i (string-length s)) (fxmax run longest)]
        [(char=? (string-ref s i) #\`) (loop (fx+ i 1) (fx+ run 1) longest)]
        [else (loop (fx+ i 1) 0 (fxmax run longest))])))

  ;; Markdown ends code at the first run of backquotes as long as the one
  ;; that opened it, and reads a pair with nothing between as text.
  (define (code s)
    (let* ([s (text s)] [n (longest-backquotes s)] [marks (make-string (fx+ n 1) #\`)])
      (cond
        [(string=? s "") ""]
        [(fx= n 0) (string-append marks s marks)]
        [else (string-append marks " " s " " marks)])))

  (define (bold-code s) (if (empty? s) "" (string-append "**" (code s) "**")))

  (define (fenced s . language)
    (let ([marks (make-string (fxmax 3 (fx+ (longest-backquotes s) 1)) #\`)])
      (string-append marks (if (pair? language) (car language) "ion") "\n" s "\n" marks "\n\n")))

  ;; The inline marks of an entry's strings, the ones Ion's editors read;
  ;; all other text is shown as it is.
  (define (inline s)
    (let ([n (string-length s)] [out '()])
      (define (put! x) (set! out (cons x out)))
      (define (at? i part) (and (fx<= (fx+ i (string-length part)) n) (string=? part (substring s i (fx+ i (string-length part))))))
      (define (word? c) (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))
      (define (run i c) (if (and (fx< i n) (char=? (string-ref s i) c)) (run (fx+ i 1) c) i))
      (define (within i j) (substring s i j))
      (define (literal i)
        (let* ([a (run i #\`)] [b (let loop ([b a]) (if (and (fx< b n) (not (char=? (string-ref s b) #\`))) (loop (fx+ b 1)) b))])
          (and (fx> b a) (fx< b n) (cons (code (within a b)) (run b #\`)))))
      (define (paired i mark make)
        (let ([end (find-from s mark (fx+ i 3))])
          (and end (not (find-from (within (fx+ i 2) end) "\n" 0))
               (cons (string-append make (inline (within (fx+ i 2) end)) make) (fx+ end 2)))))
      (define (emphasis i)
        (let ([end (find-from s "*" (fx+ i 1))])
          (and end
               (not (and (fx> i 0) (let ([c (string-ref s (fx- i 1))]) (or (word? c) (char=? c #\*)))))
               (not (char-whitespace? (string-ref s (fx+ i 1))))
               (not (char-whitespace? (string-ref s (fx- end 1))))
               (not (and (fx< (fx+ end 1) n) (let ([c (string-ref s (fx+ end 1))]) (or (word? c) (char=? c #\*)))))
               (cons (string-append "*" (inline (within (fx+ i 1) end)) "*") (fx+ end 1)))))
      (define (cross-reference i)
        (let ([end (find-from s "]]" (fx+ i 3))])
          (and end (not (find-from (within (fx+ i 2) end) "]" 0))
               (let ([name (within (fx+ i 2) end)])
                 (cons (code (if (prefix? "term:" name) (substring name 5 (string-length name)) name)) (fx+ end 2))))))
      (define (link i)
        (let ([close (find-from s "]" (fx+ i 1))])
          (and close (fx> close (fx+ i 1)) (at? close "](")
               (let ([end (find-from s ")" (fx+ close 2))])
                 (and end
                      (let ([address (within (fx+ close 2) end)])
                        (and (or (prefix? "http://" address) (prefix? "https://" address))
                             (not (exists char-whitespace? (string->list address)))
                             (cons (string-append "[" (inline (within (fx+ i 1) close)) "](" address ")") (fx+ end 1)))))))))
      (let loop ([i 0])
        (when (fx< i n)
          (let* ([c (string-ref s i)]
                 [found (case c
                          [(#\`) (literal i)]
                          [(#\*) (if (at? i "**") (paired i "**" "**") (and (fx< (fx+ i 1) n) (not (char=? (string-ref s (fx+ i 1)) #\*)) (emphasis i)))]
                          [(#\~) (and (at? i "~~") (paired i "~~" "~~"))]
                          [(#\[) (if (at? i "[[") (cross-reference i) (link i))]
                          [(#\\) (and (fx< (fx+ i 1) n) (memv (string-ref s (fx+ i 1)) '(#\\ #\* #\` #\~ #\[ #\]))
                                      (cons (escape-all (string (string-ref s (fx+ i 1)))) (fx+ i 2)))]
                          [(#\newline)
                           ;; A line break of prose is a space, but before an
                           ;; indented line it is part of what the line says.
                           (cons (cond
                                   [(at? (fx+ i 1) "\n") "\n\n"]
                                   [(or (at? (fx+ i 1) " ") (at? (fx+ i 1) "\t")) "\\\n"]
                                   [else " "])
                                 (fx+ i 1))]
                          [else #f])])
            (if found
                (begin (put! (car found)) (loop (cdr found)))
                (begin (put! (escape-all (string c))) (loop (fx+ i 1)))))))
      (concat (reverse out))))

  ;; An element is its name, perhaps its attributes, and what is inside; of
  ;; one not listed only the inside shows.
  (define (node v)
    (cond
      [(string? v) (escape-all v)]
      [(not (vector? v)) ""]
      [(or (fx= (vector-length v) 0) (not (string? (vector-ref v 0)))) (concat (map node (items v)))]
      [else
       (let* ([name (vector-ref v 0)] [rest (cdr (items v))]
              [attributes (if (and (pair? rest) (list? (car rest))) (car rest) '())]
              [body (concat (map node (if (and (pair? rest) (list? (car rest))) (cdr rest) rest)))])
         (define (wrap mark) (if (string=? body "") "" (string-append mark body mark)))
         (cond
           [(string=? name "strong") (wrap "**")]
           [(string=? name "em") (wrap "*")]
           [(string=? name "del") (wrap "~~")]
           [(string=? name "br") "\\\n"]
           [(string=? name "img") (escape-all (text (ref attributes "alt")))]
           [(and (string=? name "a") (let ([href (text (ref attributes "href"))]) (or (prefix? "http://" href) (prefix? "https://" href))))
            (string-append "[" body "](" (ref attributes "href") ")")]
           [(string=? name "code") (code (let inside ([v v]) (cond [(string? v) v] [(vector? v) (concat (map inside (cdr (items v))))] [else ""])))]
           [else body]))]))

  (define (words v)
    (cond
      [(string? v) (inline v)]
      [(vector? v) (concat (map node (items v)))]
      [else ""]))

  ;; A line break would end a cell's row.
  (define (cell s) (one-line s))

  (define (table header rows . alignments)
    (define (row cells) (string-append "| " (join (map cell cells) " | ") " |\n"))
    (define (rule i)
      (let ([a (and (pair? alignments) (fx< i (length (car alignments))) (list-ref (car alignments) i))])
        (cond [(equal? a "center") ":---:"] [(equal? a "right") "---:"] [(equal? a "left") ":---"] [else "---"])))
    (if (null? rows)
        ""
        (apply string-append (row header)
               (row (map rule (iota (length header))))
               (append (map row rows) '("\n")))))

  (define (quoted s)
    (string-append (join (map (lambda (l) (if (string=? l "") ">" (string-append "> " l))) (lines (trim-end s))) "\n") "\n\n"))

  ;; The lines under an item's first are indented to stay inside it.
  (define (list-block marker-of bodies)
    (define (item body marker)
      (let ([ls (lines (trim-end body))] [pad (make-string (string-length marker) #\space)])
        (string-append marker (join (cons (car ls) (map (lambda (l) (if (string=? l "") "" (string-append pad l))) (cdr ls))) "\n"))))
    (string-append (join (map item bodies (map marker-of (iota (length bodies)))) "\n") "\n\n"))

  (define (example-text b)
    (define (given key) (let ([v (ref b key)]) (and (string? v) v)))
    (let ([body (text (ref b "body"))]
          [result (cond
                    [(given "result") => (lambda (v) v)]
                    [(given "error") => (lambda (v) (string-append "error " v))]
                    [(given "matches") => (lambda (v) (string-append "a value that matches " v))]
                    [else #f])])
      (if result (string-append body "\n;; => " (join (lines result) "\n;;    ")) body)))

  (define (plain-example? b)
    (and (member (ref b "kind") '("example" "step")) (not (ref b "title")) (not (ref b "include"))))

  ;; The parts of a list of blocks, each a piece of Markdown; examples that
  ;; follow each other share one block of code, which is shorter.
  (define (block-pieces found)
    (let loop ([bs (items found)] [examples '()] [pieces '()])
      (define (flushed)
        (if (null? examples) pieces (cons (fenced (join (reverse examples) "\n")) pieces)))
      (cond
        [(null? bs) (reverse (flushed))]
        [(plain-example? (car bs)) (loop (cdr bs) (cons (example-text (car bs)) examples) pieces)]
        [else (loop (cdr bs) '() (cons (block (car bs)) (flushed)))])))

  (define (blocks found) (concat (block-pieces found)))

  (define (titled title body) (string-append (paragraph (string-append "**" (one-line (words title)) "**")) (blocks body)))

  (define (file-names names depth)
    (concat (map (lambda (n)
                   (if (vector? n)
                       (string-append (make-string depth #\space) "- " (escape-all (text (vector-ref n 0))) "/\n"
                                      (file-names (list->vector (cdr (items n))) (fx+ depth 2)))
                       (string-append (make-string depth #\space) "- " (escape-all (text n)) "\n")))
                 (items names))))

  (define (block b)
    (let ([kind (ref b "kind")] [body (ref b "body")])
      (define (is? k) (equal? kind k))
      (cond
        [(is? "text") (paragraph (words body))]
        [(is? "try") (paragraph (string-append "*Try it:* " (words body)))]
        [(is? "section") (string-append "#### " (one-line (words (ref b "title"))) "\n\n" (blocks body))]
        [(is? "details") (titled (ref b "title") body)]
        [(is? "figure") (string-append (blocks body) (paragraph (string-append "*" (one-line (words (ref b "caption"))) "*")))]
        [(is? "list")
         (let ([start (ref b "start")] [entries (items (ref b "items"))])
           (list-block
             (lambda (i) (if start (format "~a. " (+ start i)) "- "))
             (map (lambda (item)
                    (string-append (if (assoc "done" (if (list? item) item '())) (if (eq? (ref item "done") #t) "☑ " "☐ ") "")
                                   (blocks (ref item "body"))))
                  entries)))]
        [(is? "table")
         (table (map (lambda (c) (one-line (words c))) (items (ref b "head")))
                (map (lambda (row) (map (lambda (c) (one-line (words c))) (items row))) (items (ref b "rows")))
                (items (ref b "align")))]
        [(is? "code") (fenced (text (ref b "text")) (if (equal? (ref b "language") "ion") "ion" ""))]
        [(is? "formula") (fenced (text (ref b "text")) "")]
        [(is? "image") (paragraph (string-append (words (ref b "alt")) " (" (words (ref b "src")) ")"))]
        [(is? "quote")
         (quoted (string-append (blocks body) (if (ref b "by") (paragraph (string-append "*" (one-line (words (ref b "by"))) "*")) "")))]
        [(is? "alert") (quoted (string-append (paragraph (string-append "**" (escape-all (text (ref b "name"))) "**")) (blocks body)))]
        [(is? "footnote") (string-append (paragraph (string-append (escape-all (text (ref b "name"))) ":")) (blocks body))]
        [(is? "html") (paragraph (node (ref b "node")))]
        [(is? "terms")
         (list-block (lambda (i) "- ")
           (map (lambda (term)
                  (let ([body (items (ref term "body"))] [name (string-append "**" (escape-all (text (ref term "name"))) "**")])
                    (if (and (pair? body) (null? (cdr body)) (equal? (ref (car body) "kind") "text"))
                        (string-append name ": " (words (ref (car body) "body")))
                        (string-append name "\n\n" (blocks (ref term "body"))))))
                (items (ref b "terms"))))]
        [(is? "tabs") (concat (map (lambda (tab) (titled (ref tab "title") (ref tab "body"))) (items (ref b "tabs"))))]
        [(is? "files") (string-append (file-names (ref b "files") 0) "\n")]
        [(is? "index") (paragraph (string-append "*All " (words (ref b "of")) "*"))]
        [(is? "line") "---\n\n"]
        [(or (is? "example") (is? "step"))
         (string-append
           (if (ref b "title") (paragraph (words (ref b "title"))) "")
           (if (ref b "include") (paragraph (string-append "*" (words (ref b "include")) "*")) (fenced (example-text b))))]
        [(is? "examples")
         (string-append (if (ref b "setup") (fenced (text (ref b "setup"))) "") (blocks (ref b "examples")))]
        [(vector? body) (blocks body)]
        [(string? body) (paragraph (words body))]
        [(ref b "text") => (lambda (t) (paragraph (words t)))]
        [else ""])))

  (define (cell-text found)
    (join (filter (lambda (s) (not (string=? s "")))
            (map (lambda (b)
                   (let ([body (ref b "body")])
                     (cond
                       [(string? body) (one-line (words body))]
                       [(vector? body) (cell-text body)]
                       [(ref b "text") => (lambda (t) (one-line (words t)))]
                       [else (one-line (trim-end (block b)))])))
                 (items found)))
          " "))

  (define (find-schema schemas type)
    (let ([type (text type)])
      (and (fx> (string-length type) 1) (char=? (string-ref type 0) #\$)
           (find (lambda (s) (equal? (ref s "name") (substring type 1 (string-length type)))) schemas))))

  (define (schema-type schemas type)
    (let ([schema (find-schema schemas type)])
      (and schema (string? (ref schema "type")) (ref schema "type"))))

  (define (schema-block title schema)
    (let-values ([(prose-blocks fields) (doc-comment (ref schema "doc"))])
      (let ([described (member-docs fields "fields")])
        (string-append
          "#### " (escape title) "\n\n"
          (prose prose-blocks)
          (if (vector? (ref schema "fields"))
              (let ([members (items (ref schema "fields"))])
                (string-append
                  (if (exists (lambda (f) (assoc (ref f "name") described)) members)
                      (table '("Member" "Type" "Description")
                        (map (lambda (f)
                               (list (code (ref f "name")) (escape (text (ref f "type")))
                                     (let ([d (assoc (ref f "name") described)]) (if d (escape (cdr d)) ""))))
                             members))
                      (table '("Member" "Type") (map (lambda (f) (list (code (ref f "name")) (escape (text (ref f "type"))))) members)))
                  (if (eq? (ref schema "closed") #t) "" "Other members are allowed.\n\n")))
              (fenced (text (ref schema "type"))))))))

  ;; A part without a name is a bracket or a lone ..., which names no
  ;; argument.
  (define-record-type part (fields shown name marker?))

  (define (command-parts sig)
    (map (lambda (p) (make-part (text (ref p "text")) (text (ref p "name")) (eq? (ref p "marker") #t)))
         (filter (lambda (p) (not (empty? (ref p "text")))) (items (ref sig "parts")))))

  (define (entry-arg a)
    (let* ([name (text (ref a "name"))] [type (text (ref a "type"))] [default (ref a "default")]
           [shown (string-append (if (eq? (ref a "many") #t) "..." "") name
                                 (if (or (string=? type "") (string=? type "any")) "" (string-append ":" type)))])
      (cond
        [(string? default) (string-append "[" shown " = " default "]")]
        [(eq? (ref a "optional") #t) (string-append "[" shown "]")]
        [else shown])))

  ;; Arguments after the rest argument, or a lone ..., are given by name.
  (define (entry-parts args)
    (let loop ([args (items args)] [before #f] [acc '()])
      (if (null? args)
          (reverse acc)
          (let* ([a (car args)]
                 [divided (and (eq? (ref a "named") #t)
                               (not (and before (or (eq? (ref before "named") #t) (eq? (ref before "many") #t)))))]
                 [acc (if divided (cons (make-part "..." "" #f) acc) acc)])
            (if (ref a "group")
                (let ([open (if (let ([m (ref a "minimum")]) (and m (> m 0))) "(" "[")]
                      [close (string-append (if (let ([m (ref a "minimum")]) (and m (> m 0))) ")" "]")
                                            (if (eqv? (ref a "maximum") 1) "" "…"))])
                  (loop (cdr args) a
                        (cons (make-part close "" #f)
                              (append (reverse (entry-parts (ref a "group"))) (cons (make-part open "" #f) acc)))))
                (loop (cdr args) a
                      (cons (make-part (if (eq? (ref a "word") #t) (text (ref a "name")) (entry-arg a))
                                       (text (ref a "name")) (eq? (ref a "word") #t))
                            acc)))))))

  (define (flat-args args)
    (apply append (map (lambda (a) (if (ref a "group") (flat-args (ref a "group")) (list a))) (items args))))

  (define (signature-line head parts result argument)
    (string-append
      head
      (concat
        (map (lambda (part)
               (let ([shown (part-shown part)] [name (part-name part)])
                 (string-append " "
                   (cond
                     [(string=? name "") (escape shown)]
                     [(and (not (part-marker? part)) (string=? name argument) (not (string=? argument "")))
                      (string-append "**" (code shown) "**")]
                     [else (code shown)]))))
             parts))
      (if (empty? result) "" (string-append " → " (code result)))))

  (define (overloads path signatures parts-of)
    (if (null? signatures)
        ""
        (string-append (if (null? (cdr signatures)) "Other overload:\n\n" "Other overloads:\n\n")
          (concat (map (lambda (s) (string-append "- " (signature-line (code path) (parts-of s) (ref s "result") "") "\n")) signatures))
          "\n")))

  (define-record-type argument-row (fields name marked? type description schema?))

  ;; The table shows only where it adds to the signature: a description, or
  ;; what a schema's name stands for.
  (define (argument-table rows)
    (let ([descriptions? (exists (lambda (r) (not (string=? (argument-row-description r) ""))) rows)]
          [types? (exists (lambda (r) (not (member (argument-row-type r) '("any" "any…")))) rows)])
      (if (or descriptions? (exists argument-row-schema? rows))
          (table (append '("Argument") (if types? '("Type") '()) (if descriptions? '("Description") '()))
            (map (lambda (r)
                   (append
                     (list (let ([name (escape (argument-row-name r))])
                             (if (argument-row-marked? r) (string-append "**" name "**") name)))
                     (if types? (list (escape (argument-row-type r))) '())
                     (if descriptions? (list (argument-row-description r)) '())))
                 rows))
          "")))

  (define (argument-type a schemas fallback)
    (let ([schema (schema-type schemas (ref a "type"))])
      (string-append
        (or schema (and (not (empty? (ref a "type"))) (ref a "type")) "any")
        (if (eq? (ref a "many") #t) "…" "")
        (cond
          [(not (empty? (ref a fallback))) (string-append " = " (ref a fallback))]
          [(eq? (ref a "optional") #t) ", optional"]
          [else ""]))))

  ;; One row per name, as test and arm repeat in if.
  (define (argument-rows args marker-key fallback-key argument schemas describe)
    (let loop ([args (filter (lambda (a) (not (eq? (ref a marker-key) #t))) args)] [seen '()] [rows '()])
      (if (null? args)
          (reverse rows)
          (let* ([a (car args)] [name (text (ref a "name"))])
            (if (member name seen)
                (loop (cdr args) seen rows)
                (loop (cdr args) (cons name seen)
                      (cons (make-argument-row name (string=? name argument) (argument-type a schemas fallback-key) (describe name)
                                               (and (schema-type schemas (ref a "type")) #t))
                            rows)))))))

  ;; A field with nothing after its colon groups a name: description line
  ;; for each member below it, and more indented lines continue it.
  (define (member-docs fields group)
    (let loop ([ls (apply append (map (lambda (f) (if (and (string=? (car f) group) (string=? (cadr f) "")) (cddr f) '())) fields))]
               [acc '()])
      (if (null? ls)
          (reverse (map (lambda (m) (cons (car m) (join (reverse (cdr m)) " "))) acc))
          (let* ([line (car ls)]
                 [colon (find-from line ":" 0)])
            (cond
              [(and colon (fx= (blanks line) 0) (fx> colon 0) (not (exists char-whitespace? (string->list (substring line 0 colon)))))
               (let ([description (string-trim (substring line (fx+ colon 1) (string-length line)))])
                 (loop (cdr ls) (cons (list (substring line 0 colon) description) acc)))]
              [(pair? acc) (loop (cdr ls) (cons (cons* (car (car acc)) (string-trim line) (cdr (car acc))) (cdr acc)))]
              [else (loop (cdr ls) acc)])))))

  (define (named title singular entries)
    (cond
      [(null? entries) ""]
      [(null? (cdr entries))
       (let ([name (car (car entries))] [description (cdr (car entries))])
         (paragraph (string-append "**" singular "** " (code name) (if (string=? description "") "" (string-append ": " description)))))]
      [else (string-append "#### " title "\n\n"
              (table (list singular "Description") (map (lambda (e) (list (code (car e)) (cdr e))) entries)))]))

  (define (entry-named title singular found)
    (named title singular (map (lambda (e) (cons (text (ref e "name")) (cell-text (ref e "body")))) (items found))))

  (define (links docs)
    (define (line title names)
      (if (null? names) '() (list (string-append title " " (join (map (lambda (n) (code (text n))) names) ", ")))))
    (define (one key) (if (empty? (ref docs key)) '() (list (ref docs key))))
    (let ([all (append (line "Why?" (one "why"))
                       (line "Guide:" (one "guide"))
                       (line "Names" (items (ref docs "names")))
                       (line "See also" (items (ref docs "see")))
                       (line "Linked from" (items (ref docs "linkedFrom")))
                       (line "Used in" (items (ref docs "files")))
                       (if (empty? (ref docs "since")) '() (list (string-append "Since " (words (ref docs "since"))))))])
      (if (null? all) "" (string-append (join all "\\\n") "\n\n"))))

  (define (example-section found)
    (let ([pieces (block-pieces found)])
      (if (null? pieces)
          ""
          (string-append (if (null? (cdr pieces)) "" "#### Examples\n\n") (concat pieces)))))

  ;; COMMAND is the same definition with its schemas and the signature in
  ;; use, or #f.
  (define (entry-markdown path argument docs command)
    (let* ([signatures (items (ref docs "signatures"))]
           [known (if command (items (ref command "signatures")) '())]
           [active-index (let loop ([k known] [i 0]) (cond [(null? k) 0] [(eq? (ref (car k) "active") #t) i] [else (loop (cdr k) (fx+ i 1))]))]
           [active (and (fx< active-index (length signatures)) (list-ref signatures active-index))]
           [others (if active (remq active signatures) '())]
           [schemas (if command (items (ref command "schemas")) '())]
           [argument (text argument)]
           [kind (text (ref docs "kind"))]
           [head (bold-code path)]
           [grant (and active (ref active "grant"))]
           [described (map (lambda (e) (cons (text (ref e "name")) (cell-text (ref e "body")))) (items (ref docs "args")))])
      (string-append
        (paragraph
          (string-append
            (if active (signature-line head (entry-parts (ref active "args")) (ref active "result") argument) head)
            (if (string=? kind "") "" (string-append " *" (escape kind) "*"))))
        (cond
          [(not (empty? (ref docs "schema"))) (fenced (ref docs "schema"))]
          [(not (empty? (ref docs "type"))) (fenced (ref docs "type"))]
          [else ""])
        (if (ref docs "deprecated") (quoted (paragraph (string-append "**Deprecated:** " (words (ref docs "deprecated"))))) "")
        (cond
          [(eq? (ref docs "experimental") #t) "*Experimental*\n\n"]
          [(eq? (ref docs "draft") #t) "*Draft*\n\n"]
          [else ""])
        (if (empty? (ref docs "summary")) "*No documentation*\n\n" (paragraph (words (ref docs "summary"))))
        (blocks (ref docs "body"))
        (if active
            (argument-table
              (argument-rows (flat-args (ref active "args")) "word" "default" argument schemas
                (lambda (name) (cond [(assoc name described) => cdr] [else ""]))))
            "")
        (if (empty? grant) "" (string-append "Needs the " (code grant) " grant.\n\n"))
        (entry-named "Fields" "Field" (ref docs "fields"))
        (example-section (ref docs "examples"))
        (entry-named "Errors" "Error" (ref docs "errors"))
        (concat (map (lambda (s) (schema-block (string-append "$" (text (ref s "name"))) s))
                     (filter (lambda (s) (vector? (ref s "fields"))) schemas)))
        (overloads path others (lambda (s) (entry-parts (ref s "args"))))
        (links docs)
        (concat (map (lambda (other) (string-append "---\n\n" (entry-markdown path "" other #f))) (items (ref docs "also")))))))

  (define (prose found)
    (concat
      (map (lambda (b)
             (case (car b)
               [(text) (paragraph (escape (join (cdr b) " ")))]
               [(list) (string-append (concat (map (lambda (i) (string-append "- " (escape i) "\n")) (cdr b))) "\n")]
               [else (fenced (join (cdr b) "\n"))]))
           found)))

  (define (field-text f) (join (filter (lambda (s) (not (string=? s ""))) (cons (cadr f) (cddr f))) "\n"))

  (define (command-section c)
    (let* ([path (text (ref c "path"))] [argument (text (ref c "argument"))] [schemas (items (ref c "schemas"))]
           [signatures (items (ref c "signatures"))]
           [active (or (find (lambda (s) (eq? (ref s "active") #t)) signatures) (and (pair? signatures) (car signatures)))]
           [names (if active (map (lambda (a) (text (ref a "name"))) (filter (lambda (a) (not (eq? (ref a "marker") #t))) (items (ref active "args")))) '())]
           [result (and active (find-schema schemas (ref active "result")))])
      (let-values ([(prose-blocks fields) (doc-comment (ref c "doc"))])
        (let* ([args (member-docs fields "args")]
               [members (member-docs fields "fields")]
               [errors (member-docs fields "errors")]
               [group? (lambda (f) (and (member (car f) '("args" "fields" "errors")) (string=? (cadr f) "")))]
               [examples (filter (lambda (f) (string=? (car f) "example")) fields)]
               [see (filter (lambda (f) (and (string=? (car f) "see") (not (empty? (cadr f))))) fields)]
               [other (filter (lambda (f) (not (or (group? f) (member (car f) '("example" "see")) (member (car f) names)))) fields)])
          (define (describe name)
            (cond
              [(assoc name args) => (lambda (d) (escape (cdr d)))]
              [(assoc name fields) => (lambda (d) (escape (cadr d)))]
              [else ""]))
          (string-append
            (paragraph (if active
                           (signature-line (bold-code path) (command-parts active) (ref active "result")
                                           (if (eq? (ref active "active") #t) argument ""))
                           (bold-code path)))
            (prose prose-blocks)
            (if active
                (argument-table (argument-rows (items (ref active "args")) "marker" "fallback" argument schemas describe))
                "")
            (named "Fields" "Field" (map (lambda (m) (cons (car m) (escape (cdr m)))) members))
            (if result (schema-block (string-append "Returns $" (text (ref result "name"))) result) "")
            (if (empty? (ref c "grant")) "" (string-append "Needs the " (code (ref c "grant")) " grant.\n\n"))
            (if (null? examples)
                ""
                (string-append (if (null? (cdr examples)) "" "#### Examples\n\n")
                  (concat (map (lambda (f) (fenced (field-text f))) examples))))
            (overloads path (remq active signatures) command-parts)
            (if (null? see) "" (string-append "See " (join (map (lambda (f) (code (cadr f))) see) ", ") ".\n\n"))
            (concat (map (lambda (f) (paragraph (string-append "**" (escape (car f)) "**: " (escape (field-text f))))) other))
            (concat
              (map (lambda (s) (schema-block (string-append "$" (text (ref s "name"))) s))
                   (filter (lambda (s) (and (not (eq? s result)) (vector? (ref s "fields")))) schemas)))
            (named "Errors" "Error" (map (lambda (m) (cons (car m) (escape (cdr m)))) errors))
            (let ([reasons (items (ref c "reasons"))])
              (if (null? reasons)
                  ""
                  (string-append "#### Errors\n\n"
                    (table '("Error" "Class") (map (lambda (r) (list (code (ref r "code")) (escape (text (ref r "class"))))) reasons))))))))))

  (define (container? v) (vector? (ref v "children")))

  (define (empty-container? v)
    (and (container? v) (null? (items (ref v "children"))) (not (eq? (ref v "truncated") #t))))

  (define (empty-value v) (if (equal? (ref v "type") "map") "#{}" "[]"))

  (define (value-list v depth)
    (string-append
      (concat
        (map (lambda (child)
               (let ([inner (ref child "value")])
                 (string-append (make-string depth #\space) "- " (code (format "~a" (ref child "key"))) " "
                   (cond
                     [(empty-container? inner) (string-append (code (empty-value inner)) "\n")]
                     [(container? inner) (string-append "*" (escape (text (ref inner "type"))) "*\n" (value-list inner (fx+ depth 2)))]
                     [else (string-append (code (one-line (text (ref inner "text")))) "\n")]))))
             (items (ref v "children"))))
      (if (eq? (ref v "truncated") #t) (string-append (make-string depth #\space) "- … *preview truncated*\n") "")))

  (define (session-value v)
    (cond
      [(not (container? v))
       (let ([shown (text (ref v "text"))])
         (if (memv #\newline (string->list shown))
             (string-append "Current session value\n\n" (fenced shown))
             (paragraph (string-append "Current session value " (code shown)))))]
      [(empty-container? v) (paragraph (string-append "Current session value " (code (empty-value v))))]
      [else (string-append "Current session value\n\n" (value-list v 0) "\n")]))

  (define (binding-head name type)
    (string-append (bold-code (string-append "$" name)) (if (string=? type "") "" (string-append " " (code type)))))

  (define (binding-section b runtime)
    (let* ([argument (text (ref b "argument"))] [type (text (ref b "type"))] [line (ref b "line")] [value (text (ref b "value"))]
           [now (and runtime (ref runtime "value"))])
      (define (known? . keys) (for-all (lambda (key) (not (empty? (ref b key)))) keys))
      (string-append
        (paragraph
          (string-append (binding-head (text (ref b "name")) type)
            (if (fixnum? line) (format " · ~a ~a" (if (eq? (ref b "parameter") #t) "parameter, line" "set at line") (fx+ line 1)) "")))
        (if (or (string=? value "") (and now (not (container? now)) (equal? (ref now "text") value))) "" (fenced value))
        (if now (session-value now) "")
        (cond
          [(string=? argument "") ""]
          [(eq? (ref b "mismatch") #t)
           (cond
             [(known? "accepts" "type") (string-append (code argument) " takes " (code (ref b "accepts")) "; " (code type) " does not fit.\n\n")]
             [(known? "type") (string-append (code type) " does not fit " (code argument) ".\n\n")]
             [else (string-append "Does not fit " (code argument) ".\n\n")])]
          [(known? "accepts" "type" "fits" "outside")
           (string-append (code argument) " takes " (code (ref b "accepts")) "; of " (code type) " only " (code (ref b "fits"))
                          " fits, " (code (ref b "outside")) " does not.\n\n")]
          [(known? "outside") (string-append (code (ref b "outside")) " does not fit " (code argument) ".\n\n")]
          [(known? "accepts") (string-append "Fits " (code argument) ", which takes " (code (ref b "accepts")) ".\n\n")]
          [else (string-append "Fits " (code argument) ".\n\n")])
        (if (pair? (ref b "schema")) (schema-block type (ref b "schema")) ""))))

  (define (runtime-section r)
    (let ([v (ref r "value")])
      (string-append (paragraph (binding-head (text (ref r "name")) (text (ref v "type")))) (session-value v))))

  (define (type-section t)
    (let-values ([(prose-blocks fields) (doc-comment (ref t "doc"))])
      (string-append
        (paragraph
          (string-append (bold-code (ref t "tag"))
            (cond
              [(empty? (ref t "name")) ""]
              [(empty? (ref t "package")) (string-append " type " (code (ref t "name")))]
              [else (string-append " type " (code (ref t "name")) " of " (code (ref t "package")))])))
        (prose prose-blocks))))

  (define (command-table path commands)
    (table '("Command" "Summary")
      (map (lambda (c) (list (code (string-trim (string-append path " " (text (ref c "name"))))) (words (ref c "summary")))) (items commands))))

  (define (package-section p docs)
    (string-append
      (paragraph (string-append (bold-code (ref p "path")) " *" (escape (if docs (text (ref docs "kind")) "package")) "*"))
      (if docs
          (string-append (if (empty? (ref docs "summary")) "*No documentation*\n\n" (paragraph (words (ref docs "summary"))))
                         (blocks (ref docs "body")))
          (let-values ([(prose-blocks fields) (doc-comment (ref p "doc"))]) (prose prose-blocks)))
      (command-table (text (ref p "path")) (ref p "commands"))
      (concat
        (map (lambda (sub)
               (string-append "#### " (escape (text (ref sub "path"))) "\n\n"
                 (if (empty? (ref sub "summary")) "" (paragraph (words (ref sub "summary"))))
                 (command-table (text (ref sub "path")) (ref sub "commands"))))
             (items (ref p "packages"))))))

  ;; The syntax tree, ast, is left for a display of its own.
  (define (describe-markdown result)
    (define (given key) (let ([v (ref result key)]) (and (pair? v) v)))
    (let* ([binding (given "binding")] [runtime (given "runtime")] [type (given "type")]
           [entry (given "entry")] [command (given "command")] [package (given "package")]
           [path (and entry (text (ref entry "path")))]
           [listed? (and package path (equal? path (ref package "path")))]
           [own? (and command path (equal? path (ref command "path")))]
           [same-name? (and binding runtime (equal? (ref binding "name") (ref runtime "name")))])
      (join
        (filter (lambda (s) (not (string=? s "")))
          (list
            (if (and runtime (not same-name?)) (runtime-section runtime) "")
            (if binding (binding-section binding (and same-name? runtime)) "")
            (if type (type-section type) "")
            (if (and entry (not listed?)) (entry-markdown path (ref entry "argument") (ref entry "docs") (and own? command)) "")
            (if (and command (not own?)) (command-section command) "")
            (if package (package-section package (and listed? (ref entry "docs"))) "")))
        "---\n\n")))

  (define (plain-signature path parts result)
    (define (bracket? part chars)
      (and (string=? (part-name part) "") (memv (string-ref (part-shown part) 0) chars)))
    (let loop ([parts parts] [open? #f] [line path])
      (if (null? parts)
          (if (empty? result) line (string-append line " → " result))
          (let ([part (car parts)])
            (loop (cdr parts) (bracket? part '(#\( #\[))
              (string-append line (if (or open? (bracket? part '(#\) #\]))) "" " ") (part-shown part)))))))

  (define (active-of signatures)
    (or (find (lambda (s) (eq? (ref s "active") #t)) signatures) (and (pair? signatures) (car signatures))))

  (define (echo-line result)
    (define (given key) (let ([v (ref result key)]) (and (pair? v) v)))
    (let* ([binding (given "binding")] [runtime (given "runtime")] [type (given "type")]
           [entry (given "entry")] [command (given "command")] [package (given "package")]
           [docs (and entry (ref entry "docs"))]
           [path (and entry (text (ref entry "path")))]
           [entry-signature (and docs (active-of (items (ref docs "signatures"))))]
           [command-signature (and command (active-of (items (ref command "signatures"))))])
      (define (cut s) (let ([s (one-line s)]) (if (fx> (string-length s) 120) (string-append (substring s 0 119) "…") s)))
      (define (summarised name summary) (if (empty? summary) name (string-append name ": " summary)))
      (cond
        [(and binding (equal? (ref result "focus") "binding"))
         (let* ([now (and runtime (equal? (ref runtime "name") (ref binding "name")) (ref runtime "value"))]
                [value (if (and now (not (container? now))) (text (ref now "text")) (text (ref binding "value")))])
           (cut (string-append "$" (text (ref binding "name"))
                  (if (empty? (ref binding "type")) "" (string-append " " (ref binding "type")))
                  (if (string=? value "") "" (string-append " = " value)))))]
        [(and entry-signature (not (and command (equal? path (ref command "path")))))
         (cut (plain-signature path (entry-parts (ref entry-signature "args")) (ref entry-signature "result")))]
        [command-signature
         (cut (plain-signature (text (ref command "path")) (command-parts command-signature) (ref command-signature "result")))]
        [docs (cut (summarised path (text (ref docs "summary"))))]
        [package (cut (summarised (text (ref package "path")) (car (lines (text (ref package "doc"))))))]
        [type (cut (summarised (text (ref type "tag")) (car (lines (text (ref type "doc"))))))]
        [command (text (ref command "path"))]
        [binding (cut (string-append "$" (text (ref binding "name"))))]
        [else #f])))

  (define (result-type-of hover)
    (let ([line (find (lambda (l) (prefix? "Result type " l)) (lines hover))])
      (and line (substring line 12 (string-length line)))))

  (define (hover-signature hover)
    (let loop ([ls (lines hover)])
      (cond
        [(or (null? ls) (null? (cdr ls))) #f]
        [(prefix? "```" (car ls)) (cadr ls)]
        [else (loop (cdr ls))])))

  ;; The results of the signatures shown, which a result type would only
  ;; repeat.
  (define (shown-results result)
    (filter (lambda (s) (not (empty? s)))
      (append
        (map (lambda (key)
               (let ([v (ref result key)])
                 (and (pair? v) (let ([a (active-of (items (ref v "signatures")))]) (and a (ref a "result"))))))
             '("command"))
        (let ([docs (ref result "entry" "docs")])
          (let ([a (and docs (active-of (items (ref docs "signatures"))))])
            (if a (list (ref a "result")) '())))
        (let ([t (ref result "binding" "type")]) (if t (list t) '())))))

  (define (covered? result signature)
    (exists (lambda (path)
              (and (not (empty? path)) (or (string=? signature path) (prefix? (string-append path " ") signature))))
            (list (text (ref result "entry" "path")) (text (ref result "command" "path")) (text (ref result "package" "path")))))

  ;; The hover's words are left out where RESULT says them, or they would
  ;; show twice.
  (define (describe-docs result hover)
    (let* ([markdown (if result (describe-markdown result) "")]
           [hover (and hover (let ([s (string-trim hover)]) (and (not (string=? s "")) s)))]
           [type (and hover (result-type-of hover))]
           [signature (and hover (hover-signature hover))])
      (define (with-type)
        (if (and type (not (member type (shown-results result))))
            (string-append markdown "Result type " (code type) "\n\n")
            markdown))
      (define (hover-line)
        (or signature
            (let ([l (find (lambda (l) (not (string=? (string-trim l) ""))) (lines hover))])
              (or l hover))))
      (cond
        [(string=? markdown "") (if hover (values hover (hover-line)) (values #f #f))]
        [(not hover) (values markdown (echo-line result))]
        [(or (not signature) (covered? result signature)) (values (with-type) (echo-line result))]
        [else (values (string-append hover "\n\n---\n\n" markdown) (hover-line))]))))
