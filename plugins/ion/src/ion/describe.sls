(library (ion describe)
  (export describe-markdown doc-comment join)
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

  (define (lines s)
    (let loop ([i 0] [start 0] [acc '()])
      (cond
        [(fx= i (string-length s)) (reverse (cons (substring s start i) acc))]
        [(char=? (string-ref s i) #\newline) (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc))]
        [else (loop (fx+ i 1) start acc)])))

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

  ;; Backquotes are kept: Ion's doc comments write code between them.
  (define (escape s)
    (call-with-string-output-port
      (lambda (out)
        (string-for-each
          (lambda (c)
            (when (memv c '(#\\ #\* #\_ #\[ #\] #\< #\> #\| #\~ #\# #\&)) (put-char out #\\))
            (put-char out c))
          s))))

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

  (define (fenced s)
    (let ([marks (make-string (fxmax 3 (fx+ (longest-backquotes s) 1)) #\`)])
      (string-append marks "ion\n" s "\n" marks "\n\n")))

  ;; A line break would end a cell's row.
  (define (cell s) (list->string (map (lambda (c) (if (memv c '(#\newline #\return)) #\space c)) (string->list s))))

  (define (table header rows)
    (define (row cells) (string-append "| " (join (map cell cells) " | ") " |\n"))
    (if (null? rows)
        ""
        (apply string-append (row header) (row (map (lambda (h) "---") header)) (append (map row rows) '("\n")))))

  (define (prose blocks)
    (apply string-append
      (map (lambda (b)
             (case (car b)
               [(text) (string-append (escape (join (cdr b) " ")) "\n\n")]
               [(list) (string-append (apply string-append (map (lambda (i) (string-append "- " (escape i) "\n")) (cdr b))) "\n")]
               [else (fenced (join (cdr b) "\n"))]))
           blocks)))

  (define (find-schema schemas type)
    (let ([type (text type)])
      (and (fx> (string-length type) 1) (char=? (string-ref type 0) #\$)
           (find (lambda (s) (equal? (ref s "name") (substring type 1 (string-length type)))) schemas))))

  (define (schema-block title schema)
    (let-values ([(blocks fields) (doc-comment (ref schema "doc"))])
      (string-append
        "#### " (escape title) "\n\n"
        (prose blocks)
        (if (vector? (ref schema "fields"))
            (string-append
              (table '("Member" "Type") (map (lambda (f) (list (code (ref f "name")) (escape (text (ref f "type"))))) (items (ref schema "fields"))))
              (if (eq? (ref schema "closed") #t) "" "Other members are allowed.\n\n"))
            (fenced (text (ref schema "type")))))))

  ;; The current argument is the one the cursor fills, in the active
  ;; signature only.
  (define (signature path sig argument)
    (string-append
      (code path)
      (apply string-append
        (map (lambda (part)
               (let ([name (text (ref part "name"))] [shown (text (ref part "text"))])
                 (string-append " "
                   (cond
                     [(string=? name "") (escape shown)]
                     [(and (eq? (ref sig "active") #t) (eq? (ref part "marker") #f) (string=? name argument) (not (empty? argument)))
                      (string-append "**" (code shown) "**")]
                     [else (code shown)]))))
             (filter (lambda (part) (not (empty? (ref part "text")))) (items (ref sig "parts")))))
      (if (empty? (ref sig "result")) "" (string-append " → " (code (ref sig "result"))))))

  (define (argument-rows sig fields argument schemas)
    (let loop ([args (filter (lambda (a) (not (eq? (ref a "marker") #t))) (items (ref sig "args")))] [seen '()] [rows '()])
      (if (null? args)
          (reverse rows)
          (let* ([a (car args)] [name (text (ref a "name"))])
            (if (member name seen)
                (loop (cdr args) seen rows)
                (let* ([schema (find-schema schemas (ref a "type"))]
                       [type (string-append
                               (or (and schema (string? (ref schema "type")) (ref schema "type")) (and (not (empty? (ref a "type"))) (ref a "type")) "any")
                               (if (eq? (ref a "many") #t) "…" "")
                               (cond
                                 [(not (empty? (ref a "fallback"))) (string-append " = " (ref a "fallback"))]
                                 [(eq? (ref a "optional") #t) ", optional"]
                                 [else ""]))]
                       [field (assoc name fields)])
                  (loop (cdr args) (cons name seen)
                        (cons (list (if (string=? name argument) (string-append "**" (escape name) "**") (escape name))
                                    (escape type)
                                    (if field (escape (cadr field)) ""))
                              rows))))))))

  (define (field-text f) (join (filter (lambda (s) (not (string=? s ""))) (cons (cadr f) (cddr f))) "\n"))

  (define (command-section c)
    (let* ([path (text (ref c "path"))] [argument (text (ref c "argument"))] [schemas (items (ref c "schemas"))]
           [signatures (items (ref c "signatures"))]
           [active (or (find (lambda (s) (eq? (ref s "active") #t)) signatures) (and (pair? signatures) (car signatures)))]
           [names (if active (map (lambda (a) (text (ref a "name"))) (filter (lambda (a) (not (eq? (ref a "marker") #t))) (items (ref active "args")))) '())]
           [result (and active (find-schema schemas (ref active "result")))])
      (let-values ([(blocks fields) (doc-comment (ref c "doc"))])
        (let ([examples (filter (lambda (f) (string=? (car f) "example")) fields)]
              [see (filter (lambda (f) (and (string=? (car f) "see") (not (empty? (cadr f))))) fields)]
              [other (filter (lambda (f) (not (or (member (car f) '("example" "see")) (member (car f) names)))) fields)]
              [others (remq active signatures)])
          (string-append
            "### " (escape path) "\n\n"
            (if active (string-append (signature path active argument) "\n\n") "")
            (if (null? others)
                ""
                (string-append (if (null? (cdr others)) "Other overload:\n\n" "Other overloads:\n\n")
                  (apply string-append (map (lambda (s) (string-append "- " (signature path s argument) "\n")) others))
                  "\n"))
            (prose blocks)
            (if active (table '("Argument" "Type" "Description") (argument-rows active fields argument schemas)) "")
            (if result (schema-block (string-append "Returns $" (text (ref result "name"))) result) "")
            (if (empty? (ref c "grant")) "" (string-append "Needs the " (code (ref c "grant")) " grant.\n\n"))
            (if (null? examples)
                ""
                (apply string-append (if (null? (cdr examples)) "#### Example\n\n" "#### Examples\n\n")
                  (map (lambda (f) (fenced (field-text f))) examples)))
            (if (null? see) "" (string-append "See " (join (map (lambda (f) (code (cadr f))) see) ", ") ".\n\n"))
            (apply string-append (map (lambda (f) (string-append "**" (escape (car f)) "**: " (escape (field-text f)) "\n\n")) other))
            (apply string-append
              (map (lambda (s) (schema-block (string-append "$" (text (ref s "name"))) s))
                   (filter (lambda (s) (and (not (eq? s result)) (vector? (ref s "fields")))) schemas)))
            (let ([reasons (items (ref c "reasons"))])
              (if (null? reasons)
                  ""
                  (string-append "#### Errors\n\n"
                    (table '("Error" "Class") (map (lambda (r) (list (code (ref r "code")) (escape (text (ref r "class"))))) reasons))))))))))

  (define (binding-section b)
    (let ([argument (text (ref b "argument"))] [type (text (ref b "type"))] [line (ref b "line")])
      (define (known? . keys) (for-all (lambda (key) (not (empty? (ref b key)))) keys))
      (string-append
        "### $" (escape (text (ref b "name"))) (if (string=? type "") "" (string-append " " (code type))) "\n\n"
        (if (fixnum? line) (format "~a at line ~a.\n\n" (if (eq? (ref b "parameter") #t) "Parameter" "Set") (fx+ line 1)) "")
        (if (empty? (ref b "value")) "" (fenced (ref b "value")))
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

  (define (type-section t)
    (let-values ([(blocks fields) (doc-comment (ref t "doc"))])
      (string-append
        "### " (escape (text (ref t "tag"))) "\n\n"
        (cond
          [(empty? (ref t "name")) ""]
          [(empty? (ref t "package")) (string-append "Type " (code (ref t "name")) ".\n\n")]
          [else (string-append "Type " (code (ref t "name")) " of " (code (ref t "package")) ".\n\n")])
        (prose blocks))))

  (define (command-table path commands)
    (table '("Command" "Summary")
      (map (lambda (c) (list (code (string-trim (string-append path " " (text (ref c "name"))))) (escape (text (ref c "summary"))))) (items commands))))

  (define (package-section p)
    (let-values ([(blocks fields) (doc-comment (ref p "doc"))])
      (string-append
        "### " (escape (text (ref p "path"))) "\n\n"
        (prose blocks)
        (command-table (text (ref p "path")) (ref p "commands"))
        (apply string-append
          (map (lambda (sub)
                 (string-append "#### " (escape (text (ref sub "path"))) "\n\n"
                   (if (empty? (ref sub "summary")) "" (string-append (escape (ref sub "summary")) "\n\n"))
                   (command-table (text (ref sub "path")) (ref sub "commands"))))
               (items (ref p "packages")))))))

  ;; The syntax tree, ast, is left for a display of its own.
  (define (describe-markdown result)
    (define (section key render) (if (pair? (ref result key)) (render (ref result key)) ""))
    (string-append
      (section "binding" binding-section)
      (section "type" type-section)
      (section "command" command-section)
      (section "package" package-section))))
