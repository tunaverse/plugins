#!tuna
(import (tuna) (test) (denote names) (denote links) (denote-test))

(define (value alist key) (denote-test:value alist key))

(define (link-types) '(("org" . org) ("text" . text) ("markdown-yaml" . markdown-yaml) ("markdown-toml" . markdown-toml)))

(define (markdown? type) (and (memq type '(markdown-yaml markdown-toml)) #t))

(define (identifier-of name) (value (parse-name name) 'identifier))

(define (written-rows name)
  (filter (lambda (row) (not (assq 'content (car row)))) (denote-test:cases (string-append "link-" name))))

(define (write-row type input)
  (cond
    [(assq 'query-type input)
     (format-query-link type (if (eq? (value input 'query-type) 'query-contents) 'contents 'filenames) (value input 'query))]
    [else
     (format-link type (identifier-of (value input 'file)) (if (value input 'id-only) "" (value input 'description)))]))

(define (written-differences type)
  (define (description file d) (list (cons 'file file) (cons 'description d) (cons 'id-only #f)))
  (define brackets (description "20240305T143009--my-note__k.org" "brackets [x] (y) ]] end"))
  (append
    (list (cons brackets
                (if (markdown? type)
                    "[brackets [x] (y) \\]\\] end](denote:20240305T143009)"
                    "[[denote:20240305T143009][brackets [x] (y) ] ] end]]")))
    (if (markdown? type)
        (list (cons '((query-type . query-contents) (query . "a b|c(d)"))
                    "[a b|c(d)](<denote:query-contents:a b|c(d)>)"))
        '())))

(test "a link is written as Denote 4 was observed to write it, but brackets that would end it early are kept apart, and a Markdown query with spaces or parentheses is in angle brackets"
  (for-each
    (lambda (name+type)
      (let ([type (cdr name+type)])
        (for-each
          (lambda (row)
            (check-equal? (cons (car row) (cdr row)) (cons (car row) (write-row type (car row)))))
          (denote-test:expected (written-rows (car name+type)) (written-differences type)))))
    (link-types)))

(define (target link)
  (case (value link 'query)
    [(contents) (string-append "query-contents:" (value link 'words))]
    [(filenames) (string-append "query-filenames:" (value link 'words))]
    [else (value link 'identifier)]))

(define (parsed line)
  (map (lambda (l) (list (cons 'target (target l)) (cons 'description (value l 'description))
                         (cons 'start (value l 'start)) (cons 'end (value l 'end))))
       (find-links line)))

(define (found target description start end)
  (list (cons 'target target) (cons 'description description) (cons 'start start) (cons 'end end)))

(define parse-differences
  (list
    (cons "[[denote:20240305T143009::42]]" (list (found "20240305T143009" #f 0 30)))
    (cons "[d](denote:20240305T143009::*Heading)" (list (found "20240305T143009" "d" 0 37)))
    (cons "[[denote:20240305T143009][ends with [x]]]" (list (found "20240305T143009" "ends with [x]" 0 41)))
    (cons "[[denote:][empty target]]" '())
    (cons "[q](denote:query-contents:a(b)c)" (list (found "query-contents:a(b)c" "q" 0 32)))
    (cons "[x](https://example.org) and [y](denote:20240101T000000)" (list (found "20240101T000000" "y" 29 56)))
    (cons "[d](denote:20240305T143009)" (list (found "20240305T143009" "d" 0 27)))
    (cons "[[denote:20240305T143009][org style]]" (list (found "20240305T143009" "org style" 0 37)))))

(test "links are read as Denote 4 was observed to read them, but in any form in any file, with balanced brackets and parentheses, and the search after :: apart"
  (for-each
    (lambda (kind)
      (let ([rows (denote-test:cases (string-append "link-parse-" kind))])
        (for-each
          (lambda (row)
            (check-equal? (cons (car row) (cdr row)) (cons (car row) (parsed (car row)))))
          (denote-test:expected rows (filter (lambda (d) (assoc (car d) rows)) parse-differences)))))
    '("org" "text" "markdown-yaml" "markdown-toml")))

(define (only text) (let ([links (find-links text)]) (check-equal? 1 (length links)) (car links)))

(test "an Org description with an unpaired bracket ends at its own ]], not at a later one"
  (check-equal? '("a [ b") (map (lambda (l) (value l 'description)) (find-links "[[denote:1][a [ b]] and ]]")))
  (check-equal? '("[") (map (lambda (l) (value l 'description)) (find-links "[[denote:1][[]] ]]"))))

(test "an identifier's search, a query's words and the angle brackets of a Markdown address are read apart"
  (check-equal? "*H" (value (only "[[denote:1::*H][d]]") 'search))
  (check-equal? "a::b" (value (only "[[denote:query-contents:a::b]]") 'words))
  (check-equal? "a b(c)" (value (only "[q](<denote:query-contents:a b(c)>)") 'words))
  (check-equal? "1" (value (only "[q](denote:1 \"a title\")") 'identifier))
  (check-equal? "d" (value (only "[d](DeNoTe:1)") 'description)))

(test "a link spans no line, an empty target or an escaped bracket is none, and each link says where its description is"
  (check-equal? '() (find-links "[[denote:1][a\nb]]"))
  (check-equal? '() (find-links "[a\nb](denote:1)"))
  (check-equal? '() (find-links "[a](denote:)"))
  (check-equal? '() (find-links "a\\](denote:1)"))
  (let* ([text "x [[denote:1][one]] [two](denote:2) [[denote:3]]"]
         [links (find-links text)])
    (check-equal? '("one" "two" #f)
                  (map (lambda (l)
                         (and (value l 'description-start)
                              (substring text (value l 'description-start) (value l 'description-end))))
                       links))))

(define (round-trip type description)
  (value (only (format-link type "20240101T000000" description)) 'description))

(test "a description written is read back as it is meant, and newlines in it become spaces"
  (for-each
    (lambda (type)
      (for-each (lambda (d) (check-equal? d (round-trip type d)))
                '("plain" "a [b] c" "a [ b" "1=a  two spaces" "a\\" "a * b _c_" "see (x)")))
    '(org markdown-yaml))
  (for-each (lambda (d) (check-equal? d (round-trip 'markdown-yaml d)))
            '("a ] b" "]] end" "[[denote:x]]" "](denote:x)" "ends \\]"))
  (check-equal? "a ] ] b" (round-trip 'org "a ]] b"))
  (check-equal? "[x] " (round-trip 'org "[x]"))
  (check-equal? "a b" (round-trip 'org "a\nb")))

(test "a target with brackets, spaces or parentheses is written so that it reads back"
  (for-each
    (lambda (type)
      (for-each
        (lambda (words)
          (check-equal? words (value (only (format-query-link type 'contents words)) 'words)))
        '("a b" "[a-z]+" "f(x)" "a\\.b" "x>y" "a|b")))
    '(org markdown-yaml))
  (check-equal? "custom id" (value (only (format-link 'markdown-yaml "custom id" "d")) 'identifier)))

(define (context text type)
  (let-values ([(heading paragraph) (link-context text type (value (only text) 'start))])
    (list heading paragraph)))

(test "a link's context is the nearest heading before it, without its marks, and its paragraph, a list item by itself"
  (check-equal? '("Top" "one [[denote:1]]\nstill one") (context "# Top ##\n\none [[denote:1]]\nstill one\n\ntwo\n" 'markdown-yaml))
  (check-equal? '("Sub" "- b [[denote:1]]\n  more") (context "* Top\n** Sub\n- a\n- b [[denote:1]]\n  more\n- c\n" 'org))
  (check-equal? '(#f "see [[denote:1]]") (context "```\n# not a heading\n```\n\nsee [[denote:1]]\n" 'markdown-yaml))
  (check-equal? '(#f "[[denote:1]]") (context "---\n# comment\n---\n[[denote:1]]\n" 'markdown-yaml))
  (check-equal? '("H [[denote:1]]" "# H [[denote:1]]") (context "text\n# H [[denote:1]]\nmore\n" 'markdown-yaml))
  (check-equal? '(#f "#hashtag [[denote:1]]") (context "#hashtag [[denote:1]]\n" 'markdown-yaml))
  (check-equal? '(#f "* x [[denote:1]]") (context "* x [[denote:1]]\n" 'text)))

(test "a paragraph is at most 500 characters around its link, and each link's context says where in it the link is"
  (let* ([text (string-append (make-string 800 #\a) " [[denote:1]] " (make-string 800 #\b) "\n")]
         [l (car (link-contexts text 'org (find-links text)))])
    (check-equal? 500 (string-length (value l 'paragraph)))
    (check-equal? "[[denote:1]]" (substring (value l 'paragraph) (value l 'at) (+ (value l 'at) 12)))
    (check-equal? 1 (value l 'line)))
  (let ([l (car (link-contexts "a\n\nb\nc [[denote:1]]\n" 'org (find-links "a\n\nb\nc [[denote:1]]\n")))])
    (check-equal? "b\nc [[denote:1]]" (value l 'paragraph))
    (check-equal? 4 (value l 'at))
    (check-equal? 4 (value l 'line))))

(test "a link's surroundings read each other link as its text, a query as its words and an identifier alone apart"
  (let* ([text "a [one](denote:20240101T000000) b [[denote:2]] c [me](denote:3) d [[denote:query-contents:words]] e [f](denote:4)\n"]
         [l (find (lambda (l) (equal? (value l 'identifier) "3")) (link-contexts text 'org (find-links text)))])
    (check-equal? '("a " "one" " b " ("2") " c ") (value l 'before))
    (check-equal? '(" d " "words" " e " "f" "") (value l 'after))))

(test "a paragraph of many links is read once, so each link's context costs the same"
  (let* ([text (let loop ([i 0] [out '()])
                 (if (= i 4000)
                     (apply string-append out)
                     (loop (+ i 1) (cons "[x](denote:20240101T000000) and\n" out))))]
         [links (find-links text)]
         [before (cpu-time)]
         [contexts (link-contexts text 'markdown-yaml links)])
    (check-equal? 4000 (length contexts))
    (check (< (- (cpu-time) before) 200))))
