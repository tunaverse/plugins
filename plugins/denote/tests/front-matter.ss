#!tuna
(import (tuna) (test) (denote front-matter) (denote-test))

;; The dates without an offset are read as UTC.
(putenv "TZ" "UTC0")

(define (value alist key) (denote-test:value alist key))

(define (field fields key) (and fields (cdr (assq key fields))))

(define types '(org markdown-yaml markdown-toml text))

(define (date-of-row input)
  (let ([s (value input 'date)])
    (define (n from to) (string->number (substring s from to)))
    (make-date 0 (n 17 19) (n 14 16) (n 11 13) (n 8 10) (n 5 7) (n 0 4) (value input 'utc-offset-seconds))))

(define (written type input)
  (new-front-matter type (value input 'title) (date-of-row input) (value input 'keywords)
                    (value input 'identifier) (value input 'signature)))

(define written-differences
  (list (cons "org" '("  Ünïcode 日本\tTab  " "#+title:      Ünïcode 日本 Tab\n#+date:       [2024-07-04 Thu 09:05]\n#+filetags:   :zeta:alpha:\n#+identifier: 20240704T090500\n\n"))
        (cons "org" '("Empty everything else" "#+title:      Empty everything else\n#+date:       [2024-03-05 Tue 14:30]\n#+filetags:   \n#+identifier: \n\n"))
        (cons "markdown-yaml" '("  Ünïcode 日本\tTab  " "---\ntitle:      \"Ünïcode 日本 Tab\"\ndate:       2024-07-04T09:05:00+00:00\ntags:       [\"zeta\", \"alpha\"]\nidentifier: \"20240704T090500\"\n---\n\n"))
        (cons "markdown-yaml" '("Empty everything else" "---\ntitle:      \"Empty everything else\"\ndate:       2024-03-05T14:30:09+00:00\ntags:       []\nidentifier: \"\"\n---\n\n"))
        (cons "markdown-toml" '("  Ünïcode 日本\tTab  " "+++\ntitle      = \"Ünïcode 日本 Tab\"\ndate       = 2024-07-04T09:05:00+00:00\ntags       = [\"zeta\", \"alpha\"]\nidentifier = \"20240704T090500\"\n+++\n\n"))
        (cons "markdown-toml" '("Empty everything else" "+++\ntitle      = \"Empty everything else\"\ndate       = 2024-03-05T14:30:09+00:00\ntags       = []\nidentifier = \"\"\n+++\n\n"))
        (cons "text" '("  Ünïcode 日本\tTab  " "title:      Ünïcode 日本 Tab\ndate:       2024-07-04\ntags:       zeta  alpha\nidentifier: 20240704T090500\n---------------------------\n\n"))))

(test "a new front matter block is byte for byte what Denote 4 was observed to write, but the title is one line and no keyword is empty"
  (for-each
    (lambda (type)
      (for-each
        (lambda (row)
          (let* ([input (car row)]
                 [difference (find (lambda (d) (and (string=? (car d) (symbol->string type))
                                                    (string=? (cadr d) (value input 'title))))
                                   written-differences)])
            (check-equal? (if difference (caddr difference) (cdr row)) (written type input))))
        (denote-test:cases (string-append "front-matter-" (symbol->string type)))))
    types))

(define (utc-string date)
  (let ([d (time-utc->date (date->time-utc date) 0)])
    (format "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d" (date-year d) (date-month d) (date-day d)
            (date-hour d) (date-minute d) (date-second d))))

(define (read-fields type content)
  (let ([fields (read-front-matter content type)])
    (list (cons 'title (field fields 'title))
          (cons 'keywords (or (field fields 'keywords) '()))
          (cons 'signature (field fields 'signature))
          (cons 'identifier (field fields 'identifier))
          (cons 'date-utc (cond [(field fields 'date) => utc-string] [else #f])))))

(define nothing '((title . #f) (keywords) (signature . #f) (identifier . #f) (date-utc . #f)))

(define (read-differences type)
  (case type
    [(org) (list (cons "Intro\n\n#+title: found in the body\n#+title: second\n" nothing))]
    [(markdown-yaml)
     (list (cons "---\ntitle: 'Single quoted'\ntags: [a, 'b b', c]\n---\n"
                 '((title . "Single quoted") (keywords "a" "b b" "c") (signature . #f) (identifier . #f) (date-utc . #f)))
           (cons "---\ntitle: \"Say \\\"hi\\\"\"\ntags:\n  - a\n  - b\n---\n"
                 '((title . "Say \"hi\"") (keywords "a" "b") (signature . #f) (identifier . #f) (date-utc . #f))))]
    [else '()]))

(test "a front matter block reads as Denote 4 was observed to read it, but only at the start of a file, with quoting and YAML lists understood"
  (for-each
    (lambda (type)
      (for-each
        (lambda (row)
          (check-equal? (cons (car row) (cdr row)) (cons (car row) (read-fields type (car row)))))
        (denote-test:expected (denote-test:cases (string-append "front-matter-read-" (symbol->string type)))
                              (read-differences type))))
    types))

(test "the type of a file is its extension's; a .md file's is its fence's, else the configured Markdown type, else YAML"
  (check-equal? 'org (front-matter-type ".org" "---\n" 'markdown-toml))
  (check-equal? 'text (front-matter-type ".TXT" "" 'org))
  (check-equal? 'markdown-yaml (front-matter-type ".md" "---\n" 'markdown-toml))
  (check-equal? 'markdown-toml (front-matter-type ".md" "+++\n" 'markdown-yaml))
  (check-equal? 'markdown-toml (front-matter-type ".MD" "text" 'markdown-toml))
  (check-equal? 'markdown-yaml (front-matter-type ".md" "text" 'org))
  (check-equal? #f (front-matter-type ".pdf" "" 'org))
  (check-equal? '(".md" ".md" ".org" ".txt") (map type-extension '(markdown-yaml markdown-toml org text))))

(test "only the leading block is read, and keys match in any case"
  (check-equal? #f (read-front-matter "Body\n---\ntitle: x\n---\n" 'markdown-yaml))
  (check-equal? #f (read-front-matter "---\ntitle: x\n" 'markdown-yaml))
  (check-equal? "T" (field (read-front-matter "---\nTITLE: T\n---\n" 'markdown-yaml) 'title))
  (check-equal? '("k") (field (read-front-matter "#+FILETAGS: :k:\n" 'org) 'keywords))
  (check-equal? "T" (field (read-front-matter "Title: T\nbody\ntags: b\n" 'text) 'title))
  (check-equal? '() (field (read-front-matter "title: T\nbody\ntags: b\n" 'text) 'keywords))
  (check-equal? #f (field (read-front-matter "#+begin_src\n#+title: x\n" 'org) 'title))
  (check-equal? #f (field (read-front-matter "+++\n[extra]\ntitle = \"x\"\n+++\n" 'markdown-toml) 'title)))

(test "a --- that is a rule in a note's text is no front matter"
  (check-equal? #f (read-front-matter "---\nA paragraph of prose.\n---\n" 'markdown-yaml)))

(test "a YAML or TOML value of several lines is read whole, and a date that does not parse stops nothing"
  (let* ([text "---\ntitle: >\n  A long\n  title\ntags:\n- a # one\n- \"b\"\ndate: soon\n---\nbody\n"]
         [f (read-front-matter text 'markdown-yaml)])
    (check-equal? "A long title" (field f 'title))
    (check-equal? '("a" "b") (field f 'keywords))
    (check-equal? #f (field f 'date))
    (check-equal? "body\n" (substring text (field f 'end) (string-length text))))
  (let ([f (read-front-matter "+++\ntags = [\n  \"a\", # one\n  'b',\n]\ntitle = '''\nx'''\n+++\n" 'markdown-toml)])
    (check-equal? '("a" "b") (field f 'keywords))
    (check-equal? "x" (field f 'title))))

(define (apply-edits text edits)
  (fold-left (lambda (t e) (string-append (substring t 0 (car e)) (caddr e) (substring t (cadr e) (string-length t))))
             text edits))

(define (edited text type fields) (apply-edits text (edit-front-matter text type fields)))

(test "a rewrite changes only the values asked for, keeping each key's spelling and spacing and every other line"
  (check-equal? "#+TITLE:   New\n#+author: me\n#+filetags: :a:\nbody\n"
                (edited "#+TITLE:   Old\n#+author: me\n#+filetags: :a:\nbody\n" 'org '((title . "New"))))
  (check-equal? "---\ntitle:  \"New\" # keep\ncustom:\n  nested: 1\ntags: [\"a\", \"b\"]\n---\nbody\n"
                (edited "---\ntitle:  'Old' # keep\ncustom:\n  nested: 1\ntags: [\"a\", \"b\"]\n---\nbody\n" 'markdown-yaml
                        '((title . "New") (keywords "a" "b"))))
  (check-equal? "title:      New\ntags:       x  y\n---\nb\n"
                (edited "title:      Old\ntags:       a\n---\nb\n" 'text '((title . "New") (keywords "x" "y")))))

(test "a value equal to the one there is not rewritten, so its quoting stays"
  (check-equal? '() (edit-front-matter "---\ntitle: 'Same'\ntags: [A]\ndate: 2024-03-05 14:30:09+02:00\n---\n" 'markdown-yaml
                                       (list '(title . "Same") '(keywords "a")
                                             (cons 'date (make-date 0 9 30 14 5 3 2024 7200))))))

(test "a bare colon gets a space, and an emptied value keeps the key"
  (check-equal? "---\ntitle: \"T\"\n---\n" (edited "---\ntitle:\"x\"\n---\n" 'markdown-yaml '((title . "T"))))
  (check-equal? "---\ntitle: \"T\"\n---\n" (edited "---\ntitle:\n---\n" 'markdown-yaml '((title . "T"))))
  (check-equal? "+++\ntitle=\"T\"\n+++\n" (edited "+++\ntitle=\"x\"\n+++\n" 'markdown-toml '((title . "T"))))
  (check-equal? "#+title: T\n" (edited "#+title:\n" 'org '((title . "T"))))
  (check-equal? "#+title:      \n#+filetags:   \n" (edited "#+title:      x\n#+filetags:   :a:\n" 'org '((title . "") (keywords))))
  (check-equal? "---\ntitle: \"\"\ntags: []\n---\n" (edited "---\ntitle: \"x\"\ntags: [a]\n---\n" 'markdown-yaml '((title . "") (keywords)))))

(test "a missing line goes after the nearest earlier key of the template, else before a later one"
  (check-equal? "---\ntitle: a\ntags:       [\"k\"]\nidentifier: \"1\"\ndraft: true\n---\n"
                (edited "---\ntitle: a\nidentifier: \"1\"\ndraft: true\n---\n" 'markdown-yaml '((keywords "k"))))
  (check-equal? "---\ndraft: true\ntitle:      \"T\"\ntags: [a]\n---\n"
                (edited "---\ndraft: true\ntags: [a]\n---\n" 'markdown-yaml '((title . "T"))))
  (check-equal? "#+title: a\n#+filetags:   :k:\n#+identifier: 7\n#+signature:  2=1\n\nb\n"
                (edited "#+title: a\n\nb\n" 'org '((signature . "2 1") (identifier . "7") (keywords "k"))))
  (check-equal? "+++\ntags       = [\"k\"]\n[t]\nx = 1\n+++\n" (edited "+++\n[t]\nx = 1\n+++\n" 'markdown-toml '((keywords "k"))))
  (check-equal? "title: a\nidentifier: 7\n---\n" (edited "title: a\n---\n" 'text '((identifier . "7")))))

(test "an emptied signature's line is removed, and an empty value adds no line"
  (check-equal? "#+title: a\nx\n" (edited "#+title: a\n#+signature:  1\nx\n" 'org '((signature . ""))))
  (check-equal? "#+title:      T\n" (edited "#+signature:  a\n" 'org '((title . "T") (signature . ""))))
  (check-equal? '() (edit-front-matter "#+title: a\n" 'org '((signature . "") (keywords) (identifier . "")))))

(test "a YAML block list is replaced by one flow list, and a comment on its key stays"
  (check-equal? "---\ntags: [\"x\"] # mine\nb: 1\n---\n"
                (edited "---\ntags: # mine\n  - a\n  - b\nb: 1\n---\n" 'markdown-yaml '((keywords "x"))))
  (check-equal? "---\ntags: [\"x\"]\n\ntitle: t\n---\n"
                (edited "---\ntags:\n- a\n- b\n\ntitle: t\n---\n" 'markdown-yaml '((keywords "x")))))

(test "a block in a file with CR LF line ends keeps them"
  (check-equal? "#+title: T\r\n#+filetags:   :k:\r\nbody\r\n"
                (edited "#+title: x\r\nbody\r\n" 'org '((title . "T") (keywords "k")))))

(test "each edit says the line it changes and the line it writes, #f for one added or removed"
  (check-equal? '(("title: old" . "title: \"new\"") (#f . "identifier: \"1\""))
                (map (lambda (e) (cons (cadddr e) (list-ref e 4)))
                     (reverse (edit-front-matter "---\ntitle: old\n---\n" 'markdown-yaml '((title . "new") (identifier . "1")))))))

(test "a file with no block is left as it is"
  (check-equal? '() (edit-front-matter "body\n" 'org '((title . "T")))))

(test "a block written reads back with the same fields, for every type"
  (for-each
    (lambda (type)
      (let* ([date (make-date 0 0 30 14 5 3 2024 0)]
             [text (new-front-matter type "Say \"hi\" \\ [x] #+ {y}: z" date '("alpha" "beta") "20240305T143000" "1=a")]
             [f (read-front-matter (string-append text "body\n") type)])
        (check-equal? "Say \"hi\" \\ [x] #+ {y}: z" (field f 'title))
        (check-equal? '("alpha" "beta") (field f 'keywords))
        (check-equal? "20240305T143000" (field f 'identifier))
        (check-equal? "1=a" (field f 'signature))
        (check (field f 'date))
        (check-equal? (string-length text) (field f 'end))))
    types))

(test "a quoted key is the key, so a rewrite adds no second one"
  (check-equal? "---\n\"title\": \"New\"\n'tags': [a]\n---\n"
                (edited "---\n\"title\": \"Old\"\n'tags': [a]\n---\n" 'markdown-yaml '((title . "New") (keywords "a"))))
  (check-equal? "+++\n\"title\" = \"New\"\n+++\n"
                (edited "+++\n\"title\" = \"Old\"\n+++\n" 'markdown-toml '((title . "New")))))

(test "blank lines before a block are allowed, for every type"
  (for-each
    (lambda (type)
      (let* ([block (new-front-matter type "T" (make-date 0 0 30 14 5 3 2024 0) '("k") "20240305T143000" "")]
             [text (string-append "\n  \n\n" block "body\n")])
        (check-equal? (list type "T") (list type (field (read-front-matter text type) 'title)))
        (check-equal? (list type type) (list type (front-matter-type (type-extension type) text type)))
        (check-equal? "x" (field (read-front-matter (edited text type '((title . "x"))) type) 'title))))
    types))

(test "an Org block after a property drawer is read and rewritten there, and a new block goes after the drawer"
  (let ([text ":PROPERTIES:\n:ID:       1f\n:END:\n#+title: Old\n\nbody\n"])
    (check-equal? "Old" (field (read-front-matter text 'org) 'title))
    (check-equal? ":PROPERTIES:\n:ID:       1f\n:END:\n#+title: New\n\nbody\n" (edited text 'org '((title . "New")))))
  (check-equal? 0 (front-matter-place "body\n" 'org))
  (check-equal? 0 (front-matter-place ":PROPERTIES:\n:END:\n" 'markdown-yaml))
  (check-equal? 26 (front-matter-place ":PROPERTIES:\n:ID: 1\n:END:\nbody\n" 'org)))

(test "a start that looks like front matter but cannot be read is not understood"
  (define (understood? text type) (not (front-matter-unreadable? text type)))
  (check (not (understood? "---\nProse a rule opens.\n---\nbody\n" 'markdown-yaml)))
  (check (not (understood? "\n---\nprose\n---\n" 'markdown-toml)))
  (check (not (understood? "---\ntitle: a\n---\n" 'org)))
  (check (not (understood? ":PROPERTIES:\n#+title: a\n" 'org)))
  (check (not (understood? "#\x0;+\x0;t\x0;\n" 'org)))
  (check (not (understood? "\xFFFC;\xFFFC;#\x0;+\x0;\n" 'org)))
  (check (understood? "---\ntitle: a\n---\n" 'markdown-yaml))
  (check (understood? "---\nA rule with no closing one.\n" 'markdown-yaml))
  (check (understood? "body\n---\n" 'markdown-yaml))
  (check (understood? "#+title: a\n" 'org))
  (check (understood? ":PROPERTIES:\n:END:\nbody\n" 'org))
  (check (understood? "" 'text)))
