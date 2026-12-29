#!tuna
(import (tuna) (test) (denote names) (denote-test))

(define (value alist key) (denote-test:value alist key))

(define (check-slugs slug kind differences)
  (for-each (lambda (row) (check-equal? (cons (car row) (cdr row)) (cons (car row) (slug (car row)))))
            (denote-test:expected (denote-test:cases kind) differences)))

(test "a title's slug is what Denote 4 was observed to give, but drops punctuation of every script, turns any space to a hyphen and composes accents"
  (check-slugs title-slug "title-slug"
    '(("a/b\\c" . "abc")
      ("a<b>c" . "abc")
      ("«guillemets» „low”" . "guillemets-low")
      ("¿Qué? ¡Sí!" . "qué-sí")
      ("full：width？（x）。、" . "fullwidthx")
      ("dash – en — em … ellipsis" . "dash-en-em-ellipsis")
      ("tab\there" . "tab-here")
      ("two\t\ttabs " . "two-tabs")
      ("line\nbreak" . "line-break")
      ("non\xA0;breaking" . "non-breaking")
      ("ideographic\x3000;space" . "ideographic-space")
      ("zero\x200B;width" . "zerowidth")
      ("soft\xAD;hyphen" . "softhyphen")
      ("Cafe\x301; decomposed" . "caf\xE9;-decomposed"))))

(test "a keyword's slug is what Denote 4 was observed to give, but keeps no separator, backslash or angle bracket"
  (check-slugs keyword-slug "keyword-slug"
    '(("a\\b" . "ab")
      ("a<b>" . "ab")
      ("tab\there" . "tabhere")
      ("line\nbreak" . "linebreak")
      ("full：width" . "fullwidth")
      ("Cafe\x301;" . "caf\xE9;"))))

(test "a signature's slug is what Denote 4 was observed to give, but a tab separates its parts as a space does"
  (check-slugs signature-slug "signature-slug" '(("tab\there" . "tab=here"))))

(define (one-order? input)
  (and (equal? (denote-test:value input 'order) '(identifier signature title keywords))
       (not (denote-test:value input 'delimiter-always))))

(define (formatted input)
  (guard (c [(assertion-violation? c) 'raised])
    (format-name (denote-test:value input 'identifier)
                 (denote-test:value input 'signature)
                 (denote-test:value input 'title)
                 (denote-test:value input 'keywords)
                 (denote-test:value input 'extension))))

(define (differs? input identifier title keywords)
  (and (equal? identifier (denote-test:value input 'identifier))
       (equal? title (denote-test:value input 'title))
       (equal? keywords (denote-test:value input 'keywords))))

(define format-differences
  '(("20240305T143009" "Duplicate keywords" ("a" "A" "a") "20240305T143009--duplicate-keywords__a.org")
    ("20240305T143009" "Keyword slugs to nothing" ("!!") "20240305T143009--keyword-slugs-to-nothing.org")
    ("20240305T143009" "One empty keyword among two" ("ok" "??") "20240305T143009--one-empty-keyword-among-two__ok.org")
    ("20240305T143009" "!!!" () "20240305T143009.org")
    ("20240305T143009" "!!!" ("k") "20240305T143009__k.org")
    ("ABC (1) [x].y" "Identifier with brackets and dots" () "@@ABC (1) [x].y--identifier-with-brackets-and-dots.org")
    ("a b__c--d==e" "Identifier with separators" () "@@a b__c--d==e--identifier-with-separators.org")
    ("query-contents:x" "Identifier like a query" () "@@query-contents:x--identifier-like-a-query.org")))

(test "a name is what Denote 4 was observed to make in its default order, with repeated and empty parts dropped and an identifier kept as it is"
  (for-each
    (lambda (row)
      (let* ([input (car row)]
             [output (cdr row)]
             [difference (find (lambda (d) (differs? input (car d) (cadr d) (caddr d))) format-differences)])
        (when (one-order? input)
          (check-equal? (cond [difference (cadddr difference)] [(pair? output) 'raised] [else output])
                        (formatted input)))))
    (denote-test:cases "format-name")))

(define (fields parsed)
  (and parsed
       (map (lambda (key) (cons key (denote-test:value parsed key)))
            '(identifier signature title keywords extension))))

(define parse-differences
  '(("20240305T143009--.org" . "20240305T143009")
    ("20240305T143009__.org" . "20240305T143009")
    ("20240305T143009==--__k.org" . "20240305T143009")
    ("20240305T143009--slugged-away__.org" . "20240305T143009")))

(define (parsed-difference name)
  (cond
    [(string=? name "20240305T143009==--__k.org") '((identifier . "20240305T143009") (signature . #f) (title . #f) (keywords "k") (extension . ".org"))]
    [(string=? name "20240305T143009--slugged-away__.org") '((identifier . "20240305T143009") (signature . #f) (title . "slugged-away") (keywords) (extension . ".org"))]
    [else '((identifier . "20240305T143009") (signature . #f) (title . #f) (keywords) (extension . ".org"))]))

(test "a name Denote 4 was observed to list parses into the same parts, one it does not list parses to nothing, and empty markers after an identifier are listed with no part"
  (for-each
    (lambda (row)
      (let ([name (car row)] [output (cdr row)])
        (check-equal?
          (cons name (cond
                       [(assoc name parse-differences) (parsed-difference name)]
                       [(denote-test:value output 'listed) (fields output)]
                       [else #f]))
          (cons name (fields (parse-name name))))))
    (denote-test:cases "parse-name")))

(test "a name's parts are read in any order, and a title holds -- while signatures and keywords end at it"
  (check-equal? '((identifier . "20240305T143009") (signature . "a") (title . "x--y") (keywords "k") (extension . ".md"))
                (parse-name "__k@@20240305T143009==a--x--y.md"))
  (check-equal? #f (parse-name "20240305T143009__k--late__x.md")))

(test "the extension is the last suffix, with the one before it when the last says the file is encrypted"
  (check-equal? ".org.gpg" (value (parse-name "20240305T143009--x.org.gpg") 'extension))
  (check-equal? ".gz" (value (parse-name "20240305T143009--x.tar.gz") 'extension))
  (check-equal? ".pdf" (name-extension "My report.pdf"))
  (check-equal? "" (name-extension ".bashrc")))

(test "a name too long for a file system to save is cut in its title, then its signature, and keeps identifier and keywords"
  (let ([name (format-name "20240305T143009" "" (make-string 300 #\é) '("k") ".org")])
    (check (<= (bytevector-length (string->utf8 name)) 200))
    (check-equal? '("k") (value (parse-name name) 'keywords))
    (check-equal? "20240305T143009" (value (parse-name name) 'identifier))))

(test "a date identifier is the date's local time, and reads back as that date"
  (check-equal? "20240305T143009" (date-identifier (make-date 0 9 30 14 5 3 2024)))
  (check-equal? "20240305T143009" (date-identifier (identifier-date "20240305T143009")))
  (check (date-identifier? "20240305T143009"))
  (check-equal? #f (date-identifier? "20240305T1430"))
  (check-equal? #f (identifier-date "20240230T000000")))

(test "a taken identifier moves on one second at a time, to the first nothing takes"
  (let ([date (make-date 0 59 59 23 31 12 2024)])
    (check-equal? "20250101T000001"
                  (free-identifier date (lambda (id) (member id '("20241231T235959" "20250101T000000")))))
    (check-equal? "20241231T235959" (free-identifier date (lambda (id) #f))))
  (check-raises error? (free-identifier (current-date) (lambda (id) #t))))

(test "a typed date is a day, with a time or an identifier; a day alone takes the time now, and an impossible or other text is no date"
  (let ([now (make-date 0 7 8 9 1 1 2020)])
    (define (read s) (let ([d (parse-date s now)]) (and d (date-identifier d))))
    (check-equal? "20240305T090807" (read "2024-03-05"))
    (check-equal? "20240305T143000" (read "2024-03-05 14:30"))
    (check-equal? "20240305T143009" (read "2024-03-05T14:30:09"))
    (check-equal? "20240305T143009" (read "20240305T143009"))
    (check-equal? #f (read "2024-02-30"))
    (check-equal? #f (read "2024-13-01"))
    (check-equal? #f (read "2024-03-05 25:00"))
    (check-equal? #f (read "tomorrow"))
    (check-equal? #f (read "2024-3-5"))))

(test "one-line trims text and makes each run of whitespace one space"
  (check-equal? "a b c" (one-line "  a\t\n b\x3000;c  ")))

(test "a text file is one ending .md, .org or .txt in any case"
  (check (text-name? "a.MD"))
  (check (text-name? "a.Org"))
  (check (text-name? "a.txt"))
  (check-equal? #f (text-name? "a.pdf"))
  (check-equal? #f (text-name? "a.org.gpg")))
