#!tuna
(import (tuna) (test) (property) (denote names) (denote front-matter) (denote links))

(define types '(org markdown-yaml markdown-toml text))
(property-cases 1000)

(define (field fields key) (cdr (assq key fields)))

(define characters
  (string->list "aZ é日-_=@.:,;#[](){}<>|\\/\"'`~!?*+%&^$\t"))

(define words (string-of (element-of characters) 0 24))

(define keyword (string-of (element-of (string->list "abcDé日 _-#:,[]\"'")) 0 8))

(define (keyword-slugs keywords)
  (let loop ([slugs (remove "" (map keyword-slug keywords))] [seen '()])
    (cond
      [(null? slugs) (reverse seen)]
      [(member (car slugs) seen) (loop (cdr slugs) seen)]
      [else (loop (cdr slugs) (cons (car slugs) seen))])))

(define date (make-date 0 7 30 14 5 3 2024 19800))

(test "a front matter block written reads back with the title, keywords, identifier, signature and date written, for every type"
  (check-property ([type (element-of types)] [title words] [keywords (list-of keyword 0 4)]
                   [signature (string-of (element-of (string->list "1a =_-.")) 0 6)])
    (let* ([block (new-front-matter type title date keywords "20240305T143007" signature)]
           [fields (read-front-matter (string-append block "body: not: front matter\n") type)])
      (check-equal? (one-line title) (field fields 'title))
      (check-equal? (keyword-slugs keywords) (field fields 'keywords))
      (check-equal? "20240305T143007" (field fields 'identifier))
      (check-equal? (let ([s (signature-slug signature)]) (and (not (string=? s "")) s)) (field fields 'signature))
      (check-equal? 2024 (date-year (field fields 'date)))
      (check-equal? (string-length block) (field fields 'end)))))

(define (apply-edits text edits)
  (fold-left (lambda (t e) (string-append (substring t 0 (car e)) (caddr e) (substring t (cadr e) (string-length t))))
             text edits))

(define (other-lines text)
  (define keys '("title" "#+title" "tags" "#+filetags" "signature" "#+signature"))
  (define (lines s)
    (let loop ([i 0] [start 0] [out '()])
      (cond
        [(= i (string-length s)) (reverse (cons (substring s start i) out))]
        [(char=? (string-ref s i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring s start i) out))]
        [else (loop (+ i 1) start out)])))
  (remp (lambda (line)
          (exists (lambda (key)
                    (and (>= (string-length line) (string-length key)) (string=? key (substring line 0 (string-length key)))))
                  keys))
        (lines text)))

(test "rewriting a block and reading it gives the new values, and every line of another key is left as it was"
  (check-property ([type (element-of types)] [old words] [title words] [keywords (list-of keyword 0 4)]
                   [signature (string-of (element-of (string->list "1a =_-")) 0 4)]
                   [had-signature? boolean] [return? boolean])
    (let* ([block (new-front-matter type old date '("k") "20240305T143007" (if had-signature? "s" ""))]
           [plain (string-append block "body line\n\ntitle not: a key\n")]
           [text (if return?
                     (apply string-append (map (lambda (c) (if (char=? c #\newline) "\r\n" (string c))) (string->list plain)))
                     plain)]
           [after (apply-edits text (edit-front-matter text type (list (cons 'title title) (cons 'keywords keywords)
                                                                      (cons 'signature signature))))]
           [fields (read-front-matter after type)])
      (check-equal? (one-line title) (field fields 'title))
      (check-equal? (keyword-slugs keywords) (field fields 'keywords))
      (check-equal? (let ([s (signature-slug signature)]) (and (not (string=? s "")) s)) (field fields 'signature))
      (check-equal? (other-lines text) (other-lines after))
      (check-equal? '() (edit-front-matter after type (list (cons 'title title) (cons 'keywords keywords)
                                                            (cons 'signature signature)))))))

(test "a name made reads back with the identifier and the slugs of its parts"
  (check-property ([signature (string-of (element-of characters) 0 8)] [title words]
                   [keywords (list-of keyword 0 4)] [extension (element-of '(".md" ".org" ".txt" ".pdf" ".org.gpg" ""))])
    (let ([parts (parse-name (format-name "20240305T143007" signature title keywords extension))]
          [present (lambda (s) (and (not (string=? s "")) s))])
      (check-equal? "20240305T143007" (field parts 'identifier))
      (check-equal? (present (signature-slug signature)) (field parts 'signature))
      (check-equal? (present (title-slug title)) (field parts 'title))
      (check-equal? (keyword-slugs keywords) (field parts 'keywords))
      (check-equal? extension (field parts 'extension)))))

(define link-text
  (string-of (element-of (string->list "ab [](){}<>|\\*_`\":!")) 0 16))

(test "a link written is found whole with its identifier, between other text, whatever its description"
  (check-property ([type (element-of types)] [description link-text] [before (element-of '("" "x " "[a] " "(b) " "\\ "))]
                   [after (element-of '("" " y" " [c](d)" " ]]" ")"))])
    (let* ([link (format-link type "20240305T143007" description)]
           [found (find-links (string-append before link after))])
      (check-equal? 1 (length found))
      (check-equal? "20240305T143007" (field (car found) 'identifier))
      (check-equal? (string-length before) (field (car found) 'start))
      (check-equal? (+ (string-length before) (string-length link)) (field (car found) 'end)))))

(test "a query link written is found with its words"
  (check-property ([type (element-of '(org markdown-yaml))] [words (string-of (element-of (string->list "ab ()[]<>|\\.*+")) 1 12)])
    (let ([found (find-links (format-query-link type 'contents words))])
      (check-equal? 1 (length found))
      (check-equal? (let ([trimmed (let loop ([s words])
                                     (cond
                                       [(and (> (string-length s) 0) (char=? (string-ref s 0) #\space))
                                        (loop (substring s 1 (string-length s)))]
                                       [(and (> (string-length s) 0) (char=? (string-ref s (- (string-length s) 1)) #\space))
                                        (loop (substring s 0 (- (string-length s) 1)))]
                                       [else s]))])
                      trimmed)
                    (field (car found) 'words)))))
