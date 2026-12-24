#!tuna
(import (tuna) (test) (buffers) (document) (syntax-highlighting) (markdown-test source))

(define spans markdown-test/source:spans)

(define (position b offset)
  (- (document:position (buffers:document b) (+ offset 1) (document:unit characters)) 1))

(define (faces-at b offset)
  (let* ([p (position b offset)]
         [span (find (lambda (s) (and (<= (car s) p) (< p (cadr s)))) (spans b syntax-highlighting:faces))])
    (if span
        (let ([f (cdr (assq 'face (caddr span)))])
          (list-sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) (if (symbol? f) (list f) f)))
        '())))

(define (faces-of text runs)
  (let loop ([i 0] [acc '()])
    (if (= i (string-length text))
        (reverse acc)
        (loop (+ i 1)
              (if (memv (string-ref text i) '(#\space #\newline))
                  acc
                  (cons (list i (let ([run (find (lambda (r) (and (<= (car r) i) (< i (cadr r)))) runs)]) (if run (caddr run) '())))
                        acc))))))

(define (check-faces text runs)
  (let ([b (markdown-test/source:settled (markdown-test/source:markdown-buffer "extent.md" text))])
    (check-equal? (faces-of text runs) (map (lambda (e) (list (car e) (faces-at b (car e)))) (faces-of text '())))))

;; md4c reports no link reference definition, and the block before one
;; takes it into its range; the block's faces and the definition's are
;; markdown-mode's.
(test "a definition after a block takes none of the block's faces, and its own"
  (check-faces "> q\n\n[r]: https://r.org\n"
               '((0 1 (markdown.markup.quote markup.quote)) (2 3 (markup.quote)) (5 6 (markdown.markup)) (6 7 (markdown.markup.reference)) (7 9 (markdown.markup)) (10 23 (markup.link.url))))
  (check-faces "    code\n\n[r]: https://r.org\n" '((4 8 (markup.raw.block)) (10 11 (markdown.markup)) (11 12 (markdown.markup.reference)) (12 14 (markdown.markup)) (15 28 (markup.link.url))))
  (check-faces "```\ncode\n```\n\n[r]: https://r.org\n"
               '((0 3 (markdown.markup markup.raw.block)) (4 8 (markup.raw.block)) (9 12 (markdown.markup markup.raw.block))
                 (14 15 (markdown.markup)) (15 16 (markdown.markup.reference)) (16 18 (markdown.markup)) (19 32 (markup.link.url))))
  ;; Were the block's faces to reach the definition, the comment in its
  ;; address would take the comment face; markdown-mode's syntax table
  ;; gives it one, where the address is read whole.
  (check-faces "<!-- x\n-->\n\n[r]: https://r.org/<!--y-->\n"
               '((0 11 (comment)) (12 13 (markdown.markup)) (13 14 (markdown.markup.reference)) (14 16 (markdown.markup)) (17 39 (markup.link.url)))))

(test "a definition after a heading leaves its markers marked"
  (check-faces "# H\n[r]: https://r.org\n"
               '((0 1 (markdown.markup.heading markup.heading.1)) (2 3 (markup.heading.1)) (4 5 (markdown.markup)) (5 6 (markdown.markup.reference)) (6 8 (markdown.markup)) (9 22 (markup.link.url))))
  (check-faces "Title\n===\n\n[r]: https://r.org\n"
               '((0 5 (markup.heading.1)) (6 9 (markdown.markup.heading markup.heading.1)) (11 12 (markdown.markup)) (12 13 (markdown.markup.reference)) (13 15 (markdown.markup)) (16 29 (markup.link.url)))))

(test "a quote's face reaches each line its > marks: a trailing >, an empty quote, a definition and an image without a place"
  (check-faces "> a\n>\n\nb\n" '((0 1 (markdown.markup.quote markup.quote)) (2 3 (markup.quote)) (4 5 (markdown.markup.quote markup.quote))))
  (check-faces ">\n" '((0 1 (markdown.markup.quote markup.quote))))
  (check-faces "> q\n>\n> [r]: https://r.org\n"
               '((0 1 (markdown.markup.quote markup.quote)) (2 3 (markup.quote)) (4 5 (markdown.markup.quote markup.quote))
                 (6 7 (markdown.markup.quote markup.quote)) (8 26 (markup.quote))))
  (check-faces "> a\n> ![](x)\n"
               '((0 1 (markdown.markup.quote markup.quote)) (2 3 (markup.quote)) (4 5 (markdown.markup.quote markup.quote)) (6 12 (markup.quote)))))

;; md4c starts the quote after the definitions at its start, so the lines
;; before take no face, where markdown-mode marks each >.
(test "definitions at a quote's start lie outside it"
  (check-faces "> [r]: https://r.org\n>\n> q\n" '((23 24 (markdown.markup.quote markup.quote)) (25 26 (markup.quote)))))
