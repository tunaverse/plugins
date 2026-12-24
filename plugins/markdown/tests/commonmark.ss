#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (modes) (buffers) (document) (views) (layout) (files) (auto-mode)
        (echo-area) (syntax-highlighting) (outline) (md4c) (markdown) (markdown-test source))

(define settled markdown-test/source:settled)
(define spans markdown-test/source:spans)

;; The spec md4c's own tests read, from the checkout the manifest fetches.
(define spec-path
  (find file-exists?
        (map (lambda (d) (string-append (path-parent (if (pair? d) (car d) d)) "/vendor/md4c/test/spec.txt"))
             (library-directories))))

(define (lines-of text)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length text)) (reverse (if (< start i) (cons (substring text start i) acc) acc))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) acc))]
      [else (loop (+ i 1) start acc)])))

(define (with-tabs s) (list->string (map (lambda (c) (if (char=? c #\x2192) #\tab c)) (string->list s))))

(define fence "````````````````````````````````")

;; Each example is its Markdown and its HTML, with → for a tab.
(define examples
  (let loop ([lines (lines-of (call-with-input-file spec-path get-string-all))] [acc '()])
    (cond
      [(null? lines) (reverse acc)]
      [(string=? (car lines) (string-append fence " example"))
       (let take ([lines (cdr lines)] [part '()] [markdown #f])
         (cond
           [(and (not markdown) (string=? (car lines) "."))
            (take (cdr lines) '() (apply string-append (reverse part)))]
           [(string=? (car lines) fence)
            (loop (cdr lines) (cons (cons (with-tabs markdown) (with-tabs (apply string-append (reverse part)))) acc))]
           [else (take (cdr lines) (cons (string-append (car lines) "\n") part) markdown)]))]
      [else (loop (cdr lines) acc)])))

(define (file-bytes path) (call-with-port (open-file-input-port path) get-bytevector-all))

(define (home-file path) (string-append (getenv "HOME") "/" path))

(define (position b offset)
  (- (document:position (buffers:document b) (+ offset 1) (document:unit characters)) 1))

(define (faces-at b p)
  (let ([span (find (lambda (s) (and (<= (car s) p) (< p (cadr s)))) (spans b syntax-highlighting:faces))])
    (if span
        (let ([f (cdr (assq 'face (caddr span)))]) (if (symbol? f) (list f) f))
        '())))

;; md4c's text records with the faces of the elements around each.
(define (text-records blocks)
  (define (block b faces acc)
    (cond
      [(markdown-paragraph? b) (inlines (markdown-paragraph-inlines b) faces acc)]
      [(markdown-heading? b)
       (inlines (markdown-heading-inlines b)
                (cons (vector-ref '#(markup.heading.1 markup.heading.2 markup.heading.3 markup.heading.4 markup.heading.5
                                     markup.heading.6)
                                  (- (markdown-heading-level b) 1))
                      faces)
                acc)]
      [(markdown-quote? b) (fold-left (lambda (acc c) (block c (cons 'markup.quote faces) acc)) acc (markdown-quote-blocks b))]
      [(markdown-list? b) (fold-left (lambda (acc c) (block c faces acc)) acc (markdown-list-items b))]
      [(markdown-item? b) (fold-left (lambda (acc c) (block c faces acc)) acc (markdown-item-blocks b))]
      [(markdown-table? b)
       (fold-left (lambda (acc cell) (inlines cell faces acc)) acc
                  (apply append (markdown-table-header b) (markdown-table-rows b)))]
      [else acc]))
  (define (inlines xs faces acc)
    (fold-left
      (lambda (acc x)
        (cond
          [(markdown-text? x) (if (markdown-inline-start x) (cons (list (markdown-inline-start x) (markdown-inline-end x) faces) acc) acc)]
          [(markdown-span? x)
           (let ([face (assq (markdown-span-kind x) '((emphasis . markup.italic) (strong . markup.strong)
                                                      (strikethrough . markup.strikethrough) (code . markup.raw)))])
             (inlines (markdown-span-inlines x) (if (and face (markdown-inline-start x)) (cons (cdr face) faces) faces) acc))]
          [(markdown-link? x) (inlines (markdown-link-inlines x) (if (markdown-inline-start x) (cons 'markup.link faces) faces) acc)]
          [(markdown-image? x) (inlines (markdown-image-inlines x) (if (markdown-inline-start x) (cons 'markup.link faces) faces) acc)]
          [else acc]))
      acc xs))
  (reverse (fold-left (lambda (acc b) (block b '() acc)) '() blocks)))

;; An autolink is <, a scheme, :, and no space or < up to >, or an email
;; address; any other < before a letter, /, ! or ? may start raw HTML.
(define (raw-html? text)
  (let ([n (string-length text)])
    (define (autolink-end i)
      (let loop ([j (+ i 1)] [colon? #f] [at? #f])
        (cond
          [(= j n) #f]
          [(char=? (string-ref text j) #\>) (and (or colon? at?) j)]
          [(memv (string-ref text j) '(#\space #\tab #\newline #\<)) #f]
          [else (loop (+ j 1) (or colon? (char=? (string-ref text j) #\:)) (or at? (char=? (string-ref text j) #\@)))])))
    (let loop ([i 0])
      (and (< (+ i 1) n)
           (or (and (char=? (string-ref text i) #\<)
                    (let ([c (string-ref text (+ i 1))]) (or (char-alphabetic? c) (memv c '(#\/ #\! #\?))))
                    (not (autolink-end i)))
               (loop (+ i 1)))))))

(define (decoded s)
  (let loop ([cs (string->list s)] [acc '()])
    (cond
      [(null? cs) (list->string (reverse acc))]
      [(char=? (car cs) #\&)
       (let* ([rest (list->string cs)] [semi (let find ([k 0]) (cond [(= k (string-length rest)) #f] [(char=? (string-ref rest k) #\;) k] [else (find (+ k 1))]))]
              [name (and semi (substring rest 1 semi))]
              [c (and name (cond
                             [(assoc name '(("amp" . #\&) ("lt" . #\<) ("gt" . #\>) ("quot" . #\"))) => cdr]
                             [(and (> (string-length name) 1) (char=? (string-ref name 0) #\#))
                              (let ([v (if (memv (string-ref name 1) '(#\x #\X))
                                           (string->number (substring name 2 (string-length name)) 16)
                                           (string->number (substring name 1 (string-length name))))])
                                (and v (integer->char v)))]
                             [else #f]))])
         (if c (loop (list-tail cs (+ semi 1)) (cons c acc)) (loop (cdr cs) (cons #\& acc))))]
      [else (loop (cdr cs) (cons (car cs) acc))])))

(define (squeezed s)
  (let loop ([cs (string->list s)] [acc '()] [space? #t])
    (cond
      [(null? cs) (list->string (reverse (if (and (pair? acc) (char=? (car acc) #\space)) (cdr acc) acc)))]
      [(char-whitespace? (car cs)) (loop (cdr cs) (if space? acc (cons #\space acc)) #t)]
      [else (loop (cdr cs) (cons (car cs) acc) #f)])))

;; The HTML's headings as (level text top?), top? when no blockquote or
;; li holds it; an image stands for its alt text.
(define (html-headings html)
  (let ([n (string-length html)])
    (let loop ([i 0] [depth 0] [heading #f] [text '()] [acc '()])
      (cond
        [(= i n) (reverse acc)]
        [(char=? (string-ref html i) #\<)
         (let* ([close (let find ([k i]) (if (char=? (string-ref html k) #\>) k (find (+ k 1))))]
                [tag (substring html (+ i 1) close)]
                [name (let take ([k (if (and (> (string-length tag) 0) (char=? (string-ref tag 0) #\/)) 1 0)])
                        (if (or (= k (string-length tag)) (memv (string-ref tag k) '(#\space #\/ #\newline)))
                            (substring tag 0 k)
                            (take (+ k 1))))])
           (cond
             [(member name '("blockquote" "li")) (loop (+ close 1) (+ depth 1) heading text acc)]
             [(member name '("/blockquote" "/li")) (loop (+ close 1) (- depth 1) heading text acc)]
             [(member name '("h1" "h2" "h3" "h4" "h5" "h6"))
              (loop (+ close 1) depth (list (- (char->integer (string-ref name 1)) 48) (= depth 0)) '() acc)]
             [(and heading (member name '("/h1" "/h2" "/h3" "/h4" "/h5" "/h6")))
              (loop (+ close 1) depth #f '()
                    (cons (list (car heading) (squeezed (decoded (apply string-append (reverse text)))) (cadr heading)) acc))]
             [(and heading (string=? name "img"))
              (let* ([alt (let find ([k 0]) (cond [(> (+ k 5) (string-length tag)) #f] [(string=? (substring tag k (+ k 5)) "alt=\"") (+ k 5)] [else (find (+ k 1))]))]
                     [alt-end (and alt (let find ([k alt]) (if (char=? (string-ref tag k) #\") k (find (+ k 1)))))])
                (loop (+ close 1) depth heading (if alt (cons (substring tag alt alt-end) text) text) acc))]
             [else (loop (+ close 1) depth heading text acc)]))]
        [heading (loop (+ i 1) depth heading (cons (string (string-ref html i)) text) acc)]
        [else (loop (+ i 1) depth heading text acc)]))))

;; The levels of the headings drawn: runs that touch and share a heading
;; face are one heading. A heading's own markers carry its face for its
;; size alone, so they are passed over.
(define (drawn-heading-levels b)
  (let loop ([runs (spans b syntax-highlighting:faces)] [last-end #f] [acc '()])
    (if (null? runs)
        (reverse acc)
        (let* ([r (car runs)] [f (cdr (assq 'face (caddr r)))] [faces (if (symbol? f) (list f) f)]
               [level (exists (lambda (face) (let ([s (symbol->string face)])
                                                 (and (= (string-length s) 16) (string=? (substring s 0 15) "markup.heading.")
                                                      (- (char->integer (string-ref s 15)) 48))))
                              faces)])
          (if (eq? (car faces) 'markdown.markup.heading)
              (loop (cdr runs) last-end acc)
              (loop (cdr runs) (and level (cadr r))
                    (if (and level (not (and last-end (= last-end (car r)) (pair? acc) (= (car acc) level))))
                        (cons level acc)
                        acc)))))))

(define (marker-face? f)
  (let ([name (symbol->string f)])
    (or (string=? name "markdown.markup")
        (and (> (string-length name) 16) (string=? "markdown.markup." (substring name 0 16))))))

(define (outline-names b)
  (let ([o (outline:get b)] [found '()])
    (when o (outline:walk o (lambda (e ancestors) (set! found (cons (outline:entry-name e) found)))))
    (reverse found)))

(options:set! markdown:front-matter #f)

(test "the spec has its 652 examples"
  (check-equal? 652 (length examples)))

(define (check-example k markdown html)
  (let ([path (home-file (format "commonmark/~a.md" k))])
    (call-with-port (open-file-output-port path (file-options no-fail)) (lambda (p) (put-bytevector p (string->utf8 markdown))))
    (let ([b (files:visit path)])
      (layout:switch-to-buffer b)
      (settled b)
      (let ([version (buffers:version b)] [n (document:length (buffers:document b))])
        (test-user:press! "M-> M-< C-n C-x C-s")
        (check-equal? (list k version #f) (list k (buffers:version b) (buffers:modified? b)))
        (check-equal? (list k (string->utf8 markdown)) (list k (file-bytes path)))
        (for-each
          (lambda (layer)
            (for-each (lambda (s) (unless (< 0 (car s) (cadr s) n) (check-equal? (list k 'inside) (list k s)))) (spans b layer)))
          (list syntax-highlighting:faces markdown:source-links markdown:task-boxes))
        (let loop ([runs (spans b syntax-highlighting:faces)])
          (when (and (pair? runs) (pair? (cdr runs)))
            (unless (<= (cadar runs) (caadr runs)) (check-equal? (list k 'overlap) (list k (car runs) (cadr runs))))
            (loop (cdr runs))))
        (let-values ([(layers data) (markdown-test/source:highlight markdown (markdown:dialect))])
          (let ([patterns (markdown-test/source:pattern-ranges layers data)])
            (for-each
              (lambda (record)
                (do ([i (car record) (+ i 1)]) ((= i (cadr record)))
                  (let ([faces (faces-at b (position b i))])
                    (unless (or (markdown-test/source:within-patterns? patterns i (+ i 1))
                                (and (not (exists marker-face? faces)) (for-all (lambda (f) (memq f faces)) (caddr record))))
                      (check-equal? (list k i (caddr record)) (list k i faces))))))
              (text-records (markdown-parse markdown ((enum-set-constructor markdown-default-flags) (markdown:dialect)))))))
        (unless (raw-html? markdown)
          (let ([headings (html-headings html)])
            (check-equal? (list k (map (lambda (h) (if (string=? (cadr h) "") "-" (cadr h))) (filter caddr headings)))
                          (list k (outline-names b)))
            (check-equal? (list k (map car (filter (lambda (h) (not (string=? (cadr h) ""))) headings)))
                          (list k (drawn-heading-levels b))))))
      (buffers:kill! b))))

(test "every example of the CommonMark spec opens, is moved through and saved unchanged; its spans lie in its text and its runs do not overlap; no markup covers md4c's text, which carries its elements' faces, but where markdown-mode's patterns read a definition, a reference link or a footnote marker in it; and its headings are the spec's"
  (mkdir (home-file "commonmark"))
  (let loop ([examples examples] [k 1])
    (unless (null? examples)
      (check-example k (caar examples) (cdar examples))
      (loop (cdr examples) (+ k 1)))))
