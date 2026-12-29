(library (org highlight)
  (export make-highlight)
  (import (chezscheme) (document) (org-syntax))

  (define (source-exclusions text node body)
    (define start (org-start body))
    (define end (org-end body))
    (define excluded '())
    (define (exclude! a b)
      (when (fx< a b)
        (set! excluded (cons (cons (fx- a start) (fx- b start)) excluded))))
    (let lines ([i start] [indent end] [prefixes '()])
      (if (fx= i end)
          (for-each (lambda (p) (exclude! (car p) (fxmin (cdr p) (fx+ (car p) indent)))) prefixes)
          (let* ([a (let loop ([j i])
                      (if (and (fx< j end) (memv (string-ref text j) '(#\space #\tab))) (loop (fx+ j 1)) j))]
                 [b (let loop ([j a])
                      (if (or (fx= j end) (char=? (string-ref text j) #\newline)) j (loop (fx+ j 1))))])
            (lines (fxmin end (fx+ b 1))
                   (if (or (fx= a b) (char=? (string-ref text a) #\return)) indent (fxmin indent (fx- a i)))
                   (cons (cons i a) prefixes)))))
    (vector-for-each (lambda (r) (when (eq? (org-kind r) 'escape) (exclude! (org-start r) (org-end r))))
                     (org-markup node))
    (list-sort (lambda (a b) (fx< (car a) (car b))) excluded))

  ;; The job compares non-overlapping runs after an edit. A nested face
  ;; must keep the surrounding ones even when only its own run is resent.
  (define (face-runs spans)
    (define (before? a b)
      (or (fx< (car a) (car b)) (and (fx= (car a) (car b)) (fx> (cadr a) (cadr b)))))
    (let loop ([spans (list-sort before? (reverse spans))] [active '()] [at 0] [runs '()])
      (cond
        [(and (pair? active) (fx<= (caar active) at)) (loop spans (cdr active) at runs)]
        [(and (pair? spans) (fx= (caar spans) at))
         ;; Repeating the same emphasis can nest thousands deep. Copying
         ;; every enclosing face at each boundary would be quadratic.
         (let* ([f (caddar spans)] [outer (if (null? active) '() (cdar active))]
                [faces (cons f (remq f outer))])
           (loop (cdr spans) (cons (cons (cadar spans) faces) active) at runs))]
        [(pair? active)
         (let ([end (if (null? spans) (caar active) (fxmin (caar active) (caar spans)))])
           (loop spans active end (cons (list at end (list (cons 'face (cdar active)))) runs)))]
        [(pair? spans) (loop spans active (caar spans) runs)]
        [else (list->vector (reverse runs))])))

  (define levels '#(org.level-1 org.level-2 org.level-3 org.level-4 org.level-5 org.level-6 org.level-7 org.level-8))

  (define (highlight doc input edits)
    (define text (document:text doc))
    (define tree (org-parse text (car input) '("denote")))
    (define faces '())
    (define links '())
    (define boxes '())
    (define embedded '())
    (define (face role) (cdr (assq role (cdr input))))
    (define (slice r) (substring text (org-start r) (org-end r)))
    (define (paint r f)
      (when (and r (fx< (org-start r) (org-end r)))
        (set! faces (cons (list (org-start r) (org-end r) f) faces))))
    (define (complete? n)
      (let ([count (org-part n 'count)] [total (org-part n 'total)])
        (and count (fx< (org-start count) (org-end count)) (string=? (slice count) (if total (slice total) "100")))))
    (define (source! n)
      (let ([body (org-part n 'body)] [language (org-part n 'language)])
        (when (and body language (fx< (org-start body) (org-end body)))
          (set! embedded
            (cons (list (org-start body) (org-end body)
                        `((language . ,(slice language)) (excluded . ,(source-exclusions text n body)) (base . org.block)))
                  embedded)))))
    (define (visit n)
      (define (part name f) (paint (org-part n name) f))
      (define (marks f) (vector-for-each (lambda (r) (paint r f)) (org-markup n)))
      (case (org-kind n)
        [(headline)
         (part 'line (vector-ref levels (fxmod (fx- (org-property n 'level) 1) 8)))
         (case (org-property n 'todo-type)
           [(done) (part 'todo 'org.done) (part 'title 'org.done)]
           [(todo) (part 'todo 'org.todo)])
         (part 'priority 'org.priority)
         (part 'comment 'org.keyword)
         (part 'tags 'org.tag)]
        [(bold italic underline strike-through) (paint n (face (org-kind n)))]
        [(code fixed-width) (paint n (face 'code))]
        [(verbatim) (paint n 'org.verbatim)]
        [(link)
         (paint n (face 'link))
         (set! links (cons (list (org-start n) (org-end n) '()) links))]
        [(item)
         (part 'bullet 'org.bullet)
         (when (org-property n 'checkbox)
           (let ([box (org-part n 'checkbox)])
             (paint box 'org.checkbox)
             (set! boxes (cons (list (org-start box) (org-end box) '()) boxes))))
         (part 'tag (face 'bold))
         (part 'separator (face 'bold))]
        [(statistics-cookie) (paint n (if (complete? n) 'org.done 'org.todo))]
        [(table-row) (paint n 'org.table)]
        [(horizontal-rule) (paint n 'org.rule)]
        [(timestamp) (paint n 'org.date)]
        [(planning) (marks 'org.keyword)]
        [(drawer property-drawer) (part 'open 'org.drawer) (part 'close 'org.drawer)]
        [(node-property) (marks 'org.keyword) (part 'value 'org.value)]
        [(keyword)
         (paint n 'org.keyword)
         (case (org-property n 'key)
           [("TITLE") (part 'value 'org.title)]
           [("AUTHOR" "EMAIL" "DATE" "SUBTITLE") (part 'value 'org.value)])]
        [(comment) (paint n (face 'comment))]
        [(src-block example-block export-block comment-block quote-block verse-block special-block dynamic-block)
         (part 'open 'org.delimiter)
         (part 'close 'org.delimiter)
         (part 'body (if (eq? (org-kind n) 'comment-block) (face 'comment) 'org.block))
         (when (eq? (org-kind n) 'src-block) (source! n))])
      (vector-for-each visit (org-children n)))
    (visit tree)
    (values (list (face-runs faces) (list->vector (reverse links))
                  (list->vector (reverse boxes)) (list->vector (reverse embedded))) #t))

  (define (make-highlight) highlight))
