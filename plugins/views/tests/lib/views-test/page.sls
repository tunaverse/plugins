#!tuna
(plugin (views-test page))
(import (views) (web) (buffers) (document) (test-user) (views-test text))

(define-record-type %page
  (sealed #t)
  (fields client height (mutable answer) placements asked own?))

(define (open height)
  (letrec ([page (make-%page
                   (test-user:open-client (lambda (client) (answer-questions! page)))
                   height
                   (lambda (name value) 'null)
                   (make-eqv-hashtable)
                   (make-eqv-hashtable)
                   #t)])
    page))

;; A question a screen carries is answered once, as the page's scroller
;; answers it, with what the answer procedure gives for it, if anything.
;; The procedure is given the question's kind and what the scroller is
;; drawn for it: the placement for "settled"; the question for "row" and
;; for "shown", with the id of the view's element as "in" and, for
;; "shown", what is marked in that element as "marks". What it gives is
;; the answer's fields as the scroller sends them, its state among them.
(define (answer-questions! page)
  (let ([c (%page-client page)])
    (fold-left
      (lambda (answered? s)
        (let* ([question (read-json (test-user:element-attribute s "question"))] [q (field question "q")]
               [kind (field question "kind")] [asked (cons (cons "in" (test-user:element-attribute s "id")) question)])
          (if (hashtable-contains? (%page-asked page) q)
              answered?
              (let ([answer ((%page-answer page) kind
                             (cond
                               [(equal? kind "settled") (read-json (test-user:element-attribute s "place"))]
                               [(equal? kind "shown") (cons (cons "marks" (watched s)) asked)]
                               [else asked]))])
                (hashtable-set! (%page-asked page) q #t)
                (if (pair? answer)
                    (begin
                      (web:post-report! c
                        (append (list (cons "type" "view") (cons "id" (number s "data-view")) (cons "q" q))
                                (remp (lambda (f) (member (car f) '("type" "id" "q"))) answer)))
                      #t)
                    answered?)))))
      #f
      (test-user:elements-with (test-user:screen c) "question"))))

(define (client page) (%page-client page))

;; A page that stands for a client another aid opened, so a test reports
;; through this one: it reads the screen that client was given, and
;; answers no step.
(define (of client height)
  (make-%page client height (lambda (name value) 'null) (make-eqv-hashtable) (make-eqv-hashtable) #f))

;; A page for a client another aid opened that carries out every step
;; its screens bring, as a browser's page does, each to its whole length
;; with the view's first line at the top: for a test whose keys scroll
;; but which does not ask where to.
(define (stepping client height)
  (let ([page (of client height)])
    (%page-answer-set! page
      (lambda (name value)
        (if (equal? name "settled")
            ((report-answer page (step-view page (field value "n")) 1) name value)
            'null)))
    (test-user:set-screened! client (lambda (client) (answer-questions! page)))
    page))

(define (step-view page n)
  (let* ([scroller (find (lambda (s) (eqv? n (field (read-json (test-user:element-attribute s "place")) "n")))
                         (test-user:elements-with (test-user:screen (%page-client page)) "place"))]
         [id (test-user:element-attribute scroller "id")])
    (views:find (string->number (substring id 5 (string-length id))))))

(define (set-answer! page answer) (%page-answer-set! page answer))

(define (number element name)
  (let ([v (test-user:element-attribute element name)])
    (and v (string->number v))))

;; The position an element's mark names: its letter's digits, the start
;; of the text or the node it stands for, in the buffer of the view it is
;; drawn in.
(define (mark-position element)
  (let ([at (test-user:element-attribute element "data-tuna-at")])
    (and at (fx> (string-length at) 1) (memv (string-ref at 0) '(#\t #\n))
         (let ([end (let loop ([i 1]) (if (and (fx< i (string-length at)) (char-numeric? (string-ref at i))) (loop (fx+ i 1)) i))])
           (and (fx> end 1) (string->number (substring at 1 end)))))))

(define (%view-document view-element)
  (buffers:document (views:buffer (views:find (number view-element "data-view")))))

(define (%row-start doc line)
  (let loop ([p (document:line-start doc line)])
    (if (and (< p (document:length doc)) (document:node? (document:token doc p))) (loop (+ p 1)) p)))

(define (%row-line doc row)
  (let ([at (mark-position row)])
    (and at (document:line doc at))))

;; What a page finds of each range a watch marked inside ELEMENT: its
;; name and the positions its text stands for, read from the marks around
;; it. Text is counted from the mark of the element around it, a run of
;; escapes by its width; a node's element stands for the node.
(define (watched element)
  (let ([at #f] [width 1] [open '()] [found '()])
    (define (enter! e)
      (let ([mark (test-user:element-attribute e "data-tuna-at")])
        (when (and mark (fx> (string-length mark) 1))
          (case (string-ref mark 0)
            [(#\t) (set! at (mark-position e))
                   (set! width (let ([x (let loop ([i 1]) (cond [(fx= i (string-length mark)) #f] [(char=? (string-ref mark i) #\x) i] [else (loop (fx+ i 1))]))])
                                 (if x (string->number (substring mark (fx+ x 1) (string-length mark))) 1)))]
            [(#\n) (set! at #f)]
            [else (void)]))))
    (let walk ([node element])
      (cond
        [(string? node)
         (when at
           (let ([after (+ at (quotient (string-length node) width))])
             (for-each (lambda (o) (unless (vector-ref o 1) (vector-set! o 1 at)) (vector-set! o 2 after)) open)
             (set! at after)))]
        [(and (pair? node) (symbol? (car node)) (not (eq? (car node) '\x40;)))
         (enter! node)
         (let ([name (test-user:element-attribute node "data-tuna-range")]
               [children (let ([rest (cdr node)]) (if (and (pair? rest) (pair? (car rest)) (eq? (caar rest) '\x40;)) (cdr rest) rest))])
           (cond
             [(not name) (for-each walk children)]
             [(let ([mark (test-user:element-attribute node "data-tuna-at")]) (and mark (char=? (string-ref mark 0) #\n)))
              (set! found (cons (list name (mark-position node) (number node "data-to")) found))]
             [else
              (let ([o (vector name #f #f)])
                (set! open (cons o open))
                (for-each walk children)
                (set! open (remq o open))
                (when (vector-ref o 1)
                  (set! found (cons (list name (vector-ref o 1) (vector-ref o 2)) found))))]))]))
    (reverse found)))

;; The elements that stand for lines: each line, and each node drawn
;; whole.
(define (%line-elements element)
  (filter (lambda (e)
            (let ([class (test-user:element-attribute e "class")])
              (and class (or (member "line" (%words class)) (member "whole" (%words class))))))
          (test-user:elements-with element "data-tuna-at")))

(define (%words s)
  (let loop ([cs (string->list s)] [word '()] [acc '()])
    (cond
      [(null? cs) (reverse (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [(char=? (car cs) #\space) (loop (cdr cs) '() (if (null? word) acc (cons (list->string (reverse word)) acc)))]
      [else (loop (cdr cs) (cons (car cs) word) acc)])))

(define (view-in sxml view)
  (let ([id (number->string (views:id view))])
    (find (lambda (e) (equal? id (test-user:element-attribute e "data-view")))
          (test-user:elements sxml "view"))))

;; Drawing the view again, as a page would be sent it, rather than reading
;; the layout's screen, lets a test show a view the layout does not.
(define (view-element page view)
  (let ([c (%page-client page)])
    (web:send-screen! c (views:draw view c) "views")
    (view-in (test-user:screen c) view)))

(define (shown-element page view)
  (view-in (test-user:screen (%page-client page)) view))

;; A view's element carries what sizes its text and where it keeps the
;; cursor, as custom properties in its style.
(define (style-property element name)
  (let ([style (test-user:element-attribute element "style")])
    (and style
         (let loop ([parts (split style #\;)])
           (cond
             [(null? parts) #f]
             [(let ([kv (split (car parts) #\:)])
                (and (= (length kv) 2) (equal? (trim (car kv)) name) (trim (cadr kv))))]
             [else (loop (cdr parts))])))))

(define (split s c)
  (let loop ([cs (string->list s)] [cur '()] [acc '()])
    (cond
      [(null? cs) (reverse (cons (list->string (reverse cur)) acc))]
      [(char=? (car cs) c) (loop (cdr cs) '() (cons (list->string (reverse cur)) acc))]
      [else (loop (cdr cs) (cons (car cs) cur) acc)])))

(define (trim s)
  (let* ([cs (string->list s)]
         [drop (lambda (cs) (let loop ([cs cs]) (if (and (pair? cs) (char-whitespace? (car cs))) (loop (cdr cs)) cs)))])
    (list->string (reverse (drop (reverse (drop cs)))))))

(define (shown html)
  (let ([c (test-user:client)])
    (web:send-screen! c html "views")
    (test-user:screen c)))

(define (element-for-no-client view)
  (view-in (shown (views:draw view #f)) view))

(define (line-marks element)
  (let ([doc (%view-document element)])
    (map (lambda (l)
           (let* ([at (mark-position l)] [line (document:line doc at)])
             (cons line (if (= at (%row-start doc line)) (list (cons "line" line)) (list (cons "at" at))))))
         (filter (lambda (l) (equal? "line" (test-user:element-attribute l "class")))
                 (test-user:elements element "line")))))

;; The view's own stand-ins are the first and third children of its
;; element: those of a line cut across lie inside the line.
(define (stand-ins element)
  (let ([all (filter (lambda (s) (test-user:element-attribute s "data-tuna-count"))
                     (test-user:elements element "view-spacer"))]
        [cut (apply append (map (lambda (l) (test-user:elements l "view-spacer")) (test-user:elements element "line")))])
    (remp (lambda (s) (memq s cut)) all)))

(define (spacer element side)
  (let ([own (stand-ins element)])
    (and (pair? own) (if (equal? side "above") (car own) (car (last-pair own))))))

(define (spacer-lines element side)
  (let* ([s (spacer element side)] [n (and s (number s "data-tuna-count"))])
    (if (and n (> n 0)) (list n) '())))

(define (drawn page view)
  (let* ([e (view-element page view)] [ls (map car (line-marks e))])
    (list (car ls) (car (last-pair ls)) (length ls) (spacer-lines e "above") (spacer-lines e "below"))))

;; A prop's JSON holds numbers, strings, booleans, arrays and objects, read
;; here into numbers, strings, booleans, vectors and alists.
(define (read-json text)
  (let ([p (open-input-string text)])
    (define (skip) (when (and (char? (peek-char p)) (char-whitespace? (peek-char p))) (read-char p) (skip)))
    (define (value)
      (skip)
      (let ([c (peek-char p)])
        (cond
          [(char=? c #\{) (read-char p) (members '())]
          [(char=? c #\[) (read-char p) (items '())]
          [(char=? c #\") (read p)]
          [(char=? c #\t) (get-string-n p 4) #t]
          [(char=? c #\f) (get-string-n p 5) #f]
          [(char=? c #\n) (get-string-n p 4) 'null]
          [else (let loop ([cs '()])
                  (let ([c (peek-char p)])
                    (if (and (char? c) (or (char-numeric? c) (memv c '(#\- #\+ #\. #\e #\E))))
                        (loop (cons (read-char p) cs))
                        (string->number (list->string (reverse cs))))))])))
    (define (members acc)
      (skip)
      (if (char=? (peek-char p) #\})
          (begin (read-char p) (reverse acc))
          (let ([key (begin (skip) (read p))])
            (skip) (read-char p)
            (let ([v (value)])
              (skip)
              (when (char=? (peek-char p) #\,) (read-char p))
              (members (cons (cons key v) acc))))))
    (define (items acc)
      (skip)
      (if (char=? (peek-char p) #\])
          (begin (read-char p) (list->vector (reverse acc)))
          (let ([v (value)])
            (skip)
            (when (char=? (peek-char p) #\,) (read-char p))
            (items (cons v acc)))))
    (value)))

(define (scroller element)
  (car (test-user:elements-with element "place")))

(define (prop element name)
  (let ([text (test-user:element-attribute (scroller element) name)])
    (and text (read-json text))))

(define (field alist key) (let ([e (assoc key alist)]) (and e (cdr e))))

;; The rows are numbered on from the nearest drawn row at or before a
;; line, a line per row, as the page this stands for lays them out; a row
;; drawn whole is the row of each of its lines.
(define (first-drawn element)
  (let* ([doc (%view-document element)] [row (find (lambda (e) (%row-line doc e)) (test-user:elements-with element "data-tuna-row"))])
    (if row (cons (%row-line doc row) (number row "data-tuna-row")) (cons 1 0))))

(define (row-of-line element line)
  (let* ([doc (%view-document element)]
         [rows (filter (lambda (e) (%row-line doc e)) (test-user:elements-with element "data-tuna-row"))]
         [before (filter (lambda (e) (<= (%row-line doc e) line)) rows)])
    (if (null? before)
        (let ([first (first-drawn element)]) (+ (cdr first) (- line (car first))))
        (let* ([at (car (last-pair before))] [n (+ (number at "data-tuna-row") (- line (%row-line doc at)))]
               [next (find (lambda (e) (> (%row-line doc e) line)) rows)])
          (if next (min n (- (number next "data-tuna-row") 1)) n)))))

(define (line-of-row element row)
  (let ([first (first-drawn element)]) (+ (car first) (- row (cdr first)))))

(define (total-rows element)
  (let ([above (spacer element "above")] [below (spacer element "below")])
    (+ (number above "data-tuna-count") (length (test-user:elements-with element "data-tuna-row"))
       (number below "data-tuna-count"))))

(define (line-of-element element id)
  (let* ([doc (%view-document element)]
         [line (find (lambda (l) (exists (lambda (x) (equal? id (test-user:element-attribute x "id")))
                                         (test-user:elements-with l "id")))
                     (reverse (%line-elements element)))])
    (and line (%row-line doc line))))

;; A view keeps the cursor in view where its keep names an element under
;; a number the page has not seen. A page lays no place whose number it
;; has seen, nor once it has laid one, a place its own rest made.
(define (placement page view)
  (let* ([e (view-element page view)]
         [place (prop e "place")] [keep (prop e "keep")]
         [n (field place "n")] [k (and keep (field keep "n"))]
         [seen (hashtable-ref (%page-placements page) (views:id view) '(#f . #f))]
         [follow? (and keep (let ([to (field keep "to")]) (or (string? to) (eq? to #t))))]
         [at (field place "at")] [to (field place "to")]
         [kind (cond [follow? 'follow] [(not at) 'position] [(equal? at "start") 'top] [(equal? at "end") 'bottom] [else 'center])]
         [new? (if follow? (not (eqv? k (cdr seen))) (not (or (eqv? n (car seen)) (and (car seen) (field place "mine")))))])
    (hashtable-set! (%page-placements page) (views:id view) (cons n k))
    (list (if new? 'new 'same) kind
          (cond
            [(eq? to #t) (caret-line e)]
            [(string? to) (line-of-element e to)]
            [else (line-of-row e (vector-ref to 0))]))))

;; The line the primary cursor's caret is painted in, which a placement
;; or a keep names as true.
(define (caret-line element)
  (let ([primary (find (lambda (c) (vector-ref c 2)) (vector->list (or (prop element "carets") '#())))])
    (and primary (document:line (%view-document element) (vector-ref primary 0)))))

;; The page lays out every line 20 px high: TOP is the line at its top
;; edge and OFFSET the px of it above the edge. A line not drawn lies in
;; a stand-in, which names it by its count, a line per row. The foot's
;; rows lie below the page's height.
(define (report! page view top offset settled? . overrides)
  (apply post-report! page view top offset settled? overrides)
  (test-user:settle))

(define (post-report! page view top offset settled? . overrides)
  (web:post-report! (%page-client page) (apply report-item page view top offset settled? overrides)))

(define (report-item page view top offset settled? . overrides)
  (with-overrides (facts-in page view (if (%page-own? page) (view-element page view) (shown-element page view)) top offset settled?)
                  overrides))

;; A page tells a pin only where a row of text lies wholly in its view,
;; so the facts made here hold none unless an override gives one.
(define (with-overrides facts overrides)
  (for-each
    (lambda (o)
      (unless (or (assoc (car o) facts) (equal? (car o) "pin"))
        (assertion-violation 'views-test/page:report-item "not a field of a view's facts" (car o))))
    overrides)
  (append (map (lambda (field) (or (assoc (car field) overrides) field)) facts)
          (filter (lambda (o) (not (assoc (car o) facts))) overrides)))

(define (facts-in page view e top offset settled?)
  (let* ([h (%page-height page)]
         [foot (let ([foot (prop e "foot")]) (if foot (field foot "rows") 0))]
         [total (- (total-rows e) foot)]
         [top-row (row-of-line e top)]
         [end (+ (* 20 (- top 1)) offset h)]
         [bottom-row (row-of-line e (+ (quotient end 20) 1))]
         [bottom (if (>= bottom-row (- total 1)) (vector (- total 1) 1) (vector bottom-row (inexact (/ (mod end 20) 20))))]
         [reach (* (prop e "reach") (/ h 20))]
         [facts `(("type" . "view") ("id" . ,(views:id view)) ("version" . ,(field (prop e "edits") "version"))
                  ("top" . ,(vector top-row (inexact (/ offset 20)))) ("bottom" . ,bottom) ("x" . 0) ("left" . #())
                  ("cells" . #(80 ,(quotient h 20))) ("placed" . ,(field (prop e "place") "n"))
                  ("ask" . (("rows" . ,(vector (max 0 (- top-row (exact (ceiling reach))))
                                               (+ top-row (quotient h 20) (exact (ceiling reach)) 1)))))
                  ("rest" . ,settled?))])
    (if (= foot 0) facts (append facts (list (cons "foot" foot))))))

;; An answer to the question about a step: the page's facts once it
;; laid the step, with line TOP at its top edge, read from the screen
;; that carried the step, and the state "ok" unless an override says.
(define (report-answer page view top . overrides)
  (lambda (kind value)
    (if (equal? kind "settled")
        (with-overrides
          (append (facts-in page view (shown-element page view) top 0 #f) (list (cons "state" "ok")))
          (cons (cons "placed" (field value "n")) overrides))
        'null)))

;; The rows a view no page has asked for is drawn below a place at its
;; top edge, as a fresh view of a long buffer shows them.
(define (first-guess)
  (let* ([b (buffers:make (buffers:free-name "first guess") (views-test/text:lines 10000))] [v (views:make b)]
         [n (fx- (length (line-marks (element-for-no-client v))) 1)])
    (views:drop! v)
    (buffers:kill! b)
    n))
