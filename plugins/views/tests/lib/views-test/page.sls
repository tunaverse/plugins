#!tuna
(import (views) (web) (buffers) (test-user) (views-test text))

(define-record-type %page
  (sealed #t)
  (fields client height (mutable answer) placements steps own?))

(define (open height)
  (letrec ([page (make-%page
                   (test-user:open-client (lambda (name value) ((%page-answer page) name value))
                                          (lambda (client) (answer-steps! page)))
                   height
                   (lambda (name value) 'null)
                   (make-eqv-hashtable)
                   (make-eqv-hashtable)
                   #t)])
    page))

;; A step a screen carries is carried out once, as the page does, and
;; answered with what the answer procedure gives for it, if anything.
(define (answer-steps! page)
  (let ([c (%page-client page)])
    (fold-left
      (lambda (answered? s)
        (let* ([place (read-json (test-user:element-attribute s "place"))] [n (field place "n")])
          (if (and (or (field place "by") (field place "cells")) (not (hashtable-contains? (%page-steps page) n)))
              (begin
                (hashtable-set! (%page-steps page) n #t)
                (let ([event ((%page-answer page) "step" place)])
                  (if (pair? event)
                      (begin (web:post-input! c event) #t)
                      answered?)))
              answered?)))
      #f
      (test-user:elements-with (test-user:screen c) "place"))))

(define (client page) (%page-client page))

;; A page that stands for a client another aid opened, so a test reports
;; through this one: it reads the screen that client was given, and
;; answers no step.
(define (of client height)
  (make-%page client height (lambda (name value) 'null) (make-eqv-hashtable) (make-eqv-hashtable) #f))

(define (set-answer! page answer) (%page-answer-set! page answer))

(define (number element name)
  (let ([v (test-user:element-attribute element name)])
    (and v (string->number v))))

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

;; The frame around a view carries what sizes its text and where it keeps
;; the cursor, as custom properties in its style.
(define (frame-in sxml view)
  (let ([id (number->string (views:id view))])
    (find (lambda (f) (equal? id (test-user:element-attribute (car (test-user:elements f "view")) "data-view")))
          (test-user:elements sxml "view-frame"))))

(define (shown-frame page view)
  (frame-in (test-user:screen (%page-client page)) view))

(define (frame-for-no-client view)
  (frame-in (shown (views:draw view #f)) view))

(define (frame-property frame name)
  (let ([style (test-user:element-attribute frame "style")])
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
  (map (lambda (l)
         (let ([line (number l "data-line")] [at (number l "data-at")])
           (cons line (if at (list (cons "at" at)) (list (cons "line" line))))))
       (filter (lambda (l) (equal? "line" (test-user:element-attribute l "class")))
               (test-user:elements element "line"))))

;; The view's own stand-ins are the first and last children of its
;; content: those of a line cut across lie inside the line.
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
  (let ([row (find (lambda (e) (number e "data-line")) (test-user:elements-with element "data-tuna-row"))])
    (if row (cons (number row "data-line") (number row "data-tuna-row")) (cons 1 0))))

(define (row-of-line element line)
  (let* ([rows (filter (lambda (e) (number e "data-line")) (test-user:elements-with element "data-tuna-row"))]
         [before (filter (lambda (e) (<= (number e "data-line") line)) rows)])
    (if (null? before)
        (let ([first (first-drawn element)]) (+ (cdr first) (- line (car first))))
        (let* ([at (car (last-pair before))] [n (+ (number at "data-tuna-row") (- line (number at "data-line")))]
               [next (find (lambda (e) (> (number e "data-line") line)) rows)])
          (if next (min n (- (number next "data-tuna-row") 1)) n)))))

(define (line-of-row element row)
  (let ([first (first-drawn element)]) (+ (car first) (- row (cdr first)))))

(define (total-rows element)
  (let ([above (spacer element "above")] [below (spacer element "below")])
    (+ (number above "data-tuna-count") (length (test-user:elements-with element "data-tuna-row"))
       (number below "data-tuna-count"))))

(define (line-of-element element id)
  (let ([line (find (lambda (l) (exists (lambda (x) (equal? id (test-user:element-attribute x "id")))
                                        (test-user:elements-with l "id")))
                    (reverse (test-user:elements-with element "data-line")))])
    (and line (number line "data-line"))))

;; A view keeps the cursor in view where its keep names an element under
;; a number the page has not seen. A page lays no place whose number it
;; has seen, nor once it has laid one, a place its own rest made.
(define (placement page view)
  (let* ([e (view-element page view)]
         [place (prop e "place")] [keep (prop e "keep")]
         [n (field place "n")] [k (and keep (field keep "n"))]
         [seen (hashtable-ref (%page-placements page) (views:id view) '(#f . #f))]
         [follow? (and keep (string? (field keep "to")))]
         [at (field place "at")] [to (field place "to")]
         [kind (cond [follow? 'follow] [(not at) 'position] [(equal? at "start") 'top] [(equal? at "end") 'bottom] [else 'center])]
         [new? (if follow? (not (eqv? k (cdr seen))) (not (or (eqv? n (car seen)) (and (car seen) (field place "mine")))))])
    (hashtable-set! (%page-placements page) (views:id view) (cons n k))
    (list (if new? 'new 'same) kind (if (string? to) (line-of-element e to) (line-of-row e (vector-ref to 0))))))

;; The page lays out every line 20 px high: TOP is the line at its top
;; edge and OFFSET the px of it above the edge. A line not drawn lies in
;; a stand-in, which names it by its count, a line per row.
(define (report! page view top offset settled? . overrides)
  (apply post-report! page view top offset settled? overrides)
  (test-user:settle))

(define (post-report! page view top offset settled? . overrides)
  (web:post-input! (%page-client page) (apply report-item page view top offset settled? overrides)))

(define (report-item page view top offset settled? . overrides)
  (with-overrides (facts-in page view (if (%page-own? page) (view-element page view) (shown-element page view)) top offset settled?)
                  overrides))

(define (with-overrides facts overrides)
  (for-each
    (lambda (o)
      (unless (assoc (car o) facts)
        (assertion-violation 'views-test/page:report-item "not a field of a view's facts" (car o))))
    overrides)
  (map (lambda (field) (or (assoc (car field) overrides) field)) facts))

(define (facts-in page view e top offset settled?)
  (let* ([h (%page-height page)]
         [total (total-rows e)]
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
    facts))

;; An answer to a step: the page's facts once it laid the step, with line
;; TOP at its top edge, read from the screen that carried the step, and
;; the share of the step it moved, all of it unless an override says.
(define (report-answer page view top . overrides)
  (lambda (name value)
    (if (equal? name "step")
        (let ([by (or (field value "by") (field value "cells"))])
          (with-overrides
            (append (facts-in page view (shown-element page view) top 0 #f)
                    (list (cons "moved" (if (zero? (vector-ref by 0)) '#(0 1) '#(1 0)))))
            (cons (cons "placed" (field value "n")) overrides)))
        'null)))

;; The rows a view no page has asked for is drawn below a place at its
;; top edge, as a fresh view of a long buffer shows them.
(define (first-guess)
  (let* ([b (buffers:make (buffers:free-name "first guess") (views-test/text:lines 10000))] [v (views:make b)]
         [n (fx- (length (line-marks (element-for-no-client v))) 1)])
    (views:drop! v)
    (buffers:kill! b)
    n))
