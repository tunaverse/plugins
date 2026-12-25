#!tuna
(plugin header-line)
(import (views) (layout) (ui) (web) (haml) (options) (tables))

(tables:define-table segments
  "Where segments show: each segment's place, from header-line:moving or header-line:staying.")

(define-record-type %place
  (sealed #t)
  (fields order line height stays?))

;; Segments share a line whose numbers are equal, and NaN equals nothing.
(define (%number? v) (and (real? v) (not (nan? v))))

(define (%make who order line height stays?)
  (unless (%number? order)
    (assertion-violation who "not a real number" order))
  (unless (%number? line)
    (assertion-violation who "not a real number" line))
  (unless (and (real? height) (finite? height) (> height 0))
    (assertion-violation who "not a positive real number" height))
  (make-%place order line height stays?))

(define moving
  (case-lambda
    [(order) (moving order 0 1)]
    [(order line) (moving order line 1)]
    [(order line height) (%make 'header-line:moving order line height #f)]))

(define staying
  (case-lambda
    [(order) (staying order 0 1)]
    [(order line) (staying order line 1)]
    [(order line height) (%make 'header-line:staying order line height #t)]))

(define (%segment-html name view)
  (let ([content (ui:segment-content name view)])
    (and content (ui:segment-element name "header-line-segment" content))))

;; Equal numbers keep the order of tables:entries, the order first placed,
;; since list-sort is stable.
(define (%placed-segments)
  (define (by field) (lambda (a b) (< (field (cdr a)) (field (cdr b)))))
  (list-sort (by %place-line) (list-sort (by %place-order) (ui:placed-segments segments %place?))))

(define (%lines view)
  (let loop ([shown (filter cdr (map (lambda (e) (cons (cdr e) (%segment-html (car e) view))) (%placed-segments)))])
    (if (null? shown)
        '()
        (let-values ([(line below) (partition (lambda (s) (= (%place-line (car s)) (%place-line (caar shown)))) shown)])
          (cons line (loop below))))))

(define (%number-text x)
  (if (integer? x)
      (number->string (exact x))
      (number->string (/ (round (* (inexact x) 10000.0)) 10000.0))))

;; A line's text starts where the view's does, so it carries the view's
;; gutter width and text scale, which views writes on the view's own
;; element, out of the line's reach.
(define (%line-html segments gutter scale)
  (let-values ([(staying moving) (partition (lambda (s) (%place-stays? (car s))) segments)]
               [(height) (fold-left (lambda (h s) (max h (%place-height (car s)))) 0 segments)])
    (haml (:div.header-line ([data-text-scale (and scale #t)]
                             [style (string-append "--header-line-gutter: " (%number-text gutter) "ch"
                                                   (if scale (string-append "; --header-line-text-scale: " (%number-text scale)) "")
                                                   (if (= height 1) "" (string-append "; --header-line-height: " (%number-text height))))])
            (when (pair? moving) (:div.header-line-content (map cdr moving)))
            (when (pair? staying) (:div.header-line-staying (map cdr staying)))))))

;; Rows that a narrow view draws on two lines have no columns to name.
(options:define-option least-columns 0 (lambda (v) (and (fixnum? v) (fx>= v 0)))
  "The columns of text a view must have room for to have a header line, read in the view.")

(define (%room? view client)
  (let ([least (views:with-view view (least-columns))])
    (or (fx= least 0) (not client)
        (let-values ([(columns rows) (views:body-size view client)]) (or (not columns) (fx>= columns least))))))

;; The view is drawn first, so its gutter for the client is this screen's.
(define (%add-header-lines draw-view-atom node view client)
  (let ([content (draw-view-atom node view client)])
    (if (and (layout:view-node view) (not (layout:locked? node)) (views:buffer view))
        (let ([lines (if (%room? view client) (%lines view) '())])
          (if (null? lines)
              content
              (let-values ([(steps step) (views:with-view view (values (views:text-scale) (views:text-scale-step)))]
                           [(gutter) (if client (views:gutter-size view client) 0)])
                (append (map (lambda (segments) (%line-html segments gutter (and (not (fx= steps 0)) (expt step steps)))) lines)
                        (list content)))))
        content)))

(tables:set! web:stylesheets 'header-line "header-line/header-line.css")
(advice-add! layout:draw-view-atom %add-header-lines)
