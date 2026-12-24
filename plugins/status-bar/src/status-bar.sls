#!tuna
(plugin status-bar)
(import (echo-area) (layout) (views) (ui) (web) (haml) (tables))

(tables:define-table segments
  "Where segments show: each segment's place, from status-bar:left or status-bar:right. Numbers run from left to right on both sides, and where a side's segments do not all fit, those nearest the middle go first: the left side's greatest numbers and the right side's least. A segment's show procedure is given the client.")

(define-record-type (%place %make-place %place?)
  (nongenerative)
  (sealed #t)
  (fields side n))

(define (%place-at who side n)
  (unless (real? n)
    (assertion-violation who "not a real number" n))
  (%make-place side n))

(define (left n) (%place-at 'status-bar:left 'left n))

(define (right n) (%place-at 'status-bar:right 'right n))

;; A segment with nothing to say is left out, since one drawn empty would
;; still take the gap beside it.
(define (%segment-html name client)
  (let ([content (ui:segment-content name client)])
    (and content (not (equal? content "")) (ui:segment-element name "status-bar-segment" content))))

;; Equal numbers keep the order of tables:entries, the order first placed,
;; since list-sort is stable.
(define (%shown side entries client)
  (filter values
    (map (lambda (e) (%segment-html (car e) client))
         (list-sort (lambda (a b) (< (%place-n (cdr a)) (%place-n (cdr b))))
                    (filter (lambda (e) (eq? (%place-side (cdr e)) side)) entries)))))

(define (%side class segments)
  (if (null? segments) '() (haml (:div ([class class]) segments))))

(define (%add-segments draw-echo-area client)
  (let* ([echo-area (draw-echo-area client)] [entries (ui:placed-segments segments %place?)]
         [left (%shown 'left entries client)]
         ;; A row wraps what comes last in it, so the right side, which is
         ;; to keep its outer end, is drawn from there.
         [right (reverse (%shown 'right entries client))])
    (haml (:footer.status-bar ([class (and (pair? left) (pair? right) "status-bar-two-sided")]
                               [data-tuna-at (views:view-mark layout:screen-view)])
            (:div.status-bar-start
              (%side "status-bar-segments" left)
              echo-area)
            (%side "status-bar-segments" right)))))

(tables:set! web:stylesheets 'status-bar "status-bar/status-bar.css")
(advice-add! echo-area:draw %add-segments)
