#!tuna
(plugin title-bar)
(import (native) (layout) (layout-split) (views) (ui) (web) (haml) (buffers) (document) (files) (projects) (options) (tables))

(options:define-option show? 'auto (lambda (v) (or (eq? v 'auto) (procedure? v)))
  "Whether a client's page has the title bar: auto, where an app's window buttons lie over the page, or a procedure of a client.")

(tables:define-table segments
  "Where segments show: each segment's place, from title-bar:left, title-bar:center or title-bar:right.")

(define-record-type (%place %make-place %place?)
  (nongenerative)
  (sealed #t)
  (fields group n))

(define (%place-in who group n)
  (unless (real? n)
    (assertion-violation who "not a real number" n))
  (%make-place group n))

(define (left n) (%place-in 'title-bar:left 'left n))

(define (center n) (%place-in 'title-bar:center 'center n))

(define (right n) (%place-in 'title-bar:right 'right n))

;; Weak, so a client web has removed leaves no entry behind.
(define %failing (make-weak-eq-hashtable))

(define (%shown? client buttons)
  (let ([show (show?)])
    (if (eq? show 'auto)
        buttons
        (guard (c [(not (or (cancelled? c) (warning-only? c)))
                   (unless (eq-hashtable-ref %failing client #f)
                     (eq-hashtable-set! %failing client #t)
                     (report c))
                   buttons])
          (let ([shown (show client)])
            (eq-hashtable-delete! %failing client)
            shown)))))

(define (%group class entries view)
  (haml (:div ([class class] [data-tuna-at (views:position-mark (document:node-start (layout:view-node view)))])
          (map (lambda (e) (ui:segment-element (car e) "title-bar-segment" (ui:segment-content (car e) view))) entries))))

(define (%groups view)
  (let ([entries (ui:placed-segments segments %place?)])
    ;; Equal numbers keep the order of tables:entries, the order first
    ;; placed, since list-sort is stable.
    (define (placed group)
      (list-sort (lambda (a b) (< (%place-n (cdr a)) (%place-n (cdr b))))
                 (filter (lambda (e) (eq? (%place-group (cdr e)) group)) entries)))
    (list (%group "title-bar-left" (placed 'left) view)
          (%group "title-bar-center" (placed 'center) view)
          (%group "title-bar-right" (placed 'right) view))))

(define (%draw client)
  (let ([buttons (native:buttons client)])
    (and (%shown? client buttons)
         (let* ([region (layout-split:user-region)] [view (and region (layout:part-view region))]
                [groups (if view (%groups view) '())])
           (haml (:header.title-bar ([data-tuna-at (views:view-mark layout:screen-view)]
                                     [style (and buttons
                                                 (format "--title-bar-left: ~apx; --title-bar-right: ~apx; --title-bar-height: ~apx"
                                                   (native:buttons-left buttons) (native:buttons-right buttons)
                                                   (native:buttons-height buttons)))])
                   groups))))))

(define (%show-project view)
  (let* ([b (views:buffer view)] [project (and b (projects:found (files:directory b)))])
    (and project (projects:name project))))

(define (%show-buffer-name view)
  (let ([b (views:buffer view)])
    (and b (buffers:name b))))

(ui:define-segment project (show %show-project))
(ui:define-segment buffer-name (show %show-buffer-name))

(tables:set! segments project (center 10))
(tables:set! segments buffer-name (center 20))
(tables:set! web:scripts 'title-bar "title-bar/title-bar.js")
(tables:set! web:stylesheets 'title-bar "title-bar/title-bar.css")
(tables:set! layout:above-screen 'title-bar %draw)
