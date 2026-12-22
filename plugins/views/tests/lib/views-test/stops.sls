#!tuna
(import (tuna) (test) (views) (buffers) (document) (layout) (views-test settled))

;; The page repeats the rule by which Tuna chooses, of the positions that
;; are one place, the one a cursor stands at, so the two are held to each
;; other: how many positions in the lines of text the selected view shows
;; in PAGE give a cursor a place, and those where the page's choice is
;; not Tuna's, each with the two.
(define (compared page)
  (let* ([view (layout:selected-view)] [b (views:buffer view)]
         [chosen (views-test/settled:evaluate page
                   (format (string-append
                             "import('views-rows').then((m) => { const v = document.getElementById('view-~a');"
                             " const rows = m.read([v.querySelector('.view-lines')], 0, (el) => el.localName === 'tuna-scroller');"
                             " return Array.from({ length: ~a }, (_, p) => (rows.line(p) === null ? null : rows.stop(p))); })")
                           (views:id view) (+ (document:length (buffers:document b)) 1)))])
    (let loop ([p (- (vector-length chosen) 1)] [held 0] [differ '()])
      (if (< p 0)
          (list held differ)
          (let ([c (vector-ref chosen p)])
            (if (fixnum? c)
                (loop (- p 1) (+ held 1) (let ([s (buffers:stop b p)]) (if (eqv? c s) differ (cons (list p c s) differ))))
                (loop (- p 1) held differ)))))))

(define (check-stops! page)
  (let ([found (compared page)])
    (check (> (car found) 0))
    (check-equal? '() (cadr found))))
