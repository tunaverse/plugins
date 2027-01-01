#!tuna
(plugin (health data))
(import (health store) (health measures) (health series) (on-thread))

;; All there is, read once and held until a delivery changes it: a page is
;; drawn again at each key, and the whole history takes a while to read.

(define-record-type (%entry %make-entry entry?)
  (sealed #t)
  (fields (immutable name entry-name) (immutable measure entry-measure) (immutable points entry-points)))

(define-record-type (%book %make-book book?)
  (sealed #t)
  (fields (immutable entries book-entries) (immutable phones book-phones) (immutable imperial book-imperial?)))

(define %kept #f)
;; Forgetting while a read is under way must not let that read be kept.
(define %forgotten 0)

(define (%entries types nights imperial?)
  (let loop ([types types] [out '()])
    (if (null? types)
        (list-sort (lambda (a b)
                     (let ([ra (measure-rank (entry-name a))] [rb (measure-rank (entry-name b))])
                       (or (< ra rb) (and (= ra rb) (string<? (entry-name a) (entry-name b))))))
          out)
        (let* ([type (car types)] [name (car type)] [days (caddr type)]
               [numbers? (exists (lambda (d) (or (vector-ref d 5) (vector-ref d 7))) days)]
               [measure (measure-of name (cadr type) numbers? imperial?)]
               [points (if (string=? name "sleep") (points-of-nights nights) (points-of-days measure days))])
          (loop (cdr types)
            (if (null? points) out (cons (%make-entry name measure points) out)))))))

(define (read! imperial?)
  "Returns what there is, in the imperial system where IMPERIAL?, reading it unless it was read since the last change. Pauses."
  (if (and %kept (eq? (book-imperial? %kept) (and imperial? #t)))
      %kept
      (let* ([forgotten %forgotten]
             [types (health/store:days)]
             [sleep (find (lambda (t) (string=? (car t) "sleep")) types)]
             [nights (if sleep
                         (let ([days (caddr sleep)])
                           (health/store:records "sleep" (vector-ref (car days) 0) (vector-ref (car (last-pair days)) 0)))
                         '())]
             [phones (health/store:phones)]
             [entries (on-thread:call (lambda () (%entries types nights imperial?)))]
             [book (%make-book entries phones (and imperial? #t))])
        (when (= forgotten %forgotten) (set! %kept book))
        book)))

(define (forget!)
  "Has the next read ask the store again."
  (set! %forgotten (+ %forgotten 1))
  (set! %kept #f))

(define (entry book name)
  (find (lambda (e) (string=? (entry-name e) name)) (book-entries book)))
