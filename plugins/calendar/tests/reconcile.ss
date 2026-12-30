#!tuna
(import (tuna) (test) (property) (calendar reconcile) (calendar merge))

(define (%data title place)
  (string->utf8
    (format "BEGIN:VCALENDAR\nVERSION:2.0\nPRODID:-//T//EN\nBEGIN:VEVENT\nUID:u\nDTSTART:20270310T090000Z\nSUMMARY:~a\nLOCATION:~a\nEND:VEVENT\nEND:VCALENDAR\n"
      title place)))

(define (%contains? data part)
  (let ([text (utf8->string data)])
    (let loop ([i 0])
      (and (<= (+ i (string-length part)) (string-length text))
           (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1)))))))

(define (%field data name)
  (let* ([text (utf8->string data)]
         [n (string-length text)])
    (let loop ([i 0])
      (if (string=? (substring text i (min n (+ i (string-length name)))) name)
          (let end ([j (+ i (string-length name))])
            (if (char=? (string-ref text j) #\newline) (substring text (+ i (string-length name)) j) (end (+ j 1))))
          (loop (+ i 1))))))

(define (%with data field value)
  (if (eq? field 'title)
      (%data value (%field data "LOCATION:"))
      (%data (%field data "SUMMARY:") value)))

;; A server holding one event, and this computer's row of it. EDITS are the
;; values typed here that no server has had yet and that nothing gave up.
;; WIRE is a write that got no answer and has not arrived, but still may.
(define-record-type world
  (fields (mutable text) (mutable etag) (mutable row) (mutable edits) (mutable deleted?) (mutable n) (mutable wire)))

;; An event both have, or a new one the server has never seen.
(define (fresh new?)
  (let ([data (%data "start" "hall")])
    (if new?
        (make-world #f 1 (calendar/reconcile:make-sides #f #f data #f #f #f) '() #f 0 #f)
        (make-world data 1 (calendar/reconcile:make-sides "1" data data #f #f #f) '() #f 0 #f))))

(define (etag w) (number->string (world-etag w)))

(define (serve! w text)
  (world-text-set! w text)
  (world-etag-set! w (+ 1 (world-etag w)))
  ;; A value the server has had is delivered.
  (when text
    (world-edits-set! w (remp (lambda (e) (%contains? text (string-append ":" (cdr e) "\n"))) (world-edits w)))))

(define (next! w)
  (world-n-set! w (+ 1 (world-n w)))
  (world-n w))

(define (problem w) (and (world-row w) (calendar/reconcile:sides-problem (world-row w))))

(define (row! w thunk)
  (call-with-values thunk
    (lambda (row . note) (world-row-set! w row))))

(define (pull! w)
  (let ([row (world-row w)])
    (cond
      [(and row (world-text w)) (row! w (lambda () (calendar/reconcile:server-shows row (etag w) (world-text w) #f)))]
      [row (row! w (lambda () (calendar/reconcile:server-gone row)))]
      [(world-text w)
       (world-row-set! w (calendar/reconcile:make-sides (etag w) (world-text w) (world-text w) #f #f #f))])))

;; Whether the server takes a write made of the version ETAG, or of none for
;; #f.
(define (%accepts? w etag)
  (if etag
      (and (world-text w) (equal? etag (number->string (world-etag w))))
      (not (world-text w))))

(define (%shows! w row answered?)
  (row! w (lambda () (calendar/reconcile:server-shows row (etag w) (world-text w) answered?))))

;; What sync does of one row. OUTCOME says what becomes of the write: answered,
;; unheard (done, its answer lost), lost (not there yet, and may still arrive),
;; ignored (answered yes and not done) or unread (answered yes, and what the
;; server has was never read back).
;; BETWEEN runs after a write on its way was asked about, before the next one.
(define (push! w outcome between)
  (when (and (world-row w) (not (problem w)) (calendar/reconcile:sides-sent (world-row w)))
    (pull! w))
  (between)
  (let ([row (world-row w)])
    (when (and row (not (calendar/reconcile:sides-problem row)) (calendar/reconcile:unsent? row) (not (calendar/reconcile:sides-sent row)))
      (cond
        [(not (calendar/reconcile:sides-data row))
         (cond
           [(not (world-text w)) (row! w (lambda () (calendar/reconcile:server-gone row)))]
           [(not (calendar/merge:same? (world-text w) (calendar/reconcile:sides-base row)))
            (%shows! w row #f)]
           [else
            (world-row-set! w (calendar/reconcile:make-sides (calendar/reconcile:sides-etag row) (calendar/reconcile:sides-base row) #f
                                calendar/reconcile:deletion #f #f))
            (case outcome
              [(lost) (world-wire-set! w (cons #f (etag w)))]
              [(ignored) (void)]
              [(unheard unread) (serve! w #f)]
              [else (serve! w #f) (row! w (lambda () (calendar/reconcile:server-gone (world-row w))))])])]
        [else
         (let* ([data (calendar/reconcile:sides-data row)]
                [used (and (calendar/reconcile:sides-base row) (calendar/reconcile:sides-etag row))]
                [applies? (%accepts? w used)])
           (world-row-set! w (calendar/reconcile:make-sides (calendar/reconcile:sides-etag row) (calendar/reconcile:sides-base row) data data #f #f))
           (case outcome
             [(lost) (world-wire-set! w (cons data used))]
             [(unheard) (when applies? (serve! w data))]
             [(unread)
              (when applies?
                (serve! w data)
                (world-row-set! w (calendar/reconcile:answered (world-row w))))]
             [(ignored)
              (if (and applies? used)
                  (%shows! w (world-row w) #t)
                  (begin (when applies? (serve! w data)) (when (world-text w) (%shows! w (world-row w) applies?))))]
             [else
              (when applies? (serve! w data))
              (cond
                [(world-text w) (%shows! w (world-row w) applies?)]
                [(not applies?) (row! w (lambda () (calendar/reconcile:server-gone (world-row w))))])]))]))))

;; A write that had no answer arrives after all.
(define (land! w)
  (let ([wire (world-wire w)])
    (when (and wire (%accepts? w (cdr wire)))
      (world-wire-set! w #f)
      (serve! w (car wire)))))

(define (edit! w field)
  (let ([row (world-row w)])
    (when (and row (calendar/reconcile:sides-data row) (not (eq? 'changed-there (calendar/reconcile:sides-problem row))))
      (let ([value (format "~a-~a" field (next! w))])
        (world-row-set! w (calendar/reconcile:changed-here row (%with (calendar/reconcile:sides-data row) field value)))
        (world-edits-set! w (cons (cons field value) (remp (lambda (e) (eq? field (car e))) (world-edits w))))
        (world-deleted?-set! w #f)))))

(define (delete! w)
  (let ([row (world-row w)])
    (when (and row (calendar/reconcile:sides-data row) (not (memq (calendar/reconcile:sides-problem row) '(conflict changed-there))))
      (world-row-set! w (calendar/reconcile:deleted-here row))
      (world-edits-set! w '())
      (world-deleted?-set! w #t))))

(define (resolve! w keep?)
  (let ([row (world-row w)])
    (define (gave-up!) (world-edits-set! w '()))
    (case (problem w)
      [(conflict)
       (world-row-set! w (if keep? (calendar/reconcile:keep-mine row) (calendar/reconcile:keep-theirs row)))
       (unless keep? (gave-up!))]
      [(refused)
       (world-row-set! w (if keep? (calendar/reconcile:send-again row) (calendar/reconcile:put-back row)))
       (unless keep? (gave-up!))]
      [(gone-there)
       (world-row-set! w (and keep? (calendar/reconcile:keep-version row)))
       (unless keep? (gave-up!))]
      [(changed-there)
       (world-row-set! w (if keep? (calendar/reconcile:delete-anyway row) (calendar/reconcile:keep-servers row)))
       (unless keep? (world-deleted?-set! w #f))])))

(define (step! w op argument)
  (case op
    [(edit) (edit! w (if argument 'title 'place))]
    [(delete) (delete! w)]
    [(server-edit)
     (when (world-text w)
       (serve! w (%with (world-text w) (if argument 'title 'place) (format "server-~a" (next! w)))))]
    [(server-delete) (serve! w #f)]
    [(pull) (pull! w)]
    [(push) (push! w argument void)]
    [(push-crossed) (push! w argument (lambda () (land! w)))]
    [(land) (land! w)]
    [(resolve) (resolve! w argument)]))

(define (%held? w edit)
  (let ([row (world-row w)])
    (and row
         (exists (lambda (data) (and data (%contains? data (string-append ":" (cdr edit) "\n"))))
           (list (calendar/reconcile:sides-data row) (calendar/reconcile:sides-sent row)))
         (or (calendar/reconcile:unsent? row) (calendar/reconcile:sides-problem row))
         #t)))

(define (%drain! w)
  (let loop ([left 12])
    (check (> left 0))
    (pull! w)
    (when (problem w) (resolve! w #t))
    (push! w 'answered void)
    (let ([row (world-row w)])
      (when (and (> left 0) row (or (calendar/reconcile:unsent? row) (calendar/reconcile:sides-problem row)))
        (loop (- left 1))))))

(define op
  (one-of
    (tuple (constant 'edit) boolean)
    (tuple (constant 'delete) boolean)
    (tuple (constant 'server-edit) boolean)
    (tuple (constant 'server-delete) boolean)
    (tuple (constant 'pull) boolean)
    (tuple (constant 'push) (element-of '(answered unheard lost ignored unread)))
    (tuple (constant 'push) (element-of '(answered unheard lost ignored unread)))
    (tuple (constant 'land) boolean)
    ;; The lost write arrives just as the next one is sent.
    (tuple (constant 'push-crossed) (element-of '(answered unheard lost ignored unread)))
    (tuple (constant 'resolve) boolean)))

(test "what was typed here is never lost, whatever the server does and whichever answers are lost"
  (check-property ([new? boolean] [ops (list-of op 1 14)])
    (let ([w (fresh new?)])
      (for-each (lambda (o)
                  (step! w (car o) (cadr o))
                  (check (for-all (lambda (e) (%held? w e)) (world-edits w))))
        ops)
      (%drain! w)
      (check (null? (world-edits w)))
      (let ([row (world-row w)])
        ;; A row left has an event on both sides, and none left has none.
        (if row
            (check (and (world-text w) (calendar/reconcile:sides-data row)
                        (calendar/merge:same? (world-text w) (calendar/reconcile:sides-data row))))
            (check (not (world-text w))))))))

(test "a delete made while a change the server only said it kept was on its way takes no one else's change unasked"
  (let* ([base (%data "one" "here")]
         [sent (%data "one" "there")]
         [deleted (calendar/reconcile:deleted-here
                    (calendar/reconcile:make-sides "1" base sent sent #f #f))])
    (let-values ([(row kind) (calendar/reconcile:server-shows deleted "2" (%data "two" "here") #t)])
      (check-equal? 'changed-there (calendar/reconcile:sides-problem row)))
    (let-values ([(row kind) (calendar/reconcile:server-shows deleted "1" base #t)])
      (check-equal? #f (calendar/reconcile:sides-problem row))
      (check-equal? #f (calendar/reconcile:sides-data row))
      (check (calendar/reconcile:unsent? row)))))

(test "what someone else changed while a server only said it kept a change is not undone by sending again"
  (let* ([base (%data "one" "here")]
         [sent (%data "one" "there")])
    (let-values ([(row kind) (calendar/reconcile:server-shows
                               (calendar/reconcile:make-sides "1" base sent sent #f #f)
                               "2" (%data "two" "here") #t)])
      (check-equal? 'not-kept kind)
      (check-equal? 'refused (calendar/reconcile:sides-problem row))
      (let ([data (calendar/reconcile:sides-data (calendar/reconcile:send-again row))])
        (check-equal? "two" (%field data "SUMMARY:"))
        (check-equal? "there" (%field data "LOCATION:"))))))
