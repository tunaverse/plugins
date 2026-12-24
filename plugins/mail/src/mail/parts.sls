#!tuna
(plugin (mail parts))
(import (files) (mail store) (mail html))

(define (size-text n)
  (unless (and (integer? n) (>= n 0)) (assertion-violation 'mail/parts:size-text "not a number of bytes" n))
  (cond
    [(< n 1000) (format "~a B" n)]
    [(< n 999500) (format "~a kB" (round (/ n 1000)))]
    [else
     (let next ([units '("MB" "GB" "TB")] [tenths (round (/ n 100000))])
       (cond
         [(and (>= tenths 9995) (pair? (cdr units))) (next (cdr units) (round (/ tenths 1000)))]
         [(or (>= tenths 100) (= 0 (mod tenths 10))) (format "~a ~a" (round (/ tenths 10)) (car units))]
         [else (format "~a.~a ~a" (div tenths 10) (mod tenths 10) (car units))]))]))

(define (%prefix-ci? prefix s)
  (let ([n (string-length prefix)]) (and (fx<= n (string-length s)) (string-ci=? prefix (substring s 0 n)))))

(define (of-type? part . types) (exists (lambda (type) (string-ci=? (mail/store:part-type part) type)) types))

(define (text? part)
  (and (of-type? part "text/html" "text/plain")
       (not (mail/store:part-file-name part))
       (not (string-ci=? (or (mail/store:part-disposition part) "") "attachment"))))

(define (alternative? part) (of-type? part "multipart/alternative"))

(define (multipart? part) (%prefix-ci? "multipart/" (mail/store:part-type part)))

(define (enclosed-message? part) (and (of-type? part "message/rfc822") (pair? (mail/store:part-children part))))

(define (image? part) (%prefix-ci? "image/" (mail/store:part-type part)))

(define (holds? part type)
  (or (and (text? part) (of-type? part type))
      (exists (lambda (child) (holds? child type)) (mail/store:part-children part))))

(define (last-holding parts type) (find (lambda (part) (holds? part type)) (reverse parts)))

(define (file-name part)
  (cond
    [(mail/store:part-file-name part) => (lambda (name) (files:safe-file-name (clean-text name) "attachment"))]
    [(of-type? part "text/html") "message.html"]
    [(of-type? part "text/plain") "message.txt"]
    [(of-type? part "text/calendar") "invitation.ics"]
    [(of-type? part "message/rfc822") "message.eml"]
    [(image? part)
     (let* ([type (mail/store:part-type part)] [subtype (substring type 6 (string-length type))]
            [end (memp (lambda (c) (char=? c #\+)) (string->list subtype))])
       (files:safe-file-name (string-append "picture." (substring subtype 0 (fx- (string-length subtype) (length (or end '()))))) "picture"))]
    [else "attachment"]))

(define (%blank? s) (for-all char-whitespace? (string->list s)))

(define (%plain-text part) (if (of-type? part "text/plain") (clean-body (or (mail/store:part-text part) "")) ""))

;; A message's text to write in, and its files. The plain text is taken
;; where the sender gave both, as notmuch.el quotes it, unless it is blank,
;; as some programs leave it. What stands for no text, a message inside the
;; message too, is a file, so nothing is left out. Raises too-much-condition?
;; for HTML past its limits.
(define (text-and-files parts)
  (define (no-picture address) #f)
  (define (joined found)
    (values (apply string-append (map car found)) (apply append (map cdr found))))
  (define (all parts) (map of parts))
  (define (files-of part)
    (cond
      [(text? part) '()]
      [(multipart? part) (apply append (map files-of (mail/store:part-children part)))]
      [else (list part)]))
  ;; Each part is read once, or alternatives inside alternatives would
  ;; double the work at every level.
  (define (of-alternatives parts)
    (let* ([plain (last-holding parts "text/plain")] [html (last-holding parts "text/html")] [plainly (and plain (of plain))]
           [plain? (and plain (or (not html) (eq? plain html) (not (%blank? (car plainly)))))])
      (map (lambda (part)
             (cond
               [(and plain? (eq? part plain)) plainly]
               [(and (not plain?) (eq? part html)) (of part)]
               [else (cons "" (files-of part))]))
           parts)))
  (define (of part)
    (cond
      [(alternative? part)
       (let-values ([(text files) (joined (of-alternatives (mail/store:part-children part)))]) (cons text files))]
      [(multipart? part) (let-values ([(text files) (joined (all (mail/store:part-children part)))]) (cons text files))]
      [(not (text? part)) (list "" part)]
      [(of-type? part "text/plain") (list (%ended (%plain-text part)))]
      [else (list (%ended (blocks->text (html->blocks (or (mail/store:part-text part) "") no-picture link-address))))]))
  (unless (and (list? parts) (for-all mail/store:part? parts)) (assertion-violation 'mail/parts:text-and-files "not a list of parts" parts))
  (joined (all parts)))

(define (%ended text)
  (let ([n (string-length text)])
    (if (or (fx= n 0) (char=? (string-ref text (fx- n 1)) #\newline)) text (string-append text "\n"))))
