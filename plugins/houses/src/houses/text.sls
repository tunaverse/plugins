#!tuna
(plugin (houses text))
(import (houses fields) (houses store) (houses zillow))

(define (%grouped n)
  (let loop ([digits (number->string n)])
    (let ([length (string-length digits)])
      (if (<= length 3)
          digits
          (string-append (loop (substring digits 0 (- length 3))) "," (substring digits (- length 3) length))))))

;; The decimals are exact, so a price is never shown as another one.
(define (%decimal dollars unit)
  (let* ([whole (div dollars unit)]
         [rest (mod dollars unit)]
         [digits (let loop ([rest rest] [unit (div unit 10)] [out '()])
                   (if (= rest 0)
                       (list->string (reverse out))
                       (loop (mod rest unit) (div unit 10)
                         (cons (string-ref (number->string (div rest unit)) 0) out))))])
    (if (string=? digits "")
        (number->string whole)
        (string-append (number->string whole) "." digits))))

(define (money dollars)
  "Returns DOLLARS as text: $379k, $149.9k, $1.25M, or in full as $174,999."
  (let ([n (exact (round dollars))])
    (cond
      [(and (>= n 1000000) (= 0 (mod n 1000))) (string-append "$" (%decimal n 1000000) "M")]
      [(and (>= n 10000) (= 0 (mod n 100))) (string-append "$" (%decimal n 1000) "k")]
      [else (string-append "$" (%grouped n))])))

(define (%number n)
  (if (integer? n)
      (number->string (exact n))
      (number->string n)))

(define (%words text)
  (let loop ([chars (string->list text)] [before #f] [out '()])
    (cond
      [(null? chars) (list->string (reverse out))]
      [(and before (char-lower-case? before) (char-upper-case? (car chars)))
       (loop (cdr chars) (car chars) (cons* (char-downcase (car chars)) #\space out))]
      [else (loop (cdr chars) (car chars) (cons (car chars) out))])))

(define (status-words status)
  "Returns a home's status, as Zillow or the store wrote it, as words."
  (cond
    [(string=? status "not listed") "not in the search"]
    [else (%words status)]))

(define (%learned home name)
  (cond [(assq name (houses/store:home-learned home)) => cdr] [else #f]))

;; A home found only past the last range asked has only the least it can be,
;; and one in a wide range about how long.
(define (%days home days)
  (let ([within (%learned home 'listed-within)])
    (cond
      [(not within) (string-append (number->string days) "+")]
      [(> within 2) (string-append "~" (number->string days))]
      [else (number->string days)])))

(define (%minutes minutes)
  (let ([longest (car (reverse houses/zillow:commute-minutes))])
    (if (> minutes longest)
        (format ">~a" longest)
        (format "≤~a" minutes))))

(define (value field home)
  "Returns FIELD's value for HOME as text: ? when not known, - for none."
  (let ([v ((houses/fields:field-value field) home)])
    (cond
      [(eq? v 'unknown) "?"]
      [(eq? v 'none) "-"]
      [(eq? (houses/fields:field-name field) 'days) (%days home v)]
      [(eq? (houses/fields:field-name field) 'drive) (%minutes v)]
      [(eq? (houses/fields:field-kind field) 'percent) (format "~a~a%" (if (> v 0) "+" "") v)]
      [(eq? (houses/fields:field-name field) 'status) (status-words v)]
      [(eq? (houses/fields:field-name field) 'type) (%words v)]
      [(symbol? v) (symbol->string v)]
      [(string? v) v]
      [(eq? (houses/fields:field-kind field) 'money) (money v)]
      [(and (eq? (houses/fields:field-kind field) 'number) (exact? v) (integer? v) (>= v 1000)) (%grouped v)]
      [else (%number v)])))

(define (one-line text)
  "Returns TEXT with each line break and other control character as a space."
  (list->string (map (lambda (c) (if (or (char<? c #\space) (char=? c #\delete)) #\space c)) (string->list text))))

(define %months '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define (%two n) (if (< n 10) (string-append "0" (number->string n)) (number->string n)))

(define (moment seconds)
  "Returns the local time SECONDS after 1970 as text, such as 29 Dec 14:02."
  (let ([date (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~a ~a ~a:~a" (date-day date) (vector-ref %months (- (date-month date) 1)) (%two (date-hour date))
      (%two (date-minute date)))))

(define (trend home)
  "Returns down or up as HOME's price is below or above what it was at the user's last decision or first seen, else #f."
  (let ([price (houses/store:home-price home)] [was (houses/store:home-was-price home)])
    (and price was (cond [(< price was) 'down] [(> price was) 'up] [else #f]))))
