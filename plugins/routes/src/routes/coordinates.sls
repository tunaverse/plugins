(library (routes coordinates)
  (export parse-coordinates)
  (import (chezscheme))

  (define (%digit? c) (char<=? #\0 c #\9))

  ;; Numbers, as flonums, and the letters n s e w; #f for any other text.
  (define (%tokens text)
    (let ([n (string-length text)])
      (let loop ([i 0] [out '()])
        (if (= i n)
            (reverse out)
            (let ([c (char-downcase (string-ref text i))])
              (cond
                [(or (%digit? c) (and (memv c '(#\- #\+ #\.)) (< (+ i 1) n) (%digit? (string-ref text (+ i 1)))))
                 (let end ([j (+ i 1)])
                   (if (and (< j n) (or (%digit? (string-ref text j)) (char=? (string-ref text j) #\.)))
                       (end (+ j 1))
                       (let ([v (string->number (substring text i j) 10)])
                         (and v (loop j (cons (inexact v) out))))))]
                [(memv c '(#\n #\s #\e #\w))
                 ;; A letter beside another is a word, not a hemisphere.
                 (and (or (= i 0) (not (char-alphabetic? (string-ref text (- i 1)))))
                      (or (= (+ i 1) n) (not (char-alphabetic? (string-ref text (+ i 1)))))
                      (loop (+ i 1) (cons c out)))]
                [(or (char-whitespace? c) (memv c '(#\, #\; #\: #\° #\' #\" #\′ #\″ #\’ #\”)))
                 (loop (+ i 1) out)]
                [else #f]))))))

  ;; Degrees from one, two or three numbers: degrees, minutes, seconds.
  (define (%degrees numbers)
    (and (<= 1 (length numbers) 3)
         (for-all (lambda (v) (and (>= v 0) (< v 60))) (cdr numbers))
         (let ([sign (if (< (car numbers) 0) -1 1)])
           (* sign (let loop ([numbers numbers] [unit 1] [sum 0])
                     (if (null? numbers)
                         sum
                         (loop (cdr numbers) (* unit 60) (+ sum (/ (abs (car numbers)) unit)))))))))

  (define (%position lat lon)
    (and lat lon (<= -90 lat 90) (<= -180 lon 180) (cons (inexact lon) (inexact lat))))

  (define (parse-coordinates text)
    "Returns the (longitude . latitude) TEXT writes in decimal degrees, degrees and minutes, or degrees, minutes and seconds, latitude first unless the letters say otherwise; #f when it writes none."
    (let ([tokens (%tokens text)])
      (cond
        [(or (not tokens) (null? tokens)) #f]
        [(exists char? tokens)
         (and (= (length (filter char? tokens)) 2)
              (let*-values ([(letters) (filter char? tokens)]
                            [(first first-letter second second-letter)
                             (if (char? (car tokens))
                                 (let ([rest (memv (cadr letters) (cdr tokens))])
                                   (values (list-head (cdr tokens) (- (length (cdr tokens)) (length rest))) (car letters)
                                     (cdr rest) (cadr letters)))
                                 (let ([rest (memv (car letters) tokens)])
                                   (values (list-head tokens (- (length tokens) (length rest))) (car letters)
                                     (let ([after (cdr rest)])
                                       (if (and (pair? after) (char? (car (last-pair after))))
                                           (list-head after (- (length after) 1))
                                           after))
                                     (cadr letters))))])
                (and (pair? first) (pair? second) (for-all number? first) (for-all number? second)
                     (let ([value (lambda (numbers letter)
                                    (let ([v (%degrees numbers)])
                                      (and v (>= v 0) (if (memv letter '(#\s #\w)) (- v) v))))])
                       (cond
                         [(and (memv first-letter '(#\n #\s)) (memv second-letter '(#\e #\w)))
                          (%position (value first first-letter) (value second second-letter))]
                         [(and (memv first-letter '(#\e #\w)) (memv second-letter '(#\n #\s)))
                          (%position (value second second-letter) (value first first-letter))]
                         [else #f])))))]
        [(memv (length tokens) '(2 4 6))
         (let ([half (quotient (length tokens) 2)])
           (%position (%degrees (list-head tokens half)) (%degrees (list-tail tokens half))))]
        [else #f]))))
