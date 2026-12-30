#!tuna
(plugin (calendar words))
(import (only (datetime) plain-date? make-plain-date plain-date-year plain-date-month plain-date-day plain-date-weekday
              plain-date-add plain-date<? days-in-month span))

(define-record-type (%line %make-line line?)
  (sealed #t)
  ;; unread is an "every ..." that names no repeat, which stays in the title.
  (fields (immutable title line-title) (immutable first line-first) (immutable last line-last)
          (immutable start line-start) (immutable end line-end) (immutable place line-place)
          (immutable calendar line-calendar) (immutable repeat line-repeat) (immutable unread line-unread)))

;; Days are pairs of a week of the month, 0 for every week, and a weekday, 1
;; for Monday.
(define-record-type (repeat make-repeat repeat?)
  (sealed #t)
  (fields (immutable frequency repeat-frequency) (immutable interval repeat-interval) (immutable days repeat-days)
          (immutable month-days repeat-month-days) (immutable until repeat-until) (immutable count repeat-count)))

;; START is #f for whole days; END is in minutes from the start of FIRST, or
;; #f where only a start was written.
(define-record-type (%when %make-when when?)
  (sealed #t)
  (fields (immutable first when-first) (immutable last when-last) (immutable start when-start) (immutable end when-end)))

(define %weekdays
  '(("monday" . 1) ("mon" . 1) ("tuesday" . 2) ("tue" . 2) ("tues" . 2) ("wednesday" . 3) ("wed" . 3)
    ("thursday" . 4) ("thu" . 4) ("thur" . 4) ("thurs" . 4) ("friday" . 5) ("fri" . 5) ("saturday" . 6) ("sat" . 6)
    ("sunday" . 7) ("sun" . 7)))

(define %months
  '(("january" . 1) ("jan" . 1) ("february" . 2) ("feb" . 2) ("march" . 3) ("mar" . 3) ("april" . 4) ("apr" . 4)
    ("may" . 5) ("june" . 6) ("jun" . 6) ("july" . 7) ("jul" . 7) ("august" . 8) ("aug" . 8)
    ("september" . 9) ("sep" . 9) ("sept" . 9) ("october" . 10) ("oct" . 10) ("november" . 11) ("nov" . 11)
    ("december" . 12) ("dec" . 12)))

(define (split text)
  "Returns the words of TEXT, those whitespace parts."
  (let loop ([chars (string->list text)] [word '()] [words '()])
    (let ([ended (if (null? word) words (cons (list->string (reverse word)) words))])
      (cond
        [(null? chars) (reverse ended)]
        [(char-whitespace? (car chars)) (loop (cdr chars) '() ended)]
        [else (loop (cdr chars) (cons (car chars) word) words)]))))

(define (%plain word)
  (let loop ([n (string-length word)])
    (if (and (> n 1) (memv (string-ref word (- n 1)) '(#\, #\. #\;)))
        (loop (- n 1))
        (string-downcase (substring word 0 n)))))

(define (%number text least most)
  (and (> (string-length text) 0) (<= (string-length text) 4)
       (for-all char-numeric? (string->list text))
       (let ([n (string->number text)]) (and (<= least n most) n))))

(define (%split text chars)
  (let loop ([i 0])
    (cond
      [(= i (string-length text)) #f]
      [(memv (string-ref text i) chars) (cons (substring text 0 i) (substring text (+ i 1) (string-length text)))]
      [else (loop (+ i 1))])))

(define (%valid-date year month day)
  (guard (c [(assertion-violation? c) #f]) (make-plain-date year month day)))

;; A day and month with no year is the next one from today.
(define (%next-date today month day)
  (let loop ([year (plain-date-year today)])
    (and (< year (+ 9 (plain-date-year today)))
         (let ([date (%valid-date year month day)])
           (if (and date (not (plain-date<? date today))) date (loop (+ year 1)))))))

(define (%iso text)
  (and (= (string-length text) 10) (char=? (string-ref text 4) #\-) (char=? (string-ref text 7) #\-)
       (let ([y (%number (substring text 0 4) 1 9998)] [m (%number (substring text 5 7) 1 12)]
             [d (%number (substring text 8 10) 1 31)])
         (and y m d (%valid-date y m d)))))

(define (%days n) (span [days n]))

(define (%offset today n unit)
  (plain-date-add today
    (case unit
      [(#\d) (span [days n])]
      [(#\w) (span [weeks n])]
      [(#\m) (span [months n])]
      [else (span [years n])])))

(define (%weekday today day after-today?)
  (let ([ahead (mod (- day (plain-date-weekday today)) 7)])
    (plain-date-add today (%days (if (and after-today? (= ahead 0)) 7 ahead)))))

(define (%date-at words i today)
  "Returns how many words from the word I name a date, its first and last days, and whether it is today's weekday, which a time already past puts a week on; four #f for none."
  (define n (vector-length words))
  (define (word k) (if (< (+ i k) n) (vector-ref words (+ i k)) ""))
  (define (found count first last weekday?) (values count first last weekday?))
  (define (none) (values #f #f #f #f))
  (define (month-at k) (cond [(assoc (word k) %months) => cdr] [else #f]))
  (define (dated count month first-day last-day)
    (let* ([year (%number (word count) 1900 9998)]
           [first (if year (%valid-date year month first-day) (%next-date today month first-day))]
           [last (and first (%valid-date (plain-date-year first) month last-day))])
      (if (and first last (<= first-day last-day))
          (found (if year (+ count 1) count) first last #f)
          (none))))
  (define (days text)
    (cond
      [(%split text '(#\- #\–))
       => (lambda (parts)
            (let ([a (%number (car parts) 1 31)] [b (%number (cdr parts) 1 31)])
              (and a b (cons a b))))]
      [else (let ([d (%number text 1 31)]) (and d (cons d d)))]))
  (define (one-day date) (found 1 date date #f))
  (let ([w (word 0)])
    (cond
      [(string=? w "today") (one-day today)]
      [(string=? w "tomorrow") (one-day (plain-date-add today (%days 1)))]
      [(assoc w %weekdays)
       => (lambda (d) (let ([date (%weekday today (cdr d) #f)]) (found 1 date date (= (plain-date-weekday today) (cdr d)))))]
      [(string=? w "next")
       (let ([after (word 1)])
         (cond
           [(assoc after %weekdays)
            => (lambda (d) (let ([date (%weekday today (cdr d) #t)]) (found 2 date date #f)))]
           [(assoc after '(("week" . #\w) ("month" . #\m) ("year" . #\y)))
            => (lambda (u) (let ([date (%offset today 1 (cdr u))]) (found 2 date date #f)))]
           [else (none)]))]
      [(and (> (string-length w) 2) (char=? (string-ref w 0) #\+) (memv (string-ref w (- (string-length w) 1)) '(#\d #\w #\m #\y))
            (%number (substring w 1 (- (string-length w) 1)) 0 999))
       => (lambda (k) (one-day (%offset today k (string-ref w (- (string-length w) 1)))))]
      [(%iso w) => one-day]
      [(and (month-at 1) (days w)) => (lambda (d) (dated 2 (month-at 1) (car d) (cdr d)))]
      [(and (month-at 0) (days (word 1))) => (lambda (d) (dated 2 (month-at 0) (car d) (cdr d)))]
      [else (none)])))

(define (%connector? word) (and (member word '("-" "–" "to")) #t))

(define (%month? word) (and (assoc word %months) #t))

(define (%range-at words i today)
  "As %date-at, but of two dates joined by a dash or to, the second on or after the first. A count with no dates says that the two halves cannot both be read, and takes neither."
  (define n (vector-length words))
  (define (word k) (if (< k n) (vector-ref words k) ""))
  (let-values ([(count first last weekday?) (%date-at words i today)])
    (define (one) (values count first last weekday?))
    (define (neither count) (values count #f #f #f))
    (if (not (and count (%connector? (word (+ i count)))))
        (one)
        (let ([j (+ i count 1)]
              [monthly? (exists (lambda (k) (%month? (word (+ i k)))) (iota count))])
          (let-values ([(count2 first2 last2 weekday2?) (%date-at words j first)])
            (cond
              [count2
               (if (plain-date<? first2 first)
                   (neither (+ count 1 count2))
                   (values (+ count 1 count2) first last2 weekday?))]
              ;; A day alone takes the month before it, as in 12 jan - 14.
              [(and monthly? (%number (word j) 1 9999))
               => (lambda (day)
                    (let ([end (%valid-date (plain-date-year first) (plain-date-month first) day)])
                      (cond
                        [(%month? (word (+ j 1))) (neither (+ count 3))]
                        [(and end (not (plain-date<? end first))) (values (+ count 2) first end weekday?)]
                        [else (neither (+ count 2))])))]
              [(and (%month? (word j)) (%number (word (+ j 1)) 1 9999)) (neither (+ count 3))]
              [else (one)]))))))

(define (read-date text today)
  "Returns the plain date that TEXT names, TODAY being today, or #f."
  (unless (and (string? text) (plain-date? today))
    (assertion-violation 'calendar/words:read-date "not a string and a plain date" text today))
  (let ([words (list->vector (map %plain (split text)))])
    (and (> (vector-length words) 0)
         (let-values ([(count first last weekday?) (%dated-range-at words 0 today)])
           (and (eqv? count (vector-length words)) first)))))

(define (%dated-range-at words i today)
  "As %range-at, but a weekday written before a date, as tue 9 feb, leaves the day to the date."
  (define (word k) (if (< k (vector-length words)) (vector-ref words k) ""))
  (define (none) (values #f #f #f #f))
  (let-values ([(count first last weekday?)
                ;; "fri next week" names the Friday, not the day a week from today.
                (if (and (%weekday-of (word i)) (not (%weekday-of (word (+ i 1)))) (not (member (word (+ i 1)) '("today" "tomorrow" "next"))))
                    (%date-at words (+ i 1) today)
                    (none))])
    (if count
        (let-values ([(count first last weekday?) (%range-at words (+ i 1) today)])
          (values (and count (+ count 1)) first last weekday?))
        (%range-at words i today))))

(define-record-type (%token %make-token %token?)
  (sealed #t)
  (fields text plain from to))

(define (%dash? c) (and (memv c '(#\- #\–)) #t))

(define (%month-or-weekday? text)
  (let ([word (%plain text)]) (and (or (assoc word %months) (assoc word %weekdays)) #t)))

(define (%date-part? text) (or (%month-or-weekday? text) (and (%number (%plain text) 1 31) #t)))

;; A dash that joins the halves of a range may be typed against either.
(define (%parted text)
  (let ([n (string-length text)] [parts (%split text '(#\- #\–))])
    (cond
      [(and (> n 1) (%dash? (string-ref text 0)) (char-numeric? (string-ref text 1)))
       (list "-" (substring text 1 n))]
      [(and (> n 1) (%dash? (string-ref text (- n 1))) (char-numeric? (string-ref text (- n 2))))
       (list (substring text 0 (- n 1)) "-")]
      [(and parts (%date-part? (car parts)) (%date-part? (cdr parts))
            (or (%month-or-weekday? (car parts)) (%month-or-weekday? (cdr parts))))
       (list (car parts) "-" (cdr parts))]
      [else (list text)])))

;; "3 pm" is one time.
(define (%halves-joined tokens)
  (let loop ([rest tokens] [out '()])
    (cond
      [(null? rest) (reverse out)]
      [(and (pair? (cdr rest)) (member (%token-plain (cadr rest)) '("am" "pm"))
            (let ([word (%token-plain (car rest))])
              (and (> (string-length word) 0) (char-numeric? (string-ref word (- (string-length word) 1))))))
       (let ([a (car rest)] [b (cadr rest)])
         (loop (cddr rest)
           (cons (%make-token (string-append (%token-text a) (%token-text b))
                   (string-append (%token-plain a) (%token-plain b)) (%token-from a) (%token-to b))
             out)))]
      [else (loop (cdr rest) (cons (car rest) out))])))

(define (%number-like? token)
  (let ([word (%token-plain token)])
    (and (> (string-length word) 0) (char-numeric? (string-ref word 0)) (not (%iso word)))))

;; Two numbers joined across spaces, as 12 - 1pm, are read as the one word
;; 12-1pm, so that neither is read without the other. Between two months they
;; are the days of two dates.
(define (%tokens originals)
  (let loop ([rest (%halves-joined
                     (apply append
                       (map (lambda (original i)
                              (map (lambda (part) (%make-token part (%plain part) i i)) (%parted original)))
                         originals (iota (length originals)))))]
             [before ""]
             [out '()])
    (cond
      [(null? rest) (list->vector (reverse out))]
      [(and (pair? (cdr rest)) (pair? (cddr rest))
            (%connector? (%token-plain (cadr rest)))
            (%number-like? (car rest)) (%number-like? (caddr rest))
            (not (and (%month? before) (pair? (cdddr rest)) (%month? (%token-plain (cadddr rest))))))
       (let ([a (car rest)] [b (caddr rest)])
         (loop (cdddr rest) (%token-plain b)
           (cons (%make-token (string-append (%token-text a) "-" (%token-text b))
                   (string-append (%token-plain a) "-" (%token-plain b)) (%token-from a) (%token-to b))
             out)))]
      [else (loop (cdr rest) (%token-plain (car rest)) (cons (car rest) out))])))

(define-record-type (%written %make-written %written?)
  (sealed #t)
  ;; lone? for a number with neither minutes nor am or pm, zero? for a leading
  ;; zero.
  (fields hour minute half lone? zero?))

(define (%clock text)
  (let* ([n (string-length text)]
         [half (and (> n 2) (assoc (substring text (- n 2) n) '(("am" . am) ("pm" . pm))))]
         [text (if half (substring text 0 (- n 2)) text)]
         [parts (%split text '(#\:))]
         [hour-text (if parts (car parts) text)]
         [hour (and (<= (string-length hour-text) 2) (%number hour-text 0 23))]
         [minute (if parts (and (= 2 (string-length (cdr parts))) (%number (cdr parts) 0 59)) 0)])
    (and hour minute (or (not half) (<= 1 hour 12))
         (%make-written hour minute (and half (cdr half)) (and (not half) (not parts))
           (and (= 2 (string-length hour-text)) (char=? #\0 (string-ref hour-text 0)))))))

(define (%half-minute hour minute half)
  (+ (* 60 (+ (mod hour 12) (if (eq? half 'pm) 12 0))) minute))

(define (%minute time clock)
  (let ([hour (%written-hour time)] [minute (%written-minute time)] [half (%written-half time)])
    (cond
      [half (%half-minute hour minute half)]
      ;; With the 12-hour clock 3 is in the afternoon; 03 is written as the
      ;; 24-hour clock writes it.
      [(and (eqv? clock 12) (<= 1 hour 7) (not (%written-zero? time))) (+ (* 60 (+ hour 12)) minute)]
      [else (+ (* 60 hour) minute)])))

(define (%time-in w bare? clock)
  "Returns the time or span of times the word W writes, a pair of its start and end in minutes, the end #f for a time alone, or #f. A lone number is a time only where BARE? allows it."
  (define (alone t) (and t (or bare? (not (%written-lone? t))) t))
  (define said (%clockworded w))
  (define halved? (let ([n (string-length w)]) (and (> n 2) (member (substring w (- n 2) n) '("am" "pm")) #t)))
  (cond
    ;; A word or a dotted number is a time only where a lone number is one:
    ;; High Noon and Python 3.12 are titles.
    [(not (or bare? halved? (string=? said w))) #f]
    [(%split said '(#\- #\–))
     => (lambda (parts)
          (let ([a (%clock (car parts))] [b (%clock (cdr parts))])
            (and a b (or bare? (not (%written-lone? b)))
                 (let* ([end (%minute b clock)]
                        ;; 9-10:15am is in the morning and 11-1pm runs from it.
                        [half (and (not (%written-half a)) (<= 1 (%written-hour a) 12) (%written-lone? a) (%written-half b))]
                        [with (lambda (half) (%half-minute (%written-hour a) (%written-minute a) half))]
                        [start (cond
                                 [(not half) (%minute a clock)]
                                 [(<= (with half) end) (with half)]
                                 [else (with (if (eq? half 'am) 'pm 'am))])])
                   (cons start
                     (cond
                       [(> end start) end]
                       ;; 12:30-1:30 is an hour at lunch, not a night.
                       [(and (< end start) (not (%written-half a)) (not (%written-half b))
                             (< (%written-hour b) 12) (> (+ end 720) start))
                        (+ end 720)]
                       [else (+ end 1440)]))))))]
    [else (let ([t (alone (%clock said))]) (and t (cons (%minute t clock) #f)))]))

(define (%half-hours text)
  "Returns the minutes of the hours TEXT writes with a decimal, as 1.5, or #f."
  (let* ([parts (%split text '(#\.))]
         [hours (and parts (%number (car parts) 0 99))]
         [tenths (and parts (= 1 (string-length (cdr parts))) (%number (cdr parts) 0 9))])
    (and hours tenths (+ (* 60 hours) (* 6 tenths)))))

(define (%duration-at words i)
  "Returns the minutes the length written from the word I takes and how many words write it, or two #f."
  (define n (vector-length words))
  (define (word k) (if (< (+ i k) n) (vector-ref words (+ i k)) ""))
  (define (minutes text)
    (let loop ([chars (string->list text)] [digits '()] [total 0] [unit #f])
      (define (value) (and (pair? digits) (%number (list->string (reverse digits)) 0 9999)))
      (cond
        [(null? chars)
         (cond
           [(null? digits) (and unit (> total 0) total)]
           ;; 1h30 is an hour and a half.
           [(eqv? unit 60) (let ([v (value)]) (and v (+ total v)))]
           [else #f])]
        [(char-numeric? (car chars)) (loop (cdr chars) (cons (car chars) digits) total unit)]
        [else
         (let-values ([(size rest)
                       (let ([tail (list->string chars)])
                         (cond
                           [(member tail '("h" "hr" "hrs" "hour" "hours")) (values 60 '())]
                           [(member tail '("m" "min" "mins" "minute" "minutes")) (values 1 '())]
                           [(char=? (car chars) #\h) (values 60 (cdr chars))]
                           [else (values #f '())]))])
           (let ([v (value)])
             (and v size (loop rest '() (+ total (* v size)) size))))])))
  (let* ([first (word 0)] [n (string-length first)])
    (cond
      [(minutes first) => (lambda (m) (values m 1))]
      [(and (> n 1) (char=? #\h (string-ref first (- n 1))) (%half-hours (substring first 0 (- n 1))))
       => (lambda (m) (values m 1))]
      [(and (member (word 1) '("h" "hr" "hrs" "hour" "hours")) (%half-hours first)) => (lambda (m) (values m 2))]
      [(and (member first '("an" "one")) (string=? (word 1) "hour")) (values 60 2)]
      [(and (string=? first "half") (string=? (word 1) "an") (string=? (word 2) "hour")) (values 30 3)]
      [(and (%number first 1 999) (member (word 1) '("h" "hr" "hrs" "hour" "hours" "m" "min" "mins" "minute" "minutes")))
       (values (* (%number first 1 999) (if (memv (string-ref (word 1) 0) '(#\h)) 60 1)) 2)]
      [else (values #f #f)])))

(define (%join words)
  (fold-left (lambda (text word) (if (string=? text "") word (string-append text " " word))) "" words))

(define (%originals originals tokens ks)
  (let ([from (%token-from (vector-ref tokens (car ks)))]
        [to (%token-to (vector-ref tokens (car (reverse ks))))])
    (map (lambda (i) (vector-ref originals i)) (map (lambda (i) (+ from i)) (iota (+ 1 (- to from)))))))

(define (read-line text today now default-date default-last default-times clock duration calendar-names)
  "Returns what the line TEXT says of a new event: its title, first and last dates, start and end in minutes from the first day, or #f for whole days, place and calendar. TODAY and NOW, a minute of the day, are when it is typed, DEFAULT-DATE and DEFAULT-LAST the first and last days of an event that names none, DEFAULT-TIMES the pair of its start and end when it names no time, or #f for whole days, CLOCK 12 or 24, DURATION the minutes of one with a start alone, and CALENDAR-NAMES those a /name may choose."
  (let* ([originals (list->vector (split text))]
         [tokens (%tokens (vector->list originals))]
         [words (vector-map %token-plain tokens)]
         [n (vector-length words)]
         [used (make-vector n #f)]
         [first #f] [last #f] [weekday? #f] [time #f] [place '()] [calendar #f] [length #f] [length-words '()]
         [repeat #f] [unread #f])
    (define (word i) (if (< -1 i n) (vector-ref words i) ""))
    (define (use! from count) (do ([k from (+ k 1)]) ((= k (+ from count))) (vector-set! used k #t)))
    (define (calendar-at i)
      (let ([w (word i)])
        (and (> (string-length w) 1) (char=? (string-ref w 0) #\/)
             (find (lambda (name) (string-ci=? name (substring w 1 (string-length w)))) calendar-names))))
    (define (time-at i bare?)
      (cond
        [(and (string=? (word i) "all") (string=? (word (+ i 1)) "day")) (values 'all-day 2)]
        [else (let ([t (%time-in (word i) bare? clock)]) (values t (and t 1)))]))
    ;; A day of the month named in words, as first monday of every month,
    ;; which "every month" alone would read as another series.
    (define (of-every-month i)
      (let* ([k (if (string=? (word i) "on") (+ i 1) i)]
             [k (if (string=? (word k) "the") (+ k 1) k)]
             [ordinal (cond [(assoc (word k) %ordinals) => cdr]
                            [(and (> (string-length (word k)) 2) (%month-day-of (word k)))]
                            [else #f])]
             [weekday (and ordinal (<= -1 ordinal 5) (%weekday-of (word (+ k 1))))]
             [j (if weekday (+ k 2) (+ k 1))])
        (and ordinal
             (not (member (word (- i 1)) '("and" "&" "on" "the")))
             (string=? (word j) "of") (string=? (word (+ j 1)) "every") (string=? (word (+ j 2)) "month")
             (cons (make-repeat 'monthly 1 (if weekday (list (cons ordinal weekday)) '())
                     (if weekday '() (list ordinal)) #f #f)
               (- (+ j 3) i)))))
    (define (length-at i)
      (if (string=? (word i) "for")
          (let-values ([(minutes count) (%duration-at words (+ i 1))])
            (if minutes (values minutes (+ count 1)) (values #f #f)))
          (values #f #f)))
    ;; Whether a phrase the line reads starts at I: a lone number before
    ;; other words is a street's or a count.
    (define (phrase-at? i)
      (or (>= i n) (calendar-at i)
          (member (word i) '("every" "until"))
          (let-values ([(minutes count) (length-at i)]) minutes)
          (string=? (word i) "at")
          (let-values ([(count a b c) (%range-at words i today)]) count)
          (let-values ([(t count) (time-at i #f)]) t)))
    ;; A range from a time into another day is not read, so neither half is.
    (define (into-another-day i count)
      (and (%connector? (word (+ i count)))
           (let-values ([(dates a b c) (%date-at words (+ i count 1) today)])
             (and dates
                  (let-values ([(t times) (time-at (+ i count 1 dates) #t)])
                    (+ count 1 dates (if t times 0)))))))
    (let loop ([i 0] [after-date? #f])
      (when (< i n)
        (let-values ([(at-time at-count)
                      (if (and (not time) (string=? (word i) "at"))
                          (time-at (+ i 1) (or (not (string=? (%clockworded (word (+ i 1))) (word (+ i 1))))
                                               (phrase-at? (+ i 2))))
                          (values #f #f))]
                     [(minutes length-count) (if length (values #f #f) (length-at i))]
                     [(date-count date-first date-last date-weekday?)
                      (if first (values #f #f #f #f) (%dated-range-at words i today))]
                     [(bare-time bare-count) (if time (values #f #f) (time-at i (and after-date? (phrase-at? (+ i 1)))))])
          (cond
            [(and (not repeat) (of-every-month i))
             => (lambda (found)
                  (set! repeat (car found))
                  (use! i (cdr found))
                  (loop (+ i (cdr found)) #f))]
            [(and (not repeat) (string=? (word i) "every") (string=? (word (- i 1)) "of"))
             (set! unread (%join (list "of" (word i) (word (+ i 1)))))
             (loop (+ i 2) #f)]
            [(and (not repeat) (string=? (word i) "every"))
             (let-values ([(found count) (%repeat-at words i (or first default-date))])
               (cond
                 [found
                  (set! repeat found)
                  (use! i count)
                  (loop (+ i count) #f)]
                 [else
                  ;; It stays in the title with the word after it.
                  (set! unread (%join (list (word i) (word (+ i 1)) (word (+ i 2)))))
                  (loop (+ i 2) #f)]))]
            [(and repeat (not (repeat-count repeat)) (not (repeat-until repeat))
                  (let-values ([(times k) (%times-at words i)]) (and times (cons times k))))
             => (lambda (found)
                  (set! repeat (make-repeat (repeat-frequency repeat) (repeat-interval repeat) (repeat-days repeat)
                                 (repeat-month-days repeat) #f (car found)))
                  (use! i (- (cdr found) i))
                  (loop (cdr found) #f))]
            [(and repeat (not (repeat-until repeat)) (string=? (word i) "until"))
             (let-values ([(date count) (%until-at words (+ i 1) (or first default-date))])
               (cond
                 [date
                  (set! repeat (make-repeat (repeat-frequency repeat) (repeat-interval repeat) (repeat-days repeat)
                                 (repeat-month-days repeat) date (repeat-count repeat)))
                  (use! i (+ count 1))
                  (loop (+ i count 1) #f)]
                 [else (loop (+ i 1) #f)]))]
            [(and (not calendar) (calendar-at i))
             => (lambda (name) (set! calendar name) (use! i 1) (loop (+ i 1) #f))]
            [minutes
             (set! length minutes)
             (set! length-words (let each ([k i] [out '()]) (if (< k (+ i length-count)) (each (+ k 1) (cons k out)) out)))
             (use! i length-count)
             (loop (+ i length-count) #f)]
            [(and at-time (into-another-day (+ i 1) at-count))
             => (lambda (count) (loop (+ i 1 count) #f))]
            [at-time
             (set! time at-time)
             (use! i (+ at-count 1))
             (loop (+ i at-count 1) #f)]
            [(and (null? place) (string=? (word i) "at") (< (+ i 1) n) (not (phrase-at? (+ i 1))))
             (let gather ([k (+ i 1)] [out '()])
               (if (and (< k n) (not (phrase-at? k)))
                   (gather (+ k 1) (cons k out))
                   (begin
                     (set! place (%originals originals tokens (reverse out)))
                     (use! i (- k i))
                     (loop k #f))))]
            [(and date-count (not date-first)) (loop (+ i date-count) #f)]
            [date-count
             (set! first date-first)
             (set! last date-last)
             (set! weekday? date-weekday?)
             (use! i date-count)
             (loop (+ i date-count) #t)]
            [(and (pair? bare-time) (into-another-day i bare-count))
             => (lambda (count) (loop (+ i count) #f))]
            [bare-time
             (set! time bare-time)
             (use! i bare-count)
             (loop (+ i bare-count) #f)]
            [else (loop (+ i 1) #f)]))))
    (let* ([typed (and (pair? time) time)]
           ;; "all day" is a time of its own, which keeps the default ones out.
           [timed (or typed (and (not time) default-times))]
           ;; A length says nothing of a day without a time.
           [ignored (if timed '() length-words)]
           [date (or first default-date)]
           ;; A weekday whose time has passed means next week, and with it
           ;; the days that run on from it.
           [later (if (and weekday? typed (< (car typed) now)) 7 0)]
           [date (plain-date-add date (%days later))]
           ;; A series with no date starts on the first day its rule names
           ;; that has not passed.
           [date (if (and repeat (not first))
                     (first-on-rule repeat
                       (if (and typed (< (car typed) now) (equal? date today)) (plain-date-add date (%days 1)) date))
                     date)]
           [final (cond [first (plain-date-add last (%days later))] [(or timed repeat) date] [else default-last])])
      (%make-line
        (%join (map (lambda (i) (vector-ref originals i))
                 (remp (lambda (i)
                         (exists (lambda (k)
                                   (let ([token (vector-ref tokens k)])
                                     (and (vector-ref used k) (not (memv k ignored))
                                          (<= (%token-from token) i (%token-to token)))))
                           (iota n)))
                   (iota (vector-length originals)))))
        date final
        (and timed (car timed))
        (and timed
             (let ([end (cond
                          [(and typed (cdr typed))]
                          [length (+ (car timed) length)]
                          [typed (+ (car timed) duration)]
                          [else (cdr timed)])]
                   [days (let count ([d date]) (if (plain-date<? d final) (+ 1 (count (plain-date-add d (%days 1)))) 0))])
               (+ (* 1440 days) end)))
        (%join place)
        calendar repeat unread))))

(define (first-on-rule repeat start)
  "Returns the first date from START on which REPEAT names an instance."
  (let ([days (repeat-days repeat)] [month-days (repeat-month-days repeat)])
    (define (on? date)
      (case (repeat-frequency repeat)
        [(daily weekly) (or (null? days) (and (member (plain-date-weekday date) (map cdr days)) #t))]
        [(monthly)
         (let ([day (plain-date-day date)] [last (days-in-month (plain-date-year date) (plain-date-month date))])
           (cond
             [(pair? month-days) (exists (lambda (d) (= day (if (> d 0) d (+ last 1 d)))) month-days)]
             [(pair? days)
              (exists (lambda (d)
                        (and (= (cdr d) (plain-date-weekday date))
                             (if (> (car d) 0)
                                 (= (car d) (+ 1 (div (- day 1) 7)))
                                 (= (- (car d)) (+ 1 (div (- last day) 7))))))
                days)]
             [else #t]))]
        [else #t]))
    (let loop ([date start] [n 0])
      (cond
        [(on? date) date]
        [(> n 800) start]
        [else (loop (plain-date-add date (%days 1)) (+ n 1))]))))

;;; Repeats

(define %weekday-plurals
  '(("mondays" . 1) ("tuesdays" . 2) ("wednesdays" . 3) ("thursdays" . 4) ("fridays" . 5) ("saturdays" . 6) ("sundays" . 7)))

(define (%weekday-of word)
  (cond [(assoc word %weekdays) => cdr]
        [(assoc word %weekday-plurals) => cdr]
        [else #f]))

(define %working-days '((0 . 1) (0 . 2) (0 . 3) (0 . 4) (0 . 5)))

(define %ordinals '(("first" . 1) ("second" . 2) ("third" . 3) ("fourth" . 4) ("fifth" . 5) ("last" . -1)))

;; A day of a month written as 12th, 1st or 3.
(define (%month-day-of word)
  (let* ([n (string-length word)]
         [body (if (and (> n 2) (member (substring word (- n 2) n) '("st" "nd" "rd" "th"))) (substring word 0 (- n 2)) word)])
    (%number body 1 31)))

(define (%days-between from to)
  (let loop ([d from] [out '()])
    (if (= d to)
        (reverse (cons (cons 0 d) out))
        (loop (+ 1 (mod d 7)) (cons (cons 0 d) out)))))

(define (%weekday-list words i)
  "Returns the weekdays written from the word I, such as mon, wed and fri or mon-fri, and the index past them."
  (define n (vector-length words))
  (define (word k) (if (< k n) (vector-ref words k) ""))
  (let loop ([k i] [days '()])
    (let* ([day (%weekday-of (word k))]
           [from (and day (%connector? (word (+ k 1))) (%weekday-of (word (+ k 2))))])
      (cond
        [(or (member (word k) '("and" "&" "," "+")))
         (if (null? days) (values (reverse days) k) (loop (+ k 1) days))]
        [from (loop (+ k 3) (append (reverse (%days-between day from)) days))]
        [day (loop (+ k 1) (cons (cons 0 day) days))]
        [else (values (reverse days) (if (and (> k i) (member (word (- k 1)) '("and" "&" "," "+"))) (- k 1) k))]))))

;; A date after until: a date, or a month, which is all of it.
(define (%until-at words i start)
  (define n (vector-length words))
  (define (word k) (if (< k n) (vector-ref words k) ""))
  (define (end-of-month k extra)
    (cond
      [(assoc (word k) %months) =>
       (lambda (m)
         (let* ([year (%number (word (+ k 1)) 1900 9998)]
                [end (lambda (y) (make-plain-date y (cdr m) (days-in-month y (cdr m))))]
                [date (if year
                          (end year)
                          (let ([d (end (plain-date-year start))])
                            (if (plain-date<? d start) (end (+ 1 (plain-date-year start))) d)))])
           (values date (+ extra (if year 2 1)))))]
      [else (values #f #f)]))
  (let-values ([(count first last weekday?) (%date-at words i start)])
    (cond
      [(and count first) (values first count)]
      [(and (string=? (word i) "end") (string=? (word (+ i 1)) "of")) (end-of-month (+ i 2) 2)]
      [else (end-of-month i 0)])))

(define (%unit word)
  (cond
    [(member word '("day" "days")) 'daily]
    [(member word '("week" "weeks")) 'weekly]
    [(member word '("month" "months")) 'monthly]
    [(member word '("year" "years")) 'yearly]
    [(member word '("fortnight" "fortnights")) 'fortnight]
    [else #f]))

(define (%head words i)
  "Returns the frequency, interval, days and month days the words from I say and the index past them, or five #f."
  (define n (vector-length words))
  (define (word k) (if (< k n) (vector-ref words k) ""))
  (define (none) (values #f #f #f #f #f))
  (define (found frequency interval days next) (values frequency interval days '() next))
  (define w (word i))
  (cond
    [(string=? w "daily") (found 'daily 1 '() (+ i 1))]
    [(string=? w "weekly") (found 'weekly 1 '() (+ i 1))]
    [(string=? w "monthly") (found 'monthly 1 '() (+ i 1))]
    [(member w '("yearly" "annually")) (found 'yearly 1 '() (+ i 1))]
    [(string=? w "fortnightly") (found 'weekly 2 '() (+ i 1))]
    [(member w '("weekdays")) (found 'weekly 1 %working-days (+ i 1))]
    [(string=? w "every")
     (let*-values ([(number) (cond
                               [(string=? (word (+ i 1)) "other") 2]
                               [(%number (word (+ i 1)) 1 999)]
                               ;; "every second week" is every other one; a
                               ;; second Tuesday of the month is said monthly.
                               [(and (string=? (word (+ i 1)) "second") (%unit (word (+ i 2)))) 2]
                               [else #f])]
                   [(k) (if number (+ i 2) (+ i 1))]
                   [(interval) (or number 1)])
       (cond
         [(string=? (word k) "weekday") (if (= interval 1) (found 'weekly 1 %working-days (+ k 1)) (none))]
         [(%unit (word k)) =>
          (lambda (unit)
            (if (eq? unit 'fortnight)
                (found 'weekly (* 2 interval) '() (+ k 1))
                (found unit interval '() (+ k 1))))]
         [else
          (let-values ([(days next) (%weekday-list words k)])
            (if (and (pair? days) (or (not number) (equal? (word (+ i 1)) "other") (not (equal? (word (+ i 1)) "second"))))
                (found 'weekly interval days next)
                (none)))]))]
    [else (none)]))

(define (%on-clause words i frequency)
  "Returns the days and month days an \"on ...\" from I says of a repeat of FREQUENCY, and the index past it; the index I for none."
  (define n (vector-length words))
  (define (word k) (if (< k n) (vector-ref words k) ""))
  (define (nothing) (values '() '() i))
  (cond
    [(not (string=? (word i) "on")) (nothing)]
    [(eq? frequency 'weekly)
     (let-values ([(days next) (%weekday-list words (+ i 1))])
       (if (pair? days) (values days '() next) (nothing)))]
    [(eq? frequency 'monthly)
     (let ([k (if (string=? (word (+ i 1)) "the") (+ i 2) (+ i 1))])
       (cond
         [(and (assoc (word k) %ordinals) (%weekday-of (word (+ k 1))))
          (values (list (cons (cdr (assoc (word k) %ordinals)) (%weekday-of (word (+ k 1))))) '() (+ k 2))]
         [(and (%month-day-of (word k)) (%weekday-of (word (+ k 1))) (<= (%month-day-of (word k)) 5))
          (values (list (cons (%month-day-of (word k)) (%weekday-of (word (+ k 1))))) '() (+ k 2))]
         [(and (string=? (word k) "last") (string=? (word (+ k 1)) "day"))
          (values '() '(-1) (+ k 2))]
         [(string=? (word k) "day")
          (let ([d (%month-day-of (word (+ k 1)))])
            (if d (values '() (list d) (+ k 2)) (nothing)))]
         [(%month-day-of (word k))
          (let loop ([j k] [out '()])
            (cond
              [(and (< j n) (%month-day-of (word j))) (loop (+ j 1) (cons (%month-day-of (word j)) out))]
              [(and (member (word j) '("and" "&" ",")) (%month-day-of (word (+ j 1)))
                    (not (member (word (+ j 2)) '("times" "time"))))
               (loop (+ j 1) out)]
              [else (values '() (reverse out) j)]))]
         [else (nothing)]))]
    [else (nothing)]))

(define (%times-at words i)
  "Returns how many times the words from I say, and the index past them, or #f and I."
  (define n (vector-length words))
  (define (word k) (if (< k n) (vector-ref words k) ""))
  (let ([k (if (string=? (word i) "for") (+ i 1) i)])
    (cond
      [(and (%number (word k) 1 1000) (member (word (+ k 1)) '("times" "time")))
       (values (%number (word k) 1 1000) (+ k 2))]
      [(string=? (word k) "once") (values 1 (+ k 1))]
      [else (values #f i)])))

(define (%repeat-at words i start)
  "Returns the repeat written from the word I, of a series that starts on the date START, and how many words say it, or two #f."
  (define n (vector-length words))
  (define (word k) (if (< k n) (vector-ref words k) ""))
  (let-values ([(frequency interval days month-days k) (%head words i)])
    (if (not frequency)
        (values #f #f)
        (let*-values ([(on-days on-month-days k) (%on-clause words k frequency)]
                      ;; The comma before an end.
                      [(k) (if (and (string=? (word k) "and") (member (word (+ k 1)) '("until" "till" "for"))) (+ k 1) k)]
                      [(k) (if (and (string=? (word k) "and") (%number (word (+ k 1)) 1 1000)) (+ k 1) k)]
                      [(until k)
                       (if (member (word k) '("until" "till" "to" "ending"))
                           (let-values ([(date count) (%until-at words (+ k 1) start)])
                             (if date (values date (+ k 1 count)) (values #f k)))
                           (values #f k))]
                      [(times k) (if until (values #f k) (%times-at words k))])
          (values (make-repeat frequency interval (if (pair? on-days) on-days days)
                    (if (pair? on-month-days) on-month-days month-days) until times)
            (- k i))))))

(define (%repeat-words text)
  (list->vector
    (map %plain
      (apply append
        (map %parted
          (split
            ;; A list written with commas or slashes and no spaces.
            (list->string
              (apply append
                (map (lambda (c)
                       (if (memv c '(#\, #\/)) (string->list " and ") (list c)))
                  (string->list text))))))))))

(define (read-repeat text start)
  "Returns the repeat TEXT says of a series that starts on the plain date START, never for none, or #f when it says neither."
  (unless (and (string? text) (plain-date? start))
    (assertion-violation 'calendar/words:read-repeat "not a string and a plain date" text start))
  (let* ([words (%repeat-words text)] [n (vector-length words)])
    (cond
      [(or (= n 0) (and (= n 1) (member (vector-ref words 0) '("never" "no" "none")))) 'never]
      [else
       (let-values ([(repeat count) (%repeat-at words 0 start)])
         (and repeat (= count n) repeat))])))

;;; The form's When and Move to

;; A time of day written as a word of its own, or with a dot.
;; Each side of a dash by itself, so 9.30-midnight is read.
(define (%clockworded word)
  (cond
    [(and (> (string-length word) 2) (%split word '(#\- #\–)))
     => (lambda (parts)
          (string-append (%clockworded (car parts)) "-" (%clockworded (cdr parts))))]
    [else (%clockworded-part word)]))

(define (%clockworded-part word)
  (let ([plain (%plain word)])
    (cond
      [(string=? plain "noon") "12:00"]
      [(string=? plain "midnight") "00:00"]
      [else
       (let loop ([i 0])
         (cond
           [(= i (string-length word)) word]
           [(and (char=? #\. (string-ref word i)) (> i 0) (< (+ i 2) (string-length word))
                 (char-numeric? (string-ref word (- i 1))) (char-numeric? (string-ref word (+ i 1)))
                 (char-numeric? (string-ref word (+ i 2))))
            (string-append (substring word 0 i) ":" (substring word (+ i 1) (string-length word)))]
           [else (loop (+ i 1))]))])))

(define (%form-tokens text)
  (vector-map %token-plain (%tokens (map %clockworded (split text)))))

;; "wed 30 dec 2026" names the date, which the weekday only says.
(define (%dated-at words i today)
  (define n (vector-length words))
  (define (word k) (if (< k n) (vector-ref words k) ""))
  (if (and (%weekday-of (word i))
           (let-values ([(count first last weekday?) (%date-at words (+ i 1) today)])
             (and count (not (%weekday-of (word (+ i 1)))))))
      (let-values ([(count first last) (%plain-range-at words (+ i 1) today)])
        (values (and count (+ count 1)) first last))
      (%plain-range-at words i today)))

(define (%plain-range-at words i today)
  (let-values ([(count first last weekday?) (%range-at words i today)])
    (values count first last)))

(define (%days-from-to from to)
  (let loop ([date from] [n 0])
    (if (plain-date<? date to) (loop (plain-date-add date (%days 1)) (+ n 1)) n)))

(define (read-when text today base clock)
  "Returns the when TEXT says of an event that now starts on the date BASE, TODAY being today, or #f and why it says none."
  (let* ([words (%form-tokens text)] [n (vector-length words)])
    (define (word k) (if (< k n) (vector-ref words k) ""))
    (define (skip k names) (if (member (word k) names) (+ k 1) k))
    (define (date-at k from) (%dated-at words k from))
    (define (time-at k)
      (let ([k (skip k '("at" "from"))])
        (cond
          [(and (string=? (word k) "all") (string=? (word (+ k 1)) "day")) (values 'all-day (+ k 2))]
          [(%time-in (word k) #t clock) => (lambda (t) (values t (+ k 1)))]
          [else (values #f k)])))
    (define (fail) (values #f (string-append "Not a time: " text)))
    (let*-values ([(i) (skip 0 '("on"))]
                  [(date-count first last) (date-at i today)]
                  [(i) (if date-count (+ i date-count) i)]
                  [(time i) (time-at i)]
                  ;; A time may come before its date, as 3pm friday.
                  [(date-count first last i)
                   (if (and time (not date-count))
                       (let-values ([(count first last) (date-at (skip i '("on")) today)])
                         (if count
                             (values count first last (+ (skip i '("on")) count))
                             (values date-count first last i)))
                       (values date-count first last i))])
      (if (or (and date-count (not first)) (and (not date-count) (not time)))
          (if (and date-count (not first)) (values #f "It ends before it starts") (fail))
          (let* ([first (or first base)] [last (or last first)]
                 [timed (and (pair? time) time)])
            (let-values ([(second-date second-time i)
                          (if (and (not (eq? time 'all-day)) (%connector? (word i)))
                              (let*-values ([(j) (+ i 1)]
                                            [(count date ignored) (date-at j first)]
                                            [(j) (if count (+ j count) j)]
                                            [(t j) (time-at j)])
                                (if (or (and count date) (pair? t))
                                    (values (and count date) (and (pair? t) (car t)) j)
                                    (values #f #f i)))
                              (values #f #f i))])
              (let-values ([(minutes count)
                            (if (string=? (word i) "for") (%duration-at words (+ i 1)) (values #f #f))])
                (let ([i (if minutes (+ i 1 count) i)])
                  (cond
                    [(< i n) (fail)]
                    [(and minutes (or (not timed) second-date second-time)) (fail)]
                    [(eq? time 'all-day)
                     (values (%make-when first (or second-date last) #f #f) #f)]
                    [(not timed)
                     (let ([final (or second-date last)])
                       (cond
                         [(plain-date<? final first) (values #f "It ends before it starts")]
                         [second-time (fail)]
                         [else (values (%make-when first final #f #f) #f)]))]
                    [else
                     (let* ([start (car timed)]
                            [apart (if second-date (%days-from-to first second-date) 0)]
                            [end
                             (cond
                               [minutes (+ start minutes)]
                               [(and second-date second-time) (+ (* 1440 apart) second-time)]
                               [second-time (if (<= second-time start) (+ second-time 1440) second-time)]
                               [second-date #f]
                               [(cdr timed) => values]
                               [else #f])])
                       (cond
                         [(and second-date (not second-time)) (fail)]
                         [(and end (<= end start)) (values #f "It ends before it starts")]
                         [else (values (%make-when first (if end (plain-date-add first (%days (div end 1440))) first) start end) #f)]))])))))))))

(define (read-move text today base clock)
  "Returns the date and minute of the day that TEXT, such as next fri 10:00, moves an event of the date BASE to, each #f when TEXT names none, or two #f."
  (let* ([words (%form-tokens text)] [n (vector-length words)])
    (define (word k) (if (< k n) (vector-ref words k) ""))
    (let*-values ([(i) (if (member (word 0) '("to" "on")) 1 0)]
                  [(count first last) (%dated-at words i today)]
                  [(i) (if count (+ i count) i)]
                  [(i) (if (string=? (word i) "at") (+ i 1) i)]
                  [(time) (and (< i n) (%time-in (word i) #t clock))]
                  [(i) (if time (+ i 1) i)])
      (if (and (= i n) (or (and count first (equal? first last)) (and (not count) time))
               (or (not time) (not (cdr time))))
          (values first (and time (car time)))
          (values #f #f)))))
