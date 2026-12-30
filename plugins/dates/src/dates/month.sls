#!tuna
(plugin (dates month))
(import (dates words) (views) (haml) (icons) (web) (tables)
        (only (datetime) make-plain-date plain-date-year plain-date-month plain-date-day plain-date-weekday plain-date-add plain-date=? plain-date->iso8601 span))

(define %weeks 6)

(define (draw shown chosen today first-weekday keymap previous-month this-month next-month)
  "Returns the month that holds the plain date SHOWN, its days as buttons, with CHOSEN, a plain date or #f, and TODAY marked. FIRST-WEEKDAY, 1 for Monday, starts its weeks. A click in it is looked up in KEYMAP with views:posn-part giving the day clicked as 2026-12-31, or the one of PREVIOUS-MONTH, THIS-MONTH and NEXT-MONTH that its button stands for, strings of the caller's."
  (let* ([month (make-plain-date (plain-date-year shown) (plain-date-month shown) 1)]
         [day (lambda (date n) (plain-date-add date (span [days n])))]
         [first (day month (- (mod (- (plain-date-weekday month) first-weekday) 7)))])
    (haml
      (:div.dates-month
        (:div.dates-month-head
          (:span.dates-month-title (format "~a ~a" (dates/words:month month) (plain-date-year month)))
          (:button.dates-arrow ([type "button"] [tabindex "-1"] [aria-label "Previous month"] [title "Previous month"] [data-tuna-at (views:keymap-mark keymap previous-month)])
            (icons:icon 'chevron-left "‹"))
          (:button.dates-today ([type "button"] [tabindex "-1"] [data-tuna-at (views:keymap-mark keymap this-month)]) "Today")
          (:button.dates-arrow ([type "button"] [tabindex "-1"] [aria-label "Next month"] [title "Next month"] [data-tuna-at (views:keymap-mark keymap next-month)])
            (icons:icon 'chevron-right "›")))
        (:div.dates-days
          (map (lambda (i) (haml (:span.dates-weekday (substring (dates/words:weekday (+ 1 (mod (+ first-weekday i -1) 7))) 0 2)))) (iota 7))
          (map (lambda (i)
                 (let ([date (day first i)])
                   (haml (:button.dates-day ([type "button"] [tabindex "-1"] [aria-label (dates/words:write-day date)]
                                             [aria-pressed (if (and chosen (plain-date=? date chosen)) "true" "false")]
                                             [aria-current (and (plain-date=? date today) "date")]
                                             [data-outside (and (not (= (plain-date-month date) (plain-date-month month))) "true")]
                                             [data-tuna-at (views:keymap-mark keymap (plain-date->iso8601 date))])
                           (number->string (plain-date-day date))))))
            (iota (* 7 %weeks))))))))

(tables:set! web:stylesheets 'dates "month.css")
