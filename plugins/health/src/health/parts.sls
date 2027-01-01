#!tuna
(plugin (health parts))
(import (health series) (health graph) (health measures) (health days) (haml) (ui) (views) (web) (json))

(define (figure measure v second)
  "A figure of V as HTML, each unit smaller, a second number after a stroke."
  (let ([parts (figure-parts measure v)])
    (if second
        (haml (:span (car (car parts)) "/" (number-text second (measure-places measure))
                (when (not (string=? (cdr (car parts)) "")) (haml (:small (cdr (car parts)))))))
        (haml (:span (map (lambda (p)
                            (haml (:span.health-part (car p) (when (not (string=? (cdr p) "")) (haml (:small (cdr p)))))))
                       parts))))))

(define (header click title period back? forward? spans span trailing)
  "The head of a page: TITLE, the time shown with a way back and on, the choice of spans and TRAILING."
  (let ([step (lambda (part text title enabled?)
                (haml (:button ([type "button"] [tabindex "-1"] [title title] [aria-label title]
                                [aria-disabled (and (not enabled?) "true")]
                                [data-tuna-at (and enabled? (views:keymap-mark click part))])
                        text)))])
    (haml (:header.health-head
            (:h1 title)
            (:div.health-period (step "back" "‹" "Earlier  b" back?) (:b period) (step "forward" "›" "Later  f" forward?))
            (ui:choices click "Span" (string-append "span:" (symbol->string span))
              (map (lambda (s)
                     (list (string-append "span:" (symbol->string (car s))) (caddr s) (format "~a  ~a" (caddr s) (cadr s))))
                spans))
            trailing))))

(define (ticks many few)
  "The words along an axis, in two sets, of which the width of the page shows one."
  (map (lambda (ticks class)
         (map (lambda (tick)
                (haml (:span ([class class] [style (string-append "--health-at:" (percent (car tick)))]) (cdr tick))))
           ticks))
    (list many few) '("health-many" "health-few")))

(define (percent share) (format "~a%" (/ (exact (round (* share 10000))) 100.0)))

(define (graph-svg class children)
  (haml (:svg ([class class] [viewBox (format "0 0 ~a ~a" graph-width graph-height)] [preserveAspectRatio "none"] [aria-hidden "true"])
          children)))

(define (%path class d) (haml (:path ([class class] [d d]))))

(define (%gap measure week?)
  (cond [(eq? (measure-group measure) 'body) 90] [week? 28] [else 14]))

(define (average-days span) (case span [(month) 7] [(year) 28] [(five all) 13] [else 0]))

(define (average-shown? marks span from to)
  "Whether there are marks enough over FROM to TO for a line of their average."
  (and (> (average-days span) 0)
       (> (length marks) (/ (- to from) (if (and (pair? marks) (mark-week? (car marks))) 14 4)))))

(define (series-paths measure marks low high span from to few-marks gradient averaged?)
  "The paths of MARKS over a scale from LOW to HIGH, GRADIENT naming the fill of a count.
Where AVERAGED? and there are days enough, an average lies over them."
  (let* ([average? (and averaged? (average-shown? marks span from to))]
         [days (average-days span)]
         [week? (and (pair? marks) (mark-week? (car marks)))]
         [few? (<= (length marks) few-marks)]
         ;; By the places along the axis, not by how many have a mark, or a
         ;; rare measurement would look unlike a daily one.
         [part? (and (pair? marks) (<= (/ 1 (mark-width (car marks))) few-marks))]
         [under (lambda (class) (if average? (string-append class " health-under") class))]
         [drawn
           (if (measure-counted? measure)
               (list
                 (haml (:defs
                         (:linearGradient ([id gradient] [gradientUnits "userSpaceOnUse"] [x1 "0"] [x2 "0"] [y1 graph-height] [y2 "0"])
                           (:stop ([class "health-foot"] [offset "0"]))
                           (:stop ([class "health-crest"] [offset "1"])))))
                 (haml (:path ([class (under "health-fill")] [fill (string-append "url(#" gradient ")")]
                               [d (bar-path marks low high part?)]))))
               (list
                 (if (measure-peaks? measure) (%path "health-band" (band-path marks low high)) '())
                 (%path (under "health-line") (line-path marks low high (%gap measure week?)))
                 (let-values ([(joined lone) (dot-paths marks low high (%gap measure week?) few?)])
                   (list (%path (under "health-dot") joined) (%path (under "health-lone") lone)))))])
    (append drawn
      (if average?
          (list (%path "health-average" (average-path marks (moving-average marks days) low high days)))
          '()))))

(define (publish value)
  "Publishes VALUE as the JSON a page's cursor reads, and returns its path."
  (web:publish! (json->bytevector value) "application/json" #f))
