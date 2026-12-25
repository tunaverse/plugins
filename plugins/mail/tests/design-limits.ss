#!tuna
(import (tuna) (test) (mail-test designed))

(define (repeat n s)
  (let-values ([(out done) (open-string-output-port)])
    (do ([i 0 (+ i 1)]) ((= i n) (done)) (put-string out (if (procedure? s) (s i) s)))))

(define (filled s) (repeat (quotient 499000 (string-length s)) s))
(define (styled css . html) (string-append "<style>" css "</style>" (apply string-append html)))
(define paragraphs (repeat 2500 "<p class=a>a</p>"))
(define (rules s) (repeat (quotient 190000 (string-length s)) s))

(define slowest 0)

;; The kernel's own work beside a test's is not the page's, so the time is
;; this thread's.
(define (outcome html)
  (let* ([start (current-time 'time-thread)] [said (mail-test/designed:refusal (lambda () (mail-test/designed:design html)))]
         [spent (time-difference (current-time 'time-thread) start)])
    (set! slowest (max slowest (+ (time-second spent) (/ (time-nanosecond spent) 1e9))))
    said))

(define (check-outcomes said . pages) (check-equal? (map (lambda (p) said) pages) (map outcome pages)))

(test "a page of more than 3,000 elements and lines is no design, and one of fewer is"
  (check-outcomes "in too many pieces" (repeat 3000 "<b>a</b>") (filled "<p>a") (filled "<br>") (repeat 1500 "<p>a"))
  (check-outcomes 'drawn (repeat 1400 "<p>a") (repeat 2900 "a<br>") (repeat 60000 "a<!---->"))
  (check-equal? "in too many pieces" (outcome (string-append (repeat 100 "<b>") (repeat 100 "a<br>")))))

(test "a table's cells are counted as they span"
  (check-outcomes "in too many pieces" (string-append "<table>" (repeat 60 "<tr><td colspan=100 rowspan=500>a<td colspan=999999999 rowspan=65534>b")))
  (check-equal? '("100" "500")
    (let ([td (car (mail-test/designed:tagged (mail-test/designed:design "<table><tr><td colspan=9999 rowspan=9999>a") "td"))])
      (map (lambda (name) (mail-test/designed:written td name)) '("colspan" "rowspan")))))

(test "a page nested past what a browser keeps nested is no design"
  (check-outcomes "nested too deeply" (repeat 300 "<div>") (filled "<b>") (repeat 13 "<table><tr><td>") (repeat 13 "<div style='display:table'>")
    (repeat 11 "<div style='display:flex'>") (repeat 11 "<span style='display:inline-flex'>"))
  (check-outcomes 'drawn (string-append (repeat 240 "<div>") "a") (string-append (repeat 12 "<table><tr><td>") "a") (string-append (repeat 10 "<div style='display:flex'>") "a")
    (string-append (repeat 100 "<table><tr><td>a</table><p style='display:flex'>a</p>"))))

(test "a page too long, or whose styles are, is no design"
  (check-outcomes "too large" (make-string 500001 #\a))
  (check-outcomes "styled at too great a length" (styled (make-string 200001 #\a) "a")
    (styled (string-append (repeat 300 (lambda (i) (string-append (repeat (+ i 1) ".a") ","))) "p{" (repeat 3000 "color:red;") "}") "<p class=a>x"))
  (check-outcomes 'drawn (styled (make-string 199000 #\a) "a")))

(test "rules times elements have a limit, however much one answer costs"
  (check-outcomes "styled by too many rules" (styled (repeat 5001 "b{color:red}") "a") (styled (rules "*{color:red}") paragraphs)
    (styled (string-append (repeat 30 "p~") "p{color:red}") paragraphs)
    (styled (string-append (repeat 90000 ".a") "{color:red}") paragraphs)
    (styled (rules ".a{color:red}") "<p class='" (repeat 100000 "b ") "a'>x</p>" (repeat 1000 "<p class=a>x"))
    (styled (rules "[z]{color:red}") "<p " (repeat 40000 (lambda (i) (format "a~a " i))) ">x</p>")
    (styled (rules "[a*=abcdefghijklmnopqrstuvw]{color:red}") "<p a='" (repeat 11000 "abcdefghijklmnopqrstu") "'>x</p>")
    (styled (rules "i:last-of-type{color:red}") (repeat 9000 "<i hidden></i><b hidden></b>") "x")
    (styled (rules "p{width:1px;height:1px;opacity:1}") paragraphs)
    (styled (rules "[a*=aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaab]{color:red}") "<p a='" (make-string 200000 #\a) "'>x</p>")
    (styled (string-append "[a*='" (make-string 60000 #\a) "b']{color:red}") "<p a='" (make-string 120000 #\a) "'>x</p>"))
  (check-outcomes 'drawn (styled (repeat 5000 ".a{color:red}") "<p class='" (repeat 3100 "a ") "'>x</p>")))

(test "a number or a font's name of any length is read once"
  (check-outcomes 'drawn (string-append "<p style='width:" (make-string 400000 #\9) "px'>x") (styled (string-append "p{width:" (make-string 190000 #\9) "rem}") "<p>x")
    (string-append "<p style='font-family:" (repeat 200000 "a ") "'>x") (string-append "<p style='width:1e" (make-string 30 #\9) "rem'>x")))

(test "a style sheet that never closes what it opens, or nests without end, is read to its end"
  (check-outcomes 'drawn (styled (string-append "a{width:" (repeat 190000 "(")) "a") (styled (repeat 190000 "{") "a") (styled (repeat 90000 "/*") "a") (styled (repeat 190000 "}") "a")
    (styled (string-append (repeat 5000 "@media (min-width:1px),(max-width:9px){") "p{color:red}") "<p>a")
    (styled (string-append (repeat 100 "@media (min-width:1px){") "p{color:red}") "<p>a")
    (styled (string-append "@media " (repeat 9000 "screen,") "all{p{color:red}}") "<p>a")
    (styled (repeat 190000 "\\") "a") (styled (string-append "a{b:url(" (repeat 90000 "\\)")) "a") (styled (repeat 30000 ":not(") "a")))

(define (outcomes-in-one-message pages)
  (let ([spending (mail-test/designed:make-spending)])
    (reverse (fold-left (lambda (found p) (cons (mail-test/designed:refusal (lambda () (mail-test/designed:design-within spending p))) found)) '() pages))))

(define (refused-at reason most page)
  (let ([outcomes (outcomes-in-one-message (make-list (+ most 1) page))])
    (check-equal? (list (make-list most 'drawn) reason) (list (list-head outcomes most) (list-ref outcomes most)))))

(test "the pages of one message share every limit, and another message has its own"
  (refused-at "in too many pieces" 2 (repeat 700 "<p>a"))
  (refused-at "in too many pieces" 1 (repeat 2 "<table><tr><td colspan=100 rowspan=290>a</table>"))
  (refused-at "styled by too many rules" 1 (styled (repeat 2600 "b{color:red}") "a"))
  (refused-at "styled by too many rules" 1 (styled (string-append (repeat 20 "p~") "p{color:red}") (repeat 400 "<p>a")))
  (refused-at "styled at too great a length" 1 (styled (make-string 150000 #\space) "a"))
  (refused-at "styled in too many ways" 100 "<p>a")
  (refused-at "too large" 1 (string-append "<p>a<!--" (make-string 300000 #\a) "-->")))

(test "no page took a second"
  (check (< slowest 1)))
