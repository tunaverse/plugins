#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (calendar) (calendar store) (calendar screen)
        (calendar-test events) (calendar-test browser)
        (buffers) (document) (views) (layout) (command-picker) (completion) (minibuffer) (codicons) (design-tokens))

(putenv "TZ" "Europe/London")

(define add! calendar-test/events:add!)
(define (at d hour minute) (calendar-test/events:at 3 d hour minute))

(define (add-many! day hour count)
  (do ([i 1 (+ i 1)]) ((> i count))
    (add! (format "~a of ~a" i count) (at day hour 0) (at day (+ hour 1) 0))))

;; Two, three, six and twelve at once, from Monday the 8th, and short events
;; inside a long one on Friday.
(add-many! 8 10 2)
(add-many! 9 10 3)
(add-many! 10 10 6)
(add-many! 11 10 12)
(add! "Offsite" (at 12 9 0) (at 12 17 0))
(add! "Keynote" (at 12 10 0) (at 12 11 0))
(add! "Lunch" (at 12 12 0) (at 12 13 0))
(add! "Vet" (at 12 13 0) (at 12 13 15))

(define page (calendar-test/browser:open 1600 1300))
(define (wait-until thunk) (test-runner:wait-until thunk))
(define (query selector) (calendar-test/browser:query page selector))
(define (shown selector) (calendar-test/browser:shown page selector))
(define (box element) (calendar-test/browser:box element))
(define (attribute element name) (test-browser:call (lambda () (element-attribute element name))))

(calendar-test/browser:open-calendar! page)
(calendar-test/browser:jump! page "8 mar 2027")
(wait-until (lambda () (equal? "8 – 14 March 2027, week 10" (calendar-test/browser:title page))))

;; The title of the event drawn on top where X and Y are, or #f.
(define (top-at x y)
  (test-browser:call
    (lambda ()
      (let ([result
             (cdp-call (page-session page) "Runtime.evaluate"
               (list (cons "expression"
                       (format "(() => { let r = document; let e = null; for (;;) { const f = r.elementFromPoint(~a, ~a); if (!f || f === e) break; e = f; if (!e.shadowRoot) break; r = e.shadowRoot; } return e?.closest('.calendar-event')?.getAttribute('title') ?? null; })()"
                         (inexact x) (inexact y)))
                 (cons "returnByValue" #t)))])
        (cdr (assoc "value" (cdr (assoc "result" result))))))))

(define (titles) (map (lambda (e) (attribute e "title")) (shown ".calendar-event")))

(define (counts) (map calendar-test/browser:text (shown ".calendar-more > span")))

;; The titles of the boxes whose first line, at their left edge, lies under
;; another box. The box at point is raised over its neighbours.
(define (covered)
  (filter values
    (map (lambda (e)
           (let ([b (box e)] [title (attribute e "title")])
             (and (not (equal? title (top-at (+ (rectangle-x b) 6) (+ (rectangle-y b) 5)))) title)))
      (shown ".calendar-event"))))

(define (shown-of count)
  (length (filter (lambda (t) (member t (map (lambda (i) (format "~a of ~a" i count)) (map (lambda (i) (+ i 1)) (iota count))))) (titles))))

(define (point-name)
  (let* ([v (find (lambda (v) (eq? (views:buffer v) (calendar/screen:buffer))) (layout:views))]
         [token (document:token (buffers:document (views:buffer v)) (views:point v))])
    (and (document:node? token) (document:node-attribute token 'name #f))))

;; The box at point is raised over its neighbours, so point goes to an empty
;; day of the week first.
(define (no-box-under-another!)
  (calendar-test/browser:jump! page "14 mar 2027")
  (wait-until (lambda () (not (point-name))))
  (check-equal? '() (covered)))

(test "events that start together stand side by side and all show in a wide week, twelve as nine and a count"
  (check-equal? 2 (shown-of 2))
  (check-equal? 3 (shown-of 3))
  (check-equal? 6 (shown-of 6))
  (check-equal? 9 (shown-of 12))
  (check-equal? '("+3") (counts))
  (no-box-under-another!))

(test "events inside a longer one lie over it, further in, and no box covers another's first line"
  (let ([offsite (box (car (filter (lambda (e) (equal? "Offsite" (attribute e "title"))) (shown ".calendar-event"))))]
        [keynote (box (car (filter (lambda (e) (equal? "Keynote" (attribute e "title"))) (shown ".calendar-event"))))])
    (check (< (rectangle-x offsite) (rectangle-x keynote)))
    (check-equal? "Offsite" (top-at (+ (rectangle-x offsite) 6) (+ (rectangle-y offsite) 5)))))

(define (more) (car (shown ".calendar-more")))

(test "a count of those left out moves point to the first of them, which comes to the front"
  (let ([before (titles)])
    (test-browser:click! page (more))
    (wait-until (lambda () (and (point-name) (not (member (point-name) before)))))
    (wait-until (lambda () (member (point-name) (titles))))))

(test "a day view shows all twelve"
  (calendar-test/browser:jump! page "11 mar 2027")
  (test-browser:press! page "d")
  (wait-until (lambda () (= 12 (shown-of 12))))
  (check-equal? '() (counts))
  (test-browser:press! page "w"))

(define medium (calendar-test/browser:open 1000 1300))

(test "a week 1000 wide shows six at once, and twelve as five and a count"
  (set! page medium)
  (calendar-test/browser:open-calendar! medium)
  (calendar-test/browser:jump! medium "8 mar 2027")
  (wait-until (lambda () (equal? "8 – 14 March 2027, week 10" (calendar-test/browser:title medium))))
  (check-equal? 6 (shown-of 6))
  (check-equal? 5 (shown-of 12))
  (check-equal? '("+7") (counts))
  (no-box-under-another!))

(define narrow (calendar-test/browser:open 390 844))

(test "a phone's week shows six at once as four and a count, twelve as four and eight"
  (set! page narrow)
  (calendar-test/browser:open-calendar! narrow)
  (calendar-test/browser:jump! narrow "10 mar 2027")
  (wait-until (lambda () (equal? "10 – 12 Mar 2027" (calendar-test/browser:title narrow))))
  (check-equal? 4 (shown-of 6))
  (check-equal? 4 (shown-of 12))
  (check-equal? '("+2" "+8") (counts)))
