#!tuna
(plugin (activities-test shown))
(import (activities) (activities store) (activities list) (activities page) (activities importing) (activities-test files) (test-runner) (test-user)
        (views) (layout) (buffers) (timers))

;; 2023-11-15 at HOUR:00 UTC.
(define (at hour) (+ 1700006400 (* hour 3600)))

(define %radians (/ 3.141592653589793 180))

;; A made-up run round a square near 50 degrees north, a sample each ten
;; seconds at 3 m/s, with a pause of five minutes halfway.
(define run
  (case-lambda
    [(start seconds) (run start seconds '())]
    [(start seconds more)
     (let* ([n (+ 1 (div seconds 10))] [half (div n 2)] [indexes (iota n)]
            [each (lambda (f) (list->vector (map f indexes)))]
            [side (lambda (i) (div (* 4 i) n))] [along (lambda (i) (/ (mod (* 4 i) n) n))]
            [degree (lambda (metres latitude) (/ metres (* 111195 (cos (* latitude %radians)))))] [edge (* 3 seconds 1/4)])
       `((sport . running) (start . ,start) (zone . "+00:00") (device . "Made-up Watch")
         (series (time . ,(each (lambda (i) (+ (* 10 i) (if (>= i half) 300 0)))))
                 (stretch . ,(each (lambda (i) (if (>= i half) 1 0))))
                 (distance . ,(each (lambda (i) (* 30 i))))
                 (latitude . ,(each (lambda (i) (+ 50 (degree (* edge (case (side i) [(0) 0] [(1) (along i)] [(2) 1] [else (- 1 (along i))])) 0)))))
                 (longitude . ,(each (lambda (i) (+ 10 (degree (* edge (case (side i) [(0) (along i)] [(1) 1] [(2) (- 1 (along i))] [else 0])) 50)))))
                 (altitude . ,(each (lambda (i) (+ 100 (* 40 (sin (/ i 20.0)))))))
                 (heart-rate . ,(each (lambda (i) (+ 140 (mod i 20))))))
         (laps ((start . 0) (elapsed-time . ,(* 10 half)) (distance . ,(* 30 half)))
               ((start . ,(+ 300 (* 10 half))) (elapsed-time . ,(* 10 (- n half 1))) (distance . ,(* 30 (- n half 1)))))
         ,@more))]))

(define (import! name . recordings)
  (activities-test/files:write! (activities-test/files:path name) recordings)
  (car (activities/store:outcome-activities (activities/store:import-file! (activities-test/files:path name)))))

(define (elements class) (test-user:elements (test-user:screen) class))

;; A cell of the list ends in a tab, which the page does not show.
(define (text element) (list->string (remv #\tab (string->list (test-user:element-text element)))))

(define (texts class) (map text (elements class)))

(define (element class . classes)
  (let loop ([from (test-user:screen)] [classes (cons class classes)])
    (if (null? classes)
        from
        (let ([found (test-user:elements from (car classes))]) (and (pair? found) (loop (car found) (cdr classes)))))))

(define (wait-for shown?)
  (test-runner:wait-until (lambda () (test-user:settle) (shown?)) (lambda () (list (names) (texts "activities-head") (texts "echo-area-message")))))

(define (row-elements) (elements "activities-row"))

(define (names) (texts "activities-title"))

(define (row-at-point)
  (let ([row (find (lambda (r) (test-user:element-attribute r "aria-current")) (row-elements))])
    (and row (text (car (test-user:elements row "activities-title"))))))

(define (show-list! count)
  (test-user:press! "M-x")
  (test-user:type! "activities:show")
  (test-user:press! "RET")
  (wait-for (lambda () (= count (length (row-elements))))))

(define (page) (find activities/page:page? (map views:buffer (layout:views))))

(define (heading) (let ([e (element "activities-head")]) (and e (test-user:element-text e))))

;; The button whose mark names PART.
(define (part name)
  (let ([marked (string-append "part:" name)])
    (find (lambda (e) (member marked (%words (or (test-user:element-attribute e "data-tuna-at") ""))))
      (test-user:elements-with (test-user:screen) "data-tuna-at"))))

(define (%words text)
  (let loop ([chars (string->list text)] [word '()] [out '()])
    (let ([ended (if (null? word) out (cons (list->string (reverse word)) out))])
      (cond [(null? chars) ended] [(char=? #\space (car chars)) (loop (cdr chars) '() ended)] [else (loop (cdr chars) (cons (car chars) word) out)]))))

(define (host name) (test-user:element-attribute (car (test-user:elements-with (test-user:screen) "src")) name))

(define (message)
  (test-user:settle)
  (let ([m (elements "echo-area-message")]) (and (pair? m) (test-user:element-text (car m)))))

;; The calls of PROCEDURE while THUNK runs, and the most under way at once.
;; Each takes a tenth of a second longer, or a made-up activity is read too
;; fast for two to meet.
(define (calls-during procedure thunk)
  (let* ([calls 0] [now 0] [most 0]
         [counting (lambda (next . arguments)
                     (set! calls (+ calls 1))
                     (set! now (+ now 1))
                     (set! most (max most now))
                     (timers:sleep 1/10)
                     (let ([v (apply next arguments)]) (set! now (- now 1)) v))])
    (advice-add! procedure counting)
    (thunk)
    (advice-remove! procedure counting)
    (values calls most)))
