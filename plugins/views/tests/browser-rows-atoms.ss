#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (views) (layout) (buffers) (document)
        (editing) (views-test settled) (views-test box))

(define page (test-browser:open (page-options [width 500] [height 700])))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(buffers:define-kind atoms-page (content nodes))
(buffers:define-kind atoms-para)
(buffers:define-kind atoms-bar (content atom) (draw (lambda (node view) (haml (:div "-------")))))
(buffers:define-kind atoms-card (draw (lambda (node view) (haml (:div "a card its kind draws")))))
(buffers:define-kind atoms-line (content atom)
  (draw (lambda (node view) (haml (:hr ([style "border: 0; height: 0; margin: 4px 0"]))))))

(define b
  (buffers:make (buffers:free-name "atoms")
    (atoms-page '()
      (atoms-para '() "a first line of text\n")
      (atoms-bar '())
      (atoms-para '() "a second line of text\n")
      (atoms-bar '())
      (atoms-bar '())
      (atoms-para '() "a third line of text\n")
      (atoms-line '())
      (atoms-para '() "a fourth line of text\n")
      (atoms-card '() "text the card does not show\n")
      (atoms-para '() "a fifth line of text\n")
      (atoms-bar '()))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(test-browser:wait-for-applied page)
(settle!)

(define doc (buffers:document b))

;; The buffer's rows in order: each paragraph as where its text starts
;; and ends, each atom that shows a box as its position twice, and the
;; card, a node its kind draws without its text, as the stop inside it
;; twice. The atom that shows none is no row.
(define rows
  (let ([bar (buffers:kind-name (buffers:constructor-kind atoms-bar))]
        [card (buffers:kind-name (buffers:constructor-kind atoms-card))]
        [para (buffers:kind-name (buffers:constructor-kind atoms-para))])
    (let loop ([p 1] [found '()])
      (let ([t (and (< p (document:length doc)) (document:token doc p))])
        (cond
          [(not (document:node? t)) (reverse found)]
          [(eq? (document:node-kind t) bar) (loop (+ p 1) (cons (cons p p) found))]
          [(eq? (document:node-kind t) card) (loop (document:node-end t) (cons (cons (+ p 1) (+ p 1)) found))]
          [(eq? (document:node-kind t) para) (loop (document:node-end t) (cons (cons (+ p 1) (- (document:node-end t) 2)) found))]
          [else (loop (document:node-end t) found)])))))

(define (press key)
  (let ([reports (map condition-message (test-runner:reports-during (lambda () (test-browser:press! page key) (settle!))))])
    (list reports (views:point v) (length (test-browser:call (lambda () (views-test/box:carets page (views:id v))))))))

(define (walk key steps)
  (let loop ([k 0] [pressed '()])
    (if (= k steps)
        (reverse pressed)
        (loop (+ k 1) (cons (press key) pressed)))))

;; A cursor at an atom that is a row of its own is shown on the atom,
;; with no caret.
(define (carets row) (if (= (car row) (cdr row)) 0 1))

(define (landed edge rows) (map (lambda (row) (list '() (edge row) (carets row))) rows))

(test "Down and Up through atoms that are rows of their own land on each atom's position, at the left and with the goal past every row's end, and go on past it; a node its kind draws without its text takes them at the stop inside it; an atom that shows no box is passed; at the last and first row they say that the buffer ends and begins"
  (check-equal? 10 (length rows))
  (check-equal? (cdr (list-ref rows 7)) (buffers:stop b (- (cdr (list-ref rows 7)) 1)))
  (for-each
    (lambda (edge goal)
      (views:set-point! v (edge (car rows)))
      (test-browser:wait-for-applied page)
      (settle!)
      (check-equal? (landed edge (list (cadr rows))) (walk "<down>" 1))
      (when goal (views:set-cursor-goal-x! (car (views:cursors v)) goal))
      (check-equal? (landed edge (cddr rows)) (walk "<down>" 8))
      (check-equal? (list (list '("end of buffer") (edge (list-ref rows 9)) 0)) (walk "<down>" 1))
      (check-equal? (landed edge (cdr (reverse rows))) (walk "<up>" 9))
      (check-equal? (list (list '("beginning of buffer") (edge (car rows)) 1)) (walk "<up>" 1)))
    (list car cdr)
    (list #f 5000.0)))
