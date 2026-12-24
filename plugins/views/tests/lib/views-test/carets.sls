#!tuna
(plugin (views-test carets))
(import (tuna) (test-browser) (cdp page) (views) (views-test settled) (views-test box) (views-test reader))

;; How the carets a page paints in VIEW differ from the view's cursors
;; as an independent reading of the page finds them: a cursor the
;; reading finds laid out, at the start or the end of text the page
;; holds, must have a caret at that edge on that row, and no other caret
;; may be painted. The value lists each cursor's position that lacks its
;; caret, as (missing P), and each caret that is no cursor's, as
;; (extra X Y); it is empty where the page paints what the server holds.
;; SOURCE is the buffer's text as the reader takes it.
;; STOPS, where given, is where the server lets a cursor stand, as the
;; reader takes it.
(define untrue
  (case-lambda
    [(page view source) (%untrue page view source 'null)]
    [(page view source stops) (%untrue page view source stops)]))

(define (%untrue page view source stops)
  (unless (views:view? view)
    (assertion-violation 'views-test/carets:untrue "not a view" view))
  (let* ([id (views:id view)]
         [painted (test-browser:call (lambda () (views-test/box:carets page id)))])
    (let loop ([cursors (views:cursors view)] [painted painted] [missing '()])
      (if (null? cursors)
          (append (reverse missing)
                  (map (lambda (r) (list 'extra (rectangle-x r) (rectangle-y r))) painted))
          (let* ([p (views:cursor-point (car cursors))]
                 [want (views-test/settled:evaluate page
                         (views-test/reader:call "caret" id source p (views:cursor-side (car cursors)) stops))])
            (if (pair? want)
                (let* ([field (lambda (name) (cdr (assoc name want)))]
                       [at? (lambda (r)
                              (and (< (abs (- (rectangle-x r) (field "x"))) 2.5)
                                   (< (field "top") (+ (rectangle-y r) (/ (rectangle-height r) 2)) (field "bottom"))))]
                       [found (find at? painted)])
                  (if found
                      (loop (cdr cursors) (remq found painted) missing)
                      (loop (cdr cursors) painted (cons (list 'missing p) missing))))
                (loop (cdr cursors) painted missing)))))))
