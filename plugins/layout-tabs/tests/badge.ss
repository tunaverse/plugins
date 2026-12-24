#!tuna
(import (tuna) (test) (test-user) (options) (layout) (layout-split) (layout-tabs) (views) (buffers) (layout-tabs-test parts))

(define set-parts! layout-tabs-test/parts:set-parts!)

(define (fresh name) (views:make (or (buffers:find name) (buffers:make name (string-append name "\n")))))

(define (atom view . attributes)
  (views:view (cons* (cons 'view (views:id view)) (cons 'buffer (buffers:name (views:buffer view))) attributes)))

(define (elements class)
  (test-user:settle)
  (test-user:elements (test-user:screen) class))

(define (badges)
  (map (lambda (tab)
         (let ([badge (test-user:elements tab "layout-tabs-badge")] [label (car (test-user:elements tab "layout-tabs-label"))])
           (list (and (pair? badge) (test-user:element-text (car badge))) (test-user:element-attribute label "aria-label"))))
       (elements "tab")))

(define (set-badge! view badge) (buffers:with-buffer (views:buffer view) (options:set-local! layout-tabs:badge badge)))

(define (show! labels proc)
  (let ([user (fresh "user")] [a (fresh "a")] [b (fresh "b")] [c (fresh "c")])
    (set-parts!
      (layout-split:container '((direction . row)) (atom user)
        (layout-tabs:container (list (cons 'labels labels) '(strip . left) '(collapsible . #t))
          (atom a '(title . "Files"))
          (layout:region '((title . "Changes"))
            (layout-split:container '((direction . column) (headers . #t)) (atom b) (atom c '(collapsed . #t)))))))
    (layout:select! user)
    (proc user a b c)))

(define plain '((#f "Files") (#f "Changes")))

(test "a badge shows on its view's tab, which a screen reader names with it, and changes and goes, with its panel closed, behind another tab, or collapsed under a header"
  (show! 'icon
    (lambda (user a b c)
      (check-equal? plain (badges))
      (layout-tabs:set-collapsed! (layout:parent (layout:view-node a)) #t)
      (set-badge! a "3")
      (check-equal? '(("3" "Files, 3") (#f "Changes")) (badges))
      (layout:select! b)
      (layout:select! user)
      (set-badge! a "12")
      (set-badge! c "7")
      (check-equal? '(("12" "Files, 12") ("7" "Changes, 7")) (badges))
      (set-badge! b "1")
      (check-equal? '(("12" "Files, 12") ("1" "Changes, 1")) (badges))
      (for-each (lambda (view) (set-badge! view #f)) (list a b c))
      (check-equal? plain (badges)))))

(test "a badge is inside its tab's icon, and beside the title of a tab that draws none"
  (show! 'icon
    (lambda (user a b c)
      (set-badge! a "3")
      (check-equal? 1 (length (test-user:elements (car (elements "layout-tabs-icon")) "layout-tabs-badge")))))
  (show! 'title
    (lambda (user a b c)
      (check-equal? '(() (("3" "Files, 3") (#f "Changes"))) (list (elements "layout-tabs-icon") (badges)))
      (set-badge! a #f))))

(test "a badge is a string or #f"
  (check-raises assertion-violation? (options:set! layout-tabs:badge 3)))
