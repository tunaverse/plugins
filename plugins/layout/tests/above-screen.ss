#!tuna
(import (tuna) (test) (test-runner) (test-user) (layout) (haml) (tables))

(define phone (test-user:client))

(define (page-classes client)
  (map (lambda (e) (test-user:element-attribute e "class"))
       (filter (lambda (e) (and (pair? e) (symbol? (car e)) (not (eq? (car e) '\x40;))))
               (cddr (car (test-user:elements (test-user:screen client) "layout-page"))))))

(define (entry class) (lambda (client) (haml (:div ([class class])))))

(test "each entry of layout:above-screen draws above the screen for each client, in the order first set, #f draws nothing, and what is below stays below"
  (let ([other (test-user:open-client)])
    (tables:set! layout:below-screen 'below (entry "below"))
    (tables:set! layout:above-screen 'second (lambda (client) (and (eq? client phone) ((entry "second") client))))
    (tables:set! layout:above-screen 'first (entry "first"))
    (test-user:settle)
    (check-equal? '("second" "first" "layout-page-screen" "below") (page-classes phone))
    (check-equal? '("first" "layout-page-screen" "below") (page-classes other))
    (for-each (lambda (name) (tables:remove! layout:above-screen name)) '(second first))
    (tables:remove! layout:below-screen 'below)
    (test-user:settle)
    (check-equal? '("layout-page-screen") (page-classes phone))))

(test "an entry that raises is reported once and left out, also beside one of the same name in the other table, while the screen and the other entries draw"
  (let ([broken (lambda (client) (error 'broken "it broke"))])
    (tables:set! layout:above-screen 'broken broken)
    (tables:set! layout:below-screen 'broken broken)
    (tables:set! layout:above-screen 'fine (entry "fine"))
    (check-equal? '("it broke" "it broke")
      (map condition-message (test-runner:reports-during (lambda () (test-user:settle) (test-user:settle)))))
    (check-equal? '("fine" "layout-page-screen") (page-classes phone))
    (tables:remove! layout:below-screen 'broken)
    (for-each (lambda (name) (tables:remove! layout:above-screen name)) '(broken fine))
    (test-user:settle)))

(test "an entry that is no procedure, or returns no HTML, is reported as its table's"
  (tables:set! layout:above-screen 'word 'above)
  (tables:set! layout:above-screen 'number (lambda (client) 5))
  (check-equal? '((layout:above-screen "not a procedure") (layout:above-screen "returned what is not HTML or #f"))
    (map (lambda (c) (list (condition-who c) (condition-message c)))
         (test-runner:reports-during (lambda () (test-user:settle)))))
  (for-each (lambda (name) (tables:remove! layout:above-screen name)) '(word number))
  (test-user:settle))

(test "the error screen layout draws when its screen raises keeps what is drawn above it"
  (tables:set! layout:above-screen 'fine (entry "fine"))
  (let ([fail (lambda (screen client) (error 'test "no screen"))])
    (advice-add! layout:screen fail)
    (test-runner:reports-during (lambda () (test-user:settle)))
    (check-equal? '("fine" "layout-page-screen") (page-classes phone))
    (check (pair? (test-user:elements (test-user:screen phone) "layout-error")))
    (advice-remove! layout:screen fail))
  (tables:remove! layout:above-screen 'fine)
  (test-user:settle))
