(import (tuna) (test) (test-user) (test-runner) (views) (buffers) (document) (layout) (layout-split) (keys) (web)
        (flash) (flash-test) (views-test page))

;; A page whose views each answer as the test says: with every range
;; marked in it as showing, that it cannot tell, or only when the test
;; lets it. ROUNDS notes, for each screen that brought questions not seen
;; before, how many it brought.
(define manner (make-eq-hashtable))
(define waiting '())
(define asked (make-eqv-hashtable))
(define rounds '())

(define (show-all! client view q element)
  (web:post-report! client
    `(("type" . "view") ("id" . ,(views:id view)) ("q" . ,q) ("state" . "ok")
      ("result" . ,(list->vector
                     (fold-right (lambda (i acc) (if (and (pair? acc) (= i (car acc))) acc (cons i acc)))
                                 '()
                                 (list-sort < (map (lambda (m) (string->number (car m))) (views-test/page:watched element)))))))))

(define (answer-questions! client)
  (let ([fresh (filter (lambda (e) (not (hashtable-contains? asked (cdr (assoc "q" (views-test/page:read-json (test-user:element-attribute e "question")))))))
                       (test-user:elements-with (test-user:screen client) "question"))])
    (unless (null? fresh)
      (set! rounds (cons (length fresh) rounds)))
    (fold-left
      (lambda (answered? e)
        (let ([q (cdr (assoc "q" (views-test/page:read-json (test-user:element-attribute e "question"))))]
              [view (views:find (string->number (test-user:element-attribute e "data-view")))])
          (hashtable-set! asked q #t)
          (case (eq-hashtable-ref manner view 'shows)
            [(shows) (show-all! client view q e) #t]
            [(unsupported)
             (web:post-report! client `(("type" . "view") ("id" . ,(views:id view)) ("q" . ,q) ("state" . "unsupported")))
             #t]
            [else (set! waiting (cons (list view q e) waiting)) answered?])))
      #f fresh)))

(define page (test-user:open-client (lambda (name value) 'null) answer-questions!))

(define (release! view)
  (let ([held (assq view waiting)])
    (set! waiting (remq held waiting))
    (show-all! page view (cadr held) (caddr held))
    (test-user:settle)))

(define (split-with! text)
  (let ([before (layout:views)])
    (test-user:press! page "C-x 2")
    (let ([new (find (lambda (v) (not (memq v before))) (layout:views))])
      (views:set-buffer! new (buffers:make (buffers:free-name "*other*") text))
      (test-user:settle)
      new)))

(flash-test:show! "one fox\n|two fig\n")
(define first (flash-test:view))
(define second (split-with! "three fan\nmore fee\n"))
(define third (split-with! "some fog\n"))
(layout:select! first)
(test-user:settle)

(define (lines view) (flash-test:lines page view))

(define (at view offset)
  (document:position (buffers:document (views:buffer view)) offset (document:unit characters)))

(define (quit!)
  (test-user:press! page "C-g")
  (test-user:settle))

(test "a jump asks every view in the one screen its key draws, and labels each view's matches once all have answered"
  (set! rounds '())
  (test-user:press! page "C-c ; f")
  (test-user:settle)
  (check-equal? '(3) rounds)
  (check-equal? '(("one {s}fox" "two {d}fig" "") ("three {j}fan" "more {k}fee" "") ("some {f}fog" ""))
                (map lines (list first second third)))
  (check-equal? "Flash [f] (5): " (flash-test:prompt page))
  (quit!))

(test "with one view slow and one whose page cannot tell, no label shows until the slow view answers; then the views that were read are labelled, the prompt counts the one that was not, and a label's key goes to its match"
  (eq-hashtable-set! manner second 'later)
  (eq-hashtable-set! manner third 'unsupported)
  (set! rounds '())
  (test-user:press-together! page "C-c ; f")
  (test-user:settle)
  (check-equal? '(3) rounds)
  (check-equal? '(("one fox" "two fig" "") ("three fan" "more fee" "") ("some fog" "")) (map lines (list first second third)))
  (release! second)
  (check-equal? '(("one {s}fox" "two {d}fig" "") ("three {f}fan" "more {j}fee" "") ("some fog" ""))
                (map lines (list first second third)))
  (check-equal? "Flash [f] (4) [1 view not read]: " (flash-test:prompt page))
  (test-user:press! page "f")
  (test-user:settle)
  (check-equal? (list second (at second 6)) (list (layout:selected-view) (views:point second)))
  (layout:select! first)
  (eq-hashtable-delete! manner second)
  (eq-hashtable-delete! manner third)
  (test-user:settle))

(test "an edit made while the page answers leaves its view labelled where the matches now stand: a label's key goes to the moved match, and a match the edit took is no target"
  (eq-hashtable-set! manner second 'later)
  (test-user:press-together! page "C-c ; f")
  (test-user:settle)
  (let ([b (views:buffer second)])
    (buffers:replace! b 1 1 "zz ")
    (let ([f (at second 18)])
      (buffers:replace! b f (+ f 1) ""))
    (test-user:settle)
    (release! second)
    (check-equal? '("zz three {j}fan" "more ee" "") (lines second))
    (check-equal? "Flash [f] (4): " (flash-test:prompt page))
    (test-user:press! page "j")
    (test-user:settle)
    (check-equal? (list second (at second 9)) (list (layout:selected-view) (views:point second))))
  (layout:select! first)
  (eq-hashtable-delete! manner second)
  (test-user:settle))

(test "on a page that cannot tell what shows, a jump labels nothing, says how many views were not read, goes on, and ends at its quit"
  (let ([plain (test-user:client)])
    (test-user:press! plain "C-c ; f")
    (test-user:settle)
    (check-equal? '(("one fox" "two fig" "") ("zz three fan" "more ee" "") ("some fog" ""))
                  (map (lambda (view) (flash-test:lines plain view)) (list first second third)))
    (check-equal? "Flash [f] (0) [3 views not read]: " (flash-test:prompt plain))
    (test-user:press! plain "o")
    (check-equal? "Flash [fo] (0) [2 views not read]: " (flash-test:prompt plain))
    (check (flash-test:quitting! plain "C-g"))))
