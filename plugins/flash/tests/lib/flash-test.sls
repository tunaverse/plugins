#!tuna
(import (test-user) (test-runner) (views) (buffers) (document) (layout) (keys) (echo-area) (haml) (web) (flash)
        (views-test page))

;; A user's page says which marks of a watch show; this one shows the
;; whole of a view unless a test gives the range, and in it, of a line a
;; side names, only what lies between its left and right edges.
(define %ranges (make-weak-eq-hashtable))

(define show-range!
  (case-lambda
    [(view start end) (show-range! view start end '())]
    [(view start end sides) (eq-hashtable-set! %ranges view (list start end sides))]))

(define (show-all! view) (eq-hashtable-delete! %ranges view))

(define (%field alist key) (let ([e (assoc key alist)]) (and e (cdr e))))

(define (%at mark) (and (pair? mark) (%field mark "at")))

(define (%shows? v start end)
  (let ([shown (or (eq-hashtable-ref %ranges v #f) (let-values ([(lo hi) (views:bounds v)]) (list lo hi '())))]
        [doc (buffers:document (views:buffer v))])
    (and (< start (cadr shown)) (< (car shown) end)
         (for-all
           (lambda (side)
             (let* ([line (document:line doc (%at (%field side "line")))]
                    [ls (document:line-start doc line)]
                    [le (if (= line (document:line doc (document:length doc))) (document:length doc) (document:line-start doc (+ line 1)))])
               (or (<= end ls) (<= le start)
                   (and (not (member (%field side "beyond") '("left" "right")))
                        (< start (or (%at (%field side "right")) le))
                        (< (or (%at (%field side "left")) ls) end)))))
           (caddr shown)))))

(define (%answer-watches! client)
  (fold-left
    (lambda (answered? e)
      (let* ([question (views-test/page:read-json (test-user:element-attribute e "question"))] [q (cdr (assoc "q" question))]
             [v (views:find (string->number (test-user:element-attribute e "data-view")))])
        (if (or (not (equal? "shown" (cdr (assoc "kind" question)))) (member (cons client q) %watches))
            answered?
            (begin
              (set! %watches (cons (cons client q) %watches))
              (web:post-report! client
                (list (cons "type" "view") (cons "id" (views:id v)) (cons "q" q) (cons "state" "ok")
                      (cons "result"
                            (list->vector
                              (fold-left (lambda (acc i) (if (memv i acc) acc (append acc (list i))))
                                         '()
                                         (list-sort <
                                           (map (lambda (m) (string->number (car m)))
                                                (filter (lambda (m) (%shows? v (cadr m) (caddr m)))
                                                        (views-test/page:watched e)))))))))
              #t))))
    #f
    (test-user:elements-with (test-user:screen client) "question")))

;; A client numbers its own questions, so a watch is known by both.
(define %watches '())

(define (%open)
  (letrec ([client (test-user:open-client (lambda (name value) 'null) (lambda (c) (%answer-watches! client)))])
    client))

(define %user (%open))

(define (user) %user)

(define (open-user) (%open))

(define press!
  (case-lambda
    [(keys) (test-user:press! %user keys)]
    [(client keys) (test-user:press! client keys)]))

(define (view) (layout:selected-view))

(define quitting!
  (case-lambda
    [(keys) (quitting! %user keys)]
    [(client keys)
     (and (null? (test-runner:reports-during (lambda () (test-user:press! client keys))))
          (not (prompt client)))]))

(define show!
  (case-lambda
    [(text) (test-user:show! text) (test-user:settle)]
    [(text point-mark) (test-user:show! text point-mark) (test-user:settle)]))

(define (text) (test-user:text))

(define (position offset)
  (document:position (buffers:document (views:buffer (view))) offset (document:unit characters)))

(define prompt
  (case-lambda
    [() (keys:prompt %user)]
    [(client) (keys:prompt client)]))

(define (%view-element client v)
  (let ([id (number->string (views:id v))])
    (find (lambda (e) (equal? id (test-user:element-attribute e "data-view")))
          (test-user:elements-with (test-user:screen client) "data-view"))))

(define (%children e)
  (let ([rest (cdr e)])
    (if (and (pair? rest) (pair? (car rest)) (eq? (caar rest) '\x40;)) (cdr rest) rest)))

(define lines
  (case-lambda
    [() (lines %user (view))]
    [(v) (lines %user v)]
    [(client v)
     (let ([e (%view-element client v)])
       (if e
           (map (lambda (line)
                  (call-with-string-output-port
                    (lambda (p)
                      (let walk ([node line])
                        (cond
                          [(string? node) (put-string p node)]
                          [(pair? node)
                           (let ([label (test-user:element-attribute node "data-flash-label")])
                             (when label (put-string p (string-append "{" label "}")))
                             (for-each walk (%children node)))])))))
                (filter (lambda (l) (test-user:element-attribute l "data-tuna-at")) (test-user:elements e "line")))
           '()))]))

(define faced
  (case-lambda
    [() (faced %user (view))]
    [(client v)
     (let ([e (%view-element client v)])
       (if e
           (map (lambda (f) (list (test-user:element-attribute f "data-face") (test-user:element-text f)))
                (test-user:elements-with e "data-face"))
           '()))]))

(define with-attribute
  (case-lambda
    [(name) (with-attribute %user (view) name)]
    [(client v name)
     (let ([e (%view-element client v)])
       (if e (test-user:elements-with e name) '()))]))

(define (word-text node) (document:node-attribute node 'text ""))

(define (draw-word node view) (haml (:span (word-text node))))

(buffers:define-kind page (content nodes))
(buffers:define-kind para)
(buffers:define-kind quiet (stops none))
(buffers:define-kind word (content atom) (text word-text) (draw draw-word))

(define (show-buffer! b)
  (views:set-buffer! (view) b)
  (views:set-point! (view) 0)
  (test-user:settle))

(keys:bind! keys:global "C-c ;" flash:jump)
