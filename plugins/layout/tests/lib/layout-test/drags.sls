#!tuna
(plugin (layout-test drags))
(import (web) (json) (test-user))

(define (questions client)
  (map (lambda (e) (string->json (test-user:element-attribute e "drag")))
       (test-user:elements-with (test-user:screen client) "drag")))

(define (drawn? client) (pair? (questions client)))

;; What a client does with a screen: it answers each drag question the
;; screen draws, once, with what REPLY makes of the question less its
;; number, as a page's split answers the question it is drawn.
(define (answering reply)
  (let ([answered (make-eqv-hashtable)])
    (lambda (client)
      (fold-left
        (lambda (any? question)
          (let ([q (cdr (assoc "q" question))])
            (cond
              [(hashtable-contains? answered q) any?]
              [else
               (hashtable-set! answered q #t)
               (web:post-report! client
                 (list (cons "type" "drag") (cons "q" q)
                       (cons "changes" (reply (remp (lambda (field) (equal? (car field) "q")) question)))))
               #t])))
        #f (questions client)))))
