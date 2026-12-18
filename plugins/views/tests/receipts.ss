(import (tuna) (test) (test-user) (test-runner) (tables) (web) (layout) (views) (buffers) (document) (editing-test scene))

(define client (test-user:client))

(define b (editing-test/scene:show! "hello world\n" 1))

(define v (layout:selected-view))


(define (text) (document:text (buffers:document b)))

;; The number of the last input that replaced text.
(define posted #f)
(define (post! item)
  (web:post-input! client item)
  (test-user:settle)
  posted)

(tables:set! web:input-handlers "test-replace"
  (lambda (c item)
    (let ([field (lambda (name) (cdr (assoc name item)))])
      (set! posted (web:input-number))
      (views:call-with-view v
        (lambda ()
          (buffers:replace! b (field "from") (field "to") (field "text"))
          (when (assoc "again" item) (buffers:replace! b (field "from") (field "from") "!")))))))

(define resolved #f)

(tables:set! web:input-handlers "test-resolve"
  (lambda (c item)
    (set! resolved
      (guard (e [(error? e) (condition-message e)])
        (views:input-position v item (cdr (assoc "end" item)) (and (assoc "after" item) #t))))))

(define (insert! from to text . again)
  (post! `(("type" . "test-replace") ("from" . ,from) ("to" . ,to) ("text" . ,text) ,@(if (null? again) '() '(("again" . #t))))))

(define (resolve endpoint . end?)
  (test-runner:reports-during
    (lambda () (post! `(("type" . "test-resolve") ("view" . ,(views:view-mark v)) ("end" . ,endpoint) ,@(if (null? end?) '() '(("after" . #t)))))))
  resolved)

(define (refused? r) (and (string? r) #t))

(test "a place in text an input inserted is named by the input, and followed through the edits since"
  (let ([n (insert! 7 7 "big ")])
    (check-equal? "hello big world\n" (text))
    (check-equal? 10 (resolve (vector n 3 "big ")))
    (buffers:replace! b 1 1 "oh, ")
    (check-equal? 14 (resolve (vector n 3 "big ")))))

(test "a place that ends a range keeps to the text before it as text is put in or taken out after it"
  (set! b (editing-test/scene:show! "hello world\n" 1))
  (set! v (layout:selected-view))
  (let ([n (insert! 7 7 "abc")])
    (buffers:replace! b 10 10 "Z")
    (check-equal? 11 (resolve (vector n 3 "abc")))
    (check-equal? 10 (resolve (vector n 3 "abc") #t))
    (buffers:replace! b 10 11 "")
    (check-equal? 10 (resolve (vector n 3 "abc") #t))
    (buffers:replace! b 9 10 "")
    (check-equal? #t (refused? (resolve (vector n 3 "abc") #t)))))

(test "a place the page named in the text a screen drew ends a range at the text before it"
  (set! b (editing-test/scene:show! "hello world\n" 1))
  (set! v (layout:selected-view))
  (let ([mark (views:view-mark v)])
    (buffers:replace! b 6 7 "")
    (set! resolved #f)
    (check-equal? 6 (begin
                      (test-runner:reports-during
                        (lambda () (post! `(("type" . "test-resolve") ("view" . ,mark) ("end" . #("t6" 0)) ("after" . #t)))))
                      resolved))
    (test-runner:reports-during
      (lambda () (post! `(("type" . "test-resolve") ("view" . ,mark) ("end" . #("t6" 0))))))
    (check-equal? #t (refused? resolved))))

(test "a place in text the input did not insert as the page showed it is refused"
  (let ([n (insert! 1 1 "abc")])
    (check-equal? #t (refused? (resolve (vector n 1 "abd"))))
    (check-equal? #t (refused? (resolve (vector n 4 "abc"))))
    (check-equal? #t (refused? (resolve (vector (+ n 1000) 1 "abc"))))))

(test "a place in text an input inserted is refused when the input edited the buffer again"
  (let ([n (insert! 1 1 "xyz" #t)])
    (check-equal? #t (refused? (resolve (vector n 1 "xyz"))))))

(test "a place in text an input inserted is refused once that text is gone"
  (let ([n (insert! 1 1 "gone")])
    (buffers:replace! b 1 5 "")
    (check-equal? #t (refused? (resolve (vector n 2 "gone"))))))

(test "a place in text an input inserted is refused once the view shows the buffer anew"
  (let ([n (insert! 1 1 "shown")])
    (let ([other (buffers:make (buffers:free-name "*other*") "other\n")])
      (views:set-buffer! v other)
      (views:set-buffer! v b)
      (test-user:settle)
      (check-equal? #t (refused? (resolve (vector n 2 "shown")))))))

(test "a client keeps what its last 64 inputs inserted"
  (let ([first (insert! 1 1 "a")])
    (do ([i 0 (+ i 1)]) ((= i 64)) (insert! 1 1 "b"))
    (check-equal? #t (refused? (resolve (vector first 1 "a"))))
    (check-equal? #t (fixnum? (resolve (vector posted 1 "b"))))))
