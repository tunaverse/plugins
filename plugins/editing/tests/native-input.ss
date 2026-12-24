#!tuna
(import (tuna) (test) (test-user) (test-runner) (web) (keys) (layout) (views) (buffers) (document) (editing)
        (editing-test scene))

(define (view) (layout:selected-view))

(define (end p) (vector (string-append "t" (number->string p)) 0))

(define (post! item)
  (web:post-input! (test-user:client) (cons (cons "view" (views:view-mark (view))) item)))

(define (edit! from to text)
  (post! (list '("type" . "edit") (cons "text" text) (cons "range" (vector from to)))))

(define (select! anchor head)
  (post! (list '("type" . "select") (cons "anchor" anchor) (cons "head" head))))

(define (messages thunk)
  (map (lambda (c) (list (condition-who c) (condition-message c))) (test-runner:reports-during thunk)))

(test "an edit replaces the range it names, leaving point after its text, and is undone in one step"
  (editing-test/scene:show! "recieve it" 3)
  (edit! (end 1) (end 8) "receive")
  (test-user:settle)
  (check-equal? '("receive it" ((8 #f))) (editing-test/scene:state))
  (test-user:press! "C-/")
  (check-equal? "recieve it" (editing-test/scene:text)))

(test "an edit that names no range is no input of its type, and changes nothing"
  (editing-test/scene:show! "say " 5)
  (check-equal? '((editing:edit-input "not an input of this type"))
    (messages (lambda () (post! '(("type" . "edit") ("text" . "Apple"))) (test-user:settle))))
  (check-equal? "say " (editing-test/scene:text)))

(test "a select moves point to its head and the mark to its anchor, and ends that meet set no mark"
  (editing-test/scene:show! "hello world" 1)
  (select! (end 2) (end 5))
  (test-user:settle)
  (check-equal? '((5 2)) (editing-test/scene:cursors))
  (select! (end 7) (end 7))
  (test-user:settle)
  (check-equal? '((7 #f)) (editing-test/scene:cursors)))

(test "an end the page could not name is refused, and the input sent after it is not run"
  (editing-test/scene:show! "hello" 1)
  (check-equal? '((views:input-position "the page could not name the place in the text it showed, so 1 input typed after it was not run"))
    (messages
      (lambda ()
        (edit! 'null (end 3) "x")
        (post! '(("type" . "key") ("name" . "y")))
        (test-user:settle))))
  (check-equal? "hello" (editing-test/scene:text)))

(test "an edit of text that changed after the page drew it is refused"
  (editing-test/scene:show! "hello world" 1)
  (let ([mark (views:view-mark (view))])
    (buffers:replace! (views:buffer (view)) 2 4 "EL")
    (check-equal? '((views:input-position "the text it names has changed"))
      (messages
        (lambda ()
          (web:post-input! (test-user:client) (list (cons "view" mark) '("type" . "edit") '("text" . "x")
                                                     (cons "range" (vector (end 2) (end 4)))))
          (test-user:settle))))
    (check-equal? "hELlo world" (editing-test/scene:text))))

(test "an edit that comes while a prefix key waits is refused, saying so"
  (editing-test/scene:show! "hello" 1)
  (test-user:press! "C-x")
  (check-equal? '((editing:edit-input "an edit came where keys are taken: a prefix key was pending"))
    (messages (lambda () (edit! (end 1) (end 2) "x") (test-user:settle))))
  (check-equal? "hello" (editing-test/scene:text))
  (test-runner:reports-during (lambda () (test-user:press! "C-g"))))

(test "an edit of a read-only buffer runs, and fails as the buffer's"
  (let ([b (editing-test/scene:show! "hello" 1)])
    (buffers:set-read-only! b #t)
    (check-equal? 1 (length (messages (lambda () (edit! (end 1) (end 2) "x") (test-user:settle)))))
    (check-equal? "hello" (editing-test/scene:text))
    (buffers:set-read-only! b #f)))
