#!tuna
(import (tuna) (test) (test-user) (test-runner) (tables) (web) (keys) (layout) (views) (buffers) (document) (editing)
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

(define (type-at! mark place text)
  (web:post-input! (test-user:client) (list (cons "view" mark) '("type" . "edit") (cons "text" text) (cons "range" (vector place place)))))

(test "text typed at a caret whose text went before it ran goes where point is, as a key would, and the text typed after it follows it"
  (editing-test/scene:show! "hello world" 9)
  (let ([mark (views:view-mark (view))])
    (buffers:replace! (views:buffer (view)) 1 12 "new\n")
    (views:set-point! (view) 4)
    (check-equal? '()
      (messages
        (lambda ()
          (type-at! mark (end 9) "a word")
          (type-at! mark (end 9) ", and on")
          (test-user:settle))))
    (check-equal? "newa word, and on\n" (editing-test/scene:text))))

(test "text typed at a caret the page could not name is refused"
  (editing-test/scene:show! "hello" 1)
  (check-equal? '((views:typed-position "the page could not name the place in the text it showed"))
    (messages (lambda () (edit! 'null 'null "x") (test-user:settle))))
  (check-equal? "hello" (editing-test/scene:text)))

(test "text typed at a caret put in text that had changed is refused as the caret was, and so is text typed after it; the next is typed where the cursor is"
  (editing-test/scene:show! "hello world" 9)
  (let ([mark (views:view-mark (view))])
    (define (refused! . item) (messages (lambda () (web:post-input! (test-user:client) (cons (cons "view" mark) item)) (test-user:settle))))
    (buffers:replace! (views:buffer (view)) 7 12 "WORLD")
    (views:set-point! (view) 1)
    (check-equal? '((views:selected-position "the text it names has changed"))
      (refused! '("type" . "select") (cons "anchor" (end 9)) (cons "head" (end 9))))
    (let ([n 0])
      (define plain (tables:ref web:input-handlers "edit"))
      (tables:set! web:input-handlers "edit" (lambda (client item) (set! n (web:input-number)) (plain client item)))
      (check-equal? '((editing:edit-input "the text the cursor was put in has changed"))
        (refused! '("type" . "edit") '("text" . "a word") (cons "range" (vector (end 9) (end 9)))))
      (let ([after (vector n 6 "a word")])
        (check-equal? '((editing:edit-input "the text the cursor was put in has changed"))
          (refused! '("type" . "edit") '("text" . " more") (cons "range" (vector after after)))))
      (tables:set! web:input-handlers "edit" plain))
    (check-equal? "hello WORLD" (editing-test/scene:text))
    (edit! (end 1) (end 1) "Oh, ")
    (test-user:settle)
    (check-equal? "Oh, hello WORLD" (editing-test/scene:text))))
