#!tuna
(import (tuna) (test) (test-user) (views) (buffers) (document) (web) (undo) (options) (editing) (editing-test scene))

(editing-test/scene:take-said!)

;; TEXT with point at |. Each [text;tail] is an element whose [ and ;tail]
;; are markup no cursor put in it shows.
(define (show! text)
  (let* ([b (begin (editing-test/scene:show-marked! text) (views:buffer (editing-test/scene:view)))]
         [text (document:text (buffers:document b))] [n (string-length text)])
    (define (add! start end value) (buffers:add-span! (buffers:layer b views:markup) start end value))
    (views:set-option! (editing-test/scene:view) views:hide-markup? #t)
    (let loop ([i 0] [open #f] [tail #f])
      (when (< i n)
        (let ([p (+ i 1)])
          (case (string-ref text i)
            [(#\[) (add! p (+ p 1) 'hidden) (loop (+ i 1) p #f)]
            [(#\;) (loop (+ i 1) open p)]
            [(#\]) (add! tail (+ p 1) 'hidden) (add! open (+ p 1) 'none) (loop (+ i 1) #f #f)]
            [else (loop (+ i 1) open tail)]))))
    (test-user:settle)))

(define (after text keys)
  (show! text)
  (test-user:press! keys)
  (test-user:text))

(test "DEL after a hidden range deletes the character seen before it, and C-d before one the character seen after it"
  (check-equal? "a [tex|;xy] c" (after "a [text;xy]| c" "DEL"))
  (check-equal? "a |[ext;xy] c" (after "a |[text;xy] c" "C-d"))
  (check-equal? "a |[ext;xy] c" (after "a |[text;xy] c" "<delete>")))

(test "from its other end too, and C-d leaves the cursor at the end it was at"
  (check-equal? "a|[text;xy] c" (after "a [|text;xy] c" "DEL"))
  (check-equal? "a [text|;xy]c" (after "a [text|;xy] c" "C-d"))
  (check-equal? "a [text;xy]|c" (after "a [text;xy]| c" "C-d")))

(test "with a count they pass over hidden markup, but take that of an element they take whole"
  (check-equal? "|[xt;xy] c" (after "|a [text;xy] c" "C-u 4 C-d"))
  (check-equal? "| c" (after "a [text;xy]| c" "C-u 6 DEL")))

(test "where nothing seen lies before a hidden range, DEL deletes nothing and says it is at the start"
  (show! "[a;x]| c")
  (check-equal? '(() "[|;x] c") (list (editing-test/scene:press-reports! "DEL") (test-user:text))))

(test "words are found and killed past hidden markup, which goes only with the last word"
  (check-equal? "a [|text;xy] c" (after "a [text;xy]| c" "M-b"))
  (check-equal? "a [one |;xy] c" (after "a [one two;xy]| c" "M-DEL"))
  (check-equal? '("two") (editing-test/scene:kills 1))
  (check-equal? "a [| two;xy] c" (after "a |[one two;xy] c" "M-d"))
  (check-equal? "a | c" (after "a [text;xy]| c" "M-DEL"))
  (check-equal? '("[text;xy]") (editing-test/scene:kills 1))
  (check-equal? "a | c" (after "a |[one two;xy] c" "M-d M-d"))
  (check-equal? '("one[ two;xy]") (editing-test/scene:kills 1))
  (check-equal? "a [TEXT;xy]| c" (after "a [text;xy]| c" "M-- M-u")))

(test "C-k kills across an element, its hidden markup with it"
  (check-equal? "a |" (after "a |[text;xy] c" "C-k"))
  (check-equal? '("[text;xy] c") (editing-test/scene:kills 1)))

(test "a region holds the hidden markup in it, killed or deleted"
  (check-equal? "a|c" (after "a| [text;xy] c" "C-SPC C-u 6 C-f C-w"))
  (check-equal? '(" [text;xy] ") (editing-test/scene:kills 1))
  (check-equal? "a|c" (after "a| [text;xy] c" "C-SPC C-u 6 C-f DEL")))

(test "a region over all the text of an element takes the element, killed, copied or deleted, whichever side of its markup it ends at"
  (check-equal? "a | c" (after "a |[text;xy] c" "C-SPC C-u 4 C-f C-w"))
  (check-equal? '("[text;xy]") (editing-test/scene:kills 1))
  (check-equal? "a | c" (after "a [text;xy]| c" "C-SPC C-u 4 C-b C-w"))
  (check-equal? "a | c" (after "a [text;xy]| c" "C-SPC C-u 4 C-b DEL"))
  (check-equal? "a [text;xy] c" (begin (show! "a |[text;xy] c") (test-user:press! "C-SPC C-u 4 C-f M-w") (editing-test/scene:text)))
  (check-equal? '("[text;xy]") (editing-test/scene:kills 1))
  (check-equal? "a [text;xy]| c" (after "a |[text;xy] c" "C-SPC C-u 4 C-f C-w C-y")))

(test "what is typed over all the text of an element, or a character deleted, leaves the element"
  (options:set! editing:delete-selection #t)
  (check-equal? "a [z|;xy] c" (after "a |[text;xy] c" "C-SPC C-u 4 C-f z"))
  (options:unset! editing:delete-selection)
  (check-equal? "a [|;xy] c" (after "a [t;xy]| c" "DEL")))

(test "a region over part of an element, from either end of its hidden markup, takes the text seen and no markup"
  (check-equal? "a [te|;xy]c" (after "a [te|xt;xy] c" "C-SPC C-u 3 C-f C-w"))
  (check-equal? '("xt ") (editing-test/scene:kills 1)))

(test "a region of hidden markup alone, which no one sees, deletes as no region does"
  (show! "a [text;xy]| c")
  (views:set-mark! (editing-test/scene:view) 8)
  (test-user:press! "DEL")
  (check-equal? "a [tex|;xy] c" (test-user:text)))

(test "C-t swaps no character with one it cannot show"
  (show! "a [text;xy]| c")
  (check-equal? '((editing:transpose-chars "no two characters to transpose")) (editing-test/scene:press-reports! "C-t"))
  (check-equal? "a [text;xy]| c" (test-user:text)))

;; The [x] is drawn as BOX.
(define (show-box! point)
  (let ([b (editing-test/scene:show! "a [x] b" point)])
    (views:set-option! (editing-test/scene:view) views:hide-markup? #t)
    (buffers:set-spans! (buffers:layer b views:markup) 1 8 '((3 6 none) (3 6 ((hidden . "BOX")))))))

(define (after-box point keys)
  (show-box! point)
  (editing-test/scene:reports-during (lambda () (test-user:press! keys)))
  (test-user:text))

(test "what is drawn in markup's place goes whole, from either side, and holds no word"
  (check-equal? "a | b" (after-box 6 "DEL"))
  (check-equal? "a | b" (after-box 3 "C-d"))
  (check-equal? "a [x] b|" (after-box 3 "M-f"))
  (check-equal? "|a [x] b" (after-box 6 "M-b"))
  (check-equal? "a [x]| b" (after-box 6 "C-t")))

(define (edit! from to text)
  (web:post-input! (test-user:client)
    (list (cons "view" (views:view-mark (editing-test/scene:view))) '("type" . "edit") (cons "text" text)
          (cons "range" (vector (vector (format "t~a" from) 0) (vector (format "t~a" to) 0)))))
  (test-user:settle))

(test "an edit a page makes over hidden markup, as an erasure a correction or typing over the region, leaves the markup, but that of an element it takes whole"
  (show! "a [text;xy]| c")
  (edit! 7 12 "")
  (check-equal? "a [tex|;xy] c" (test-user:text))
  (show! "a [text;xy]| c")
  (edit! 1 12 "b")
  (check-equal? "b| c" (test-user:text))
  (show! "a [text;xy]| c")
  (edit! 5 12 "b")
  (check-equal? "a [tb|;xy] c" (test-user:text))
  (test-user:press! "C-/")
  (check-equal? "a [text;xy] c" (editing-test/scene:text))
  (show! "a [text;xy]| c")
  (edit! 4 8 "")
  (check-equal? "a | c" (test-user:text))
  (show! "a [text;xy]| c")
  (edit! 4 8 "b")
  (check-equal? "a [b|;xy] c" (test-user:text))
  (show! "|a [text;xy] c")
  (test-user:press! "C-SPC C-e")
  (edit! 1 14 "")
  (check-equal? "|" (test-user:text)))

(define (first-line)
  (test-user:element-text (car (test-user:elements (test-user:screen (test-user:client)) "line"))))

(define (select! anchor head)
  (web:post-input! (test-user:client)
    (list (cons "view" (views:view-mark (editing-test/scene:view))) '("type" . "select")
          (cons "anchor" (vector (format "t~a" anchor) 0)) (cons "head" (vector (format "t~a" head) 0))))
  (test-user:settle))

;; A buffer with markup shown for a cursor in it or at an end of it.
(define (show-strong!)
  (let ([b (editing-test/scene:show! "*b* c *d* e" 1)])
    (views:set-option! (editing-test/scene:view) views:hide-markup? #t)
    (buffers:set-spans! (buffers:layer b views:markup) 1 12
      '((1 4 touching) (1 2 hidden) (3 4 hidden) (7 10 touching) (7 8 hidden) (9 10 hidden)))
    (test-user:press! "C-l")))

(test "a tap shows and hides markup as a key does, and a selection a finger makes leaves it until something else changes the selection"
  (define (state) (list (views:mark (editing-test/scene:view)) (views:point (editing-test/scene:view)) (first-line)))
  (show-strong!)
  (select! 8 8)
  (check-equal? '(#f 8 "b c *d* e") (state))
  (select! 1 2)
  (check-equal? '(1 2 "b c *d* e") (state))
  (select! 1 5)
  (check-equal? '(1 5 "b c *d* e") (state))
  (test-user:press! "S-<left>")
  (check-equal? '(1 4 "*b* c d e") (state))
  (select! 8 9)
  (check-equal? '(8 9 "*b* c d e") (state))
  (select! 12 12)
  (check-equal? '(#f 12 "b c d e") (state))
  (select! 2 3)
  (test-user:press! "C-g")
  (check-equal? '(#f 3 "*b* c d e") (state))
  (test-user:press! "C-g C-a")
  (select! 5 8)
  (check-equal? '(5 8 "*b* c d e") (state))
  (test-user:press! "C-x C-x")
  (test-user:press! "C-x C-x")
  (check-equal? '(5 8 "b c *d* e") (state)))
