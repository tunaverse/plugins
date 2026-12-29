#!tuna
(import (tuna) (test) (test-user) (buffers) (views) (layout) (keys) (editing) (folding) (folding-test))

(define (view) (folding-test:view))

(test "a buffer shows nothing folded until a folding command runs"
  (folding-test:show! "* |A\na\n** B\nb\n" folding-test:mode)
  (check-equal? '() (folding-test:hidden (view))))

(test "a folding command changes no text and no version"
  (let* ([b (folding-test:show! "* |A\na\n** B\nb\n" folding-test:mode)] [version (buffers:version b)])
    (folding-test:press-all! (list "C-c @ C-d" "C-c @ C-t" "C-c @ C-q" "C-c @ C-a"))
    (check-equal? "* |A\na\n** B\nb\n" (test-user:text))
    (check-equal? version (buffers:version b))))

(test "text typed at a folded heading's end stays outside the fold, and the next command acts on the entry"
  (folding-test:show! "* A|\na\n* B\n" folding-test:mode)
  (folding-test:press-all! (list "C-c @ C-d"))
  (test-user:type! "x")
  (check-equal? "* Ax…\n* B\n" (folding-test:drawn (view)))
  (check-equal? (list "* Ax\na\n* B\n" '() 4 '() #f) (folding-test:press-all! (list "C-c @ C-s"))))

(test "a fold follows an edit above it"
  (folding-test:show! "pre\n* |A\na\n* B\n" folding-test:mode)
  (folding-test:press-all! (list "C-c @ C-d" "M-<"))
  (test-user:type! "zz")
  (check-equal? "zzpre\n* A…\n* B\n" (folding-test:drawn (view))))

(test "two views of a buffer fold apart"
  (let* ([b (folding-test:show! "* |A\na\n* B\n" folding-test:mode)] [other (views:make b)])
    (folding-test:press-all! (list "C-c @ C-d"))
    (check-equal? "* A…\n* B\n" (folding-test:drawn (view)))
    (check-equal? "* A\na\n* B\n" (folding-test:drawn other))))

(test "a command acts where its key was typed, though point moves while it waits for the outline"
  (folding-test:show! "* |A\na\n* B\nb\n" folding-test:mode)
  (folding-test:while-next-asked! (lambda () (views:set-point! (view) (+ (views:point (view)) 5))))
  (check-equal? (list "* A…\n* B\nb\n" '((3 . 5)) 2 '() #f) (folding-test:press-all! (list "C-c @ C-d"))))

(test "keys typed in one batch act in their order: a character, then hiding and showing the subtree"
  (folding-test:show! "* A|\na\n** B\nb\n" folding-test:mode)
  (check-equal? (list "* Ax\na\n** B\nb\n" '() 4 '() #f) (folding-test:press-together! "x C-c @ C-d C-c @ C-s" 3)))

(test "cycle-buffer's state is each view's"
  (let* ([b (folding-test:show! "* |A\na\n** B\nb\n* C\nc\n" folding-test:mode)] [other (views:make b)])
    (check-equal? '("Top level headings") (list-ref (folding-test:run-in! (view) folding:cycle-buffer) 3))
    (check-equal? '("All headings") (list-ref (folding-test:run-in! (view) folding:cycle-buffer) 3))
    (check-equal? '("Top level headings") (list-ref (folding-test:run-in! other folding:cycle-buffer) 3))))

(test "a newline typed at a folded heading's end keeps the fold the plugin's: C-c @ C-a shows everything"
  (folding-test:show! "* A|\nbody\n* B\nb\n" folding-test:mode)
  (folding-test:press-all! (list "C-c @ C-d" "RET"))
  (check-equal? "* A\n…\n* B\nb\n" (folding-test:drawn (view)))
  (check-equal? (list "* A\n\nbody\n* B\nb\n" '() 4 '() #f) (folding-test:press-all! (list "C-c @ C-a"))))

(test "text pasted at a folded heading's end keeps the fold the plugin's: C-c @ C-s shows the subtree"
  (folding-test:show! "* A|\nbody\n* B\nb\n" folding-test:mode)
  (folding-test:press-all! (list "C-c @ C-d"))
  (views:with-view (view) (keys:run-as-input (test-user:client) editing:paste "x\ny"))
  (test-user:settle)
  (check-equal? "* Ax\ny…\n* B\nb\n" (folding-test:drawn (view)))
  (check-equal? '() (list-ref (folding-test:press-all! (list "C-c @ C-s")) 1)))

(test "a fold the view kept while it showed another buffer is still the plugin's, and a fold another made is left alone"
  (let ([b (folding-test:show! "* |A\nbody\n* B\nb\n" folding-test:mode)])
    (folding-test:press-all! (list "C-c @ C-d"))
    (views:set-buffer! (view) (buffers:make (buffers:free-name "other") "x\n"))
    (views:set-buffer! (view) b)
    (views:fold! (view) 1 2)
    (check-equal? "… A…\n* B\nb\n" (folding-test:drawn (view)))
    (check-equal? '((0 . 1)) (list-ref (folding-test:press-all! (list "C-c @ C-a")) 1))))
