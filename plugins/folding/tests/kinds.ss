#!tuna
(import (tuna) (test) (test-user) (buffers) (document) (views) (hooks) (modes) (tables) (folding) (folding-test))

(define text "set add {\n  adds\n} {\n  sum\n}\nset twice {\n  doubles\n} {\n  sum2\n}\n")

(define (view) (folding-test:view))

;; Its own mode, so that only the source here answers.
(tables:define-table kinds-keymap)
(hooks:define-hook kinds-mode-hook "Called in each buffer of the mode.")
(modes:define-major-mode kinds-mode (keymap kinds-keymap) (hook kinds-mode-hook))

(define (place b needle n)
  (let* ([doc (buffers:document b)] [all (buffers:text-between doc 0 (document:length doc))])
    (let loop ([i 0] [n n])
      (if (string=? (substring all i (+ i (string-length needle))) needle)
          (if (= n 0) (document:position doc i (document:unit characters)) (loop (+ i 1) (- n 1)))
          (loop (+ i 1) n)))))

(define (between b open n kind label)
  (let* ([doc (buffers:document b)] [s (+ (place b open n) (string-length open))])
    (folding:make-block s (let loop ([p s]) (if (eqv? (document:token doc p) #\}) p (loop (+ p 1)))) kind label)))

(define answer #f)

(define (source b) (and answer (answer b)))

(hooks:add! folding:block-sources source -10)

(define (docs-and-bodies b)
  (list (between b "add {" 0 'docs "Adds") (between b "} {" 0 #f #f)
        (between b "twice {" 0 'docs "Doubles") (between b "} {" 1 #f #f)))

(define (show!)
  (set! answer #f)
  (let ([b (folding-test:show! (string-append "|" text) kinds-mode)])
    (set! answer docs-and-bodies)
    b))

(define (labels)
  (map views:fold-label (list-sort (lambda (x y) (< (views:fold-start x) (views:fold-start y))) (views:folds (view)))))

(define (drawn) (folding-test:drawn (view)))

(define all-shown text)

(define docs-hidden "set add {…} {\n  sum\n}\nset twice {…} {\n  sum2\n}\n")

(test "a block made with folding:make-block folds from its start to its end, with its label; C-c @ C-h on its first line hides it"
  (show!)
  (folding-test:press-all! (list "M-<" "C-c @ C-h"))
  (check-equal? "set add {…} {\n  sum\n}\nset twice {\n  doubles\n} {\n  sum2\n}\n" (drawn))
  (check-equal? '("Adds") (labels)))

(test "a block of one line has no fold, and a pair keeps folding after its first line"
  (set! answer #f)
  (let ([b (folding-test:show! "|one {a}\nbegin\nx\nend\n" kinds-mode)])
    (set! answer (lambda (b)
                   (list (folding:make-block (+ (place b "{" 0) 1) (place b "}" 0) 'docs "a")
                         (cons (place b "begin" 0) (+ (place b "end" 0) 4)))))
    (folding-test:press-all! (list "C-c @ C-M-h"))
    (check-equal? "one {a}\nbegin…\n" (drawn))
    (check-equal? '(#f) (labels))))

(test "folding:hide-kind! hides every block of a kind and no other, and folding:show-kind! shows them"
  (show!)
  (folding:hide-kind! (view) 'docs)
  (check-equal? docs-hidden (drawn))
  (check-equal? '("Adds" "Doubles") (labels))
  (folding:hide-kind! (view) 'docs)
  (check-equal? 2 (length (views:folds (view))))
  (folding:show-kind! (view) 'docs)
  (check-equal? all-shown (drawn)))

(test "a block the user showed stays shown when folding:hide-kind! runs again, until folding:show-kind! or a hide by hand"
  (show!)
  (folding:hide-kind! (view) 'docs)
  (folding-test:press-all! (list "M-<" "C-c @ C-c"))
  (folding:hide-kind! (view) 'docs)
  (check-equal? '("Doubles") (labels))
  (folding:show-kind! (view) 'docs)
  (folding:hide-kind! (view) 'docs)
  (check-equal? '("Adds" "Doubles") (labels))
  (views:reveal! (view) (+ (place (views:buffer (view)) "doubles" 0) 1) (+ (place (views:buffer (view)) "doubles" 0) 1))
  (test-user:settle)
  (folding:hide-kind! (view) 'docs)
  (check-equal? '("Adds") (labels))
  (views:set-point! (view) (place (views:buffer (view)) "set twice" 0))
  (folding-test:press-all! (list "C-c @ C-h"))
  (folding:hide-kind! (view) 'docs)
  (check-equal? '("Adds" "Doubles") (labels)))

(test "C-c @ C-M-s shows the blocks as the user's own, so folding:hide-kind! leaves them shown"
  (show!)
  (folding:hide-kind! (view) 'docs)
  (folding-test:press-all! (list "C-c @ C-M-s"))
  (folding:hide-kind! (view) 'docs)
  (check-equal? all-shown (drawn)))

(test "where no source answers, as a server with a syntax error does, hidden blocks stay as they are"
  (show!)
  (folding:hide-kind! (view) 'docs)
  (set! answer #f)
  (folding-test:press-all! (list "C-c @ C-M-h"))
  (folding:hide-kind! (view) 'docs)
  (folding:refresh! (views:buffer (view)))
  (check-equal? '("Adds" "Doubles") (labels)))

(test "folding:refresh! gives hidden blocks their source's labels and ends, and opens a fold no block of its kind has"
  (show!)
  (folding:hide-kind! (view) 'docs)
  (set! answer (lambda (b) (list (between b "add {" 0 'docs "Adds two numbers") (between b "twice {" 0 #f #f))))
  (check-equal? #t (folding:refresh! (views:buffer (view))))
  (check-equal? '("Adds two numbers") (labels))
  (check-equal? "set add {…} {\n  sum\n}\nset twice {\n  doubles\n} {\n  sum2\n}\n" (drawn)))

(test "folding:refresh! gives a fold whose block starts elsewhere that block's ends, unless a cursor would be inside"
  (show!)
  (folding:hide-kind! (view) 'docs)
  (let ([earlier (lambda (b) (map (lambda (x) (folding:make-block (- (place b x 0) 1) (place b (if (string=? x "  doubles") "\n} {\n  sum2" "\n} {\n  sum\n") 0) 'docs x))
                                  '("  adds" "  doubles")))])
    (set! answer earlier)
    (views:set-point! (view) (place (views:buffer (view)) "set twice" 0))
    (folding:refresh! (views:buffer (view)))
    (check-equal? '("  adds" "  doubles") (labels))))

(test "an answer about an older text is asked for again"
  (show!)
  (let ([first? #t])
    (set! answer (lambda (b)
                   (let ([blocks (docs-and-bodies b)])
                     (when first?
                       (set! first? #f)
                       (buffers:replace! b 1 1 "x\n"))
                     blocks)))
    (folding:hide-kind! (view) 'docs)
    (check-equal? (string-append "x\n" docs-hidden) (drawn))))

(test "C-c @ C-M-h with no blocks to know of says so"
  (show!)
  (set! answer #f)
  (check-equal? '("No blocks to hide") (list-ref (folding-test:press-all! (list "C-c @ C-M-h")) 3)))
