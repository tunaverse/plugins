(import (tuna) (test) (test-runner) (test-user) (views) (buffers) (options) (tables) (commands) (ui) (ui-test) (ui-test forest))

(define press! test-user:press!)
(define grow ui-test/forest:grow)
(define set-below! ui-test/forest:set-below!)
(define plant! ui-test/forest:plant!)
(define quiet! ui-test/forest:quiet!)
(define shown ui-test/forest:keys)
(define reads ui-test/forest:reads)
(define at ui-test/forest:at)
(define go! ui-test/forest:go!)
(define hold! ui-test/forest:hold!)
(define wait-held ui-test/forest:wait-held)
(define release! ui-test/forest:release!)
(define messages ui-test:report-messages)

(define (keys! keys) (press! keys) (quiet!))

(define (leaf key) (ui:tree-leaf key key #f))
(define (branch key . rows) (ui:tree-branch key key #f #f rows))
(define (open key . rows) (ui:tree-open-branch key key #f #f rows))

(define (given name)
  (let ([b (plant! (grow '(#f)) name)])
    (ui:set-tree-rows! b #f
      (list (open "a" (open "b" (branch "c" (leaf "c1")) (leaf "b1")) (branch "d" (leaf "d1"))) (branch "e" (leaf "e1")) (leaf "f")))
    b))

(define all '("a" "b" "c" "c1" "b1" "d" "d1" "e" "e1" "f"))

(define (folders)
  (grow '(#f (open . "x") (closed . "y") "z") '("x" (closed . "x1") (closed . "x2") "x3") '("x1" (closed . "x1a")) '("x1a" "deep")
        '("x2" "x2a") '("y" "y1")))

(test "S-TAB closes every branch, and when none is open opens every one that carries its rows, with no read"
  (let ([b (given "*cycle all*")])
    (go! "c")
    (keys! "S-TAB")
    (check-equal? '(("a" "e" "f") "a") (list (shown b) (at)))
    (keys! "S-TAB")
    (check-equal? (list all "a") (list (shown b) (at)))
    (keys! "S-TAB")
    (check-equal? '("a" "e" "f") (shown b))
    (ui:expand-tree-row! b "a")
    (check-equal? '("a" "b" "d" "e" "f") (shown b))))

(test "S-TAB in a tree whose branches carry no rows closes them, and a second does nothing and says nothing"
  (let* ([f (folders)] [b (plant! f "*cycle read*")])
    (keys! "S-TAB")
    (reads f)
    (check-equal? '(() ("x" "y" "z") ()) (list (messages (lambda () (keys! "S-TAB"))) (shown b) (reads f)))))

(test "C-TAB, C-c TAB and M-TAB cycle the branch at point: closed, its rows alone, all below it"
  (let ([b (given "*cycle*")])
    (for-each
      (lambda (key)
        (go! "a")
        (press! "3")
        (check-equal? '("a" "b" "c" "b1" "d" "d1" "e" "e1" "f") (shown b))
        (keys! key)
        (check-equal? '("a" "b" "c" "c1" "b1" "d" "d1" "e" "e1" "f") (shown b))
        (keys! key)
        (check-equal? '("a" "e" "e1" "f") (shown b))
        (keys! key)
        (check-equal? '(("a" "b" "d" "e" "e1" "f") "a") (list (shown b) (at))))
      '("C-TAB" "C-c TAB" "M-TAB"))
    (go! "f")
    (check-equal? '() (messages (lambda () (keys! "C-TAB"))))
    (check-equal? "f" (at))))

(test "C-TAB on a branch that is read opens it, and with none of its rows' rows at hand closes it"
  (let* ([f (folders)] [b (plant! f "*cycle one*")])
    (go! "x")
    (keys! "C-TAB")
    (check-equal? '("x" "y" "z") (shown b))
    (keys! "C-TAB")
    (check-equal? '("x" "x1" "x2" "x3" "y" "z") (shown b))
    (keys! "C-TAB")
    (check-equal? '("x" "y" "z") (shown b))))

(test "C-TAB shows a branch's rows alone, though a read brings one that is open at first"
  (let* ([f (grow '(#f (closed . "x")) '("x" (open . "x1")) '("x1" "deep"))] [b (plant! f "*cycle open*")])
    (go! "x")
    (keys! "C-TAB")
    (check-equal? '("x" "x1") (shown b))))

(test "1 to 4 show the whole tree down to that level, whatever was open, and point stays or goes to the branch that hides it"
  (let ([b (given "*levels*")])
    (keys! "4")
    (check-equal? all (shown b))
    (go! "c1")
    (keys! "3")
    (check-equal? '(("a" "b" "c" "b1" "d" "d1" "e" "e1" "f") "c") (list (shown b) (at)))
    (keys! "2")
    (check-equal? '(("a" "b" "d" "e" "e1" "f") "b") (list (shown b) (at)))
    (keys! "1")
    (check-equal? '(("a" "e" "f") "a") (list (shown b) (at)))
    (keys! "3")
    (check-equal? '("a" "b" "c" "b1" "d" "d1" "e" "e1" "f") (shown b))
    (check-raises (ui-test:raised? 'ui:tree-show-level "not a level") (ui:tree-show-level 0 b))
    (check-raises (ui-test:raised? 'ui:tree-show-level "not a tree") (ui:tree-show-level 1 (buffers:make "plain" "")))))

(test "a level reads the branches it opens and none below it, those of one level at once"
  (let* ([f (folders)] [b (plant! f "*levels read*")])
    (reads f)
    (keys! "1")
    (check-equal? '(("x" "y" "z") ()) (list (shown b) (reads f)))
    (hold! f "x")
    (press! "3")
    (wait-held f "x")
    (check-equal? '("x" "y") (reads f))
    (release! f "x")
    (check-equal? '(("x" "x1" "x1a" "x2" "x2a" "x3" "y" "y1" "z") ("x1" "x2")) (list (shown b) (reads f)))))

(test "C-g ends a level's command and leaves what is open"
  (let* ([f (folders)] [b (plant! f "*levels quit*")])
    (hold! f "x1")
    (press! "4")
    (wait-held f "x1")
    (check-equal? '() (messages (lambda () (press! "C-g"))))
    (release! f "x1")
    (check-equal? '("x" "x1" "x1a" "x2" "x2a" "x3" "y" "y1" "z") (shown b))))

(test "a branch that cannot be read is told of, and the others open to the level"
  (let* ([f (folders)] [b (begin (set-below! f "x2" '((closed . "x2a"))) (set-below! f "x2a" '("x2b")) (plant! f "*levels failing*"))])
    (ui-test/forest:set-failing! f "x1" (condition (make-error) (make-who-condition 'forest) (make-message-condition "unreadable")))
    (check-equal? '("unreadable") (messages (lambda () (keys! "4"))))
    (check-equal? '("x" "x1" "x2" "x2a" "x2b" "x3" "y" "y1" "z") (shown b))))

(test "ui:tree-level-opens?, read in the tree, keeps a level from opening a branch, and leaves one that is open so"
  (let* ([f (folders)] [b (plant! f "*levels choice*")])
    (define (not-x? row) (not (member (ui:tree-row-key row) '("x1" "y"))))
    (buffers:with-buffer b (options:set-local! ui:tree-level-opens? not-x?))
    (keys! "4")
    (check-equal? '("x" "x1" "x2" "x2a" "x3" "y" "z") (shown b))
    (go! "y")
    (keys! "TAB 4")
    (check-equal? '("x" "x1" "x2" "x2a" "x3" "y" "y1" "z") (shown b))))

(test "a tree killed while a level of it is read says nothing"
  (let* ([f (folders)] [b (plant! f "*levels killed*")])
    (hold! f "y")
    (press! "3")
    (wait-held f "y")
    (check-equal? '() (messages (lambda () (buffers:kill! b) (quiet!))))
    (release! f "y")))

(test "M-x offers the fold commands only in trees"
  (check-equal? (list ui:tree-mode)
    (fold-left (lambda (modes command) (let ([m (tables:ref commands:command-modes command #f)]) (if (equal? m modes) modes (list 'differ m))))
               (list ui:tree-mode) (list ui:tree-cycle-all ui:tree-cycle ui:tree-show-level))))
