#!tuna
(import (tuna) (test) (agents) (chat source) (chat rows))

;; A node as (id parent kind text ended label).
(define (nodes . specs)
  (map (lambda (s)
         (let ([given (lambda (i) (and (> (length s) i) (list-ref s i)))])
           (chat/source:node [id (car s)] [parent (cadr s)] [kind (caddr s)] [text (or (given 3) (car s))] [ended (given 4)] [label (given 5)])))
       specs))

(define (shape rows)
  (map (lambda (r)
         (let ([below (append (chat/rows:row-inside r) (chat/rows:row-ways r))])
           (if (null? below) (chat/rows:row-key r) (cons (chat/rows:row-key r) (shape below)))))
       rows))

(define (rows-of t view . match?) (shape (apply chat/rows:rows t view match?)))

(define done (agents:outcome finished))

;; Three versions of the second message, the oldest with a version inside,
;; and tools that a reply calls.
(define login
  (nodes
    '("set" #f other)
    '("m1" "set" message "fix the login")
    '("r1" "m1" reply "I found two places")
    '("t1" "r1" tool "[read: a]")
    '("c1" "t1" reply "")
    '("t2" "c1" tool "[read: b]")
    `("r2" "t2" reply "both read" ,done)
    '("a1" "r2" message "make it last a day")
    `("a2" "a1" reply "it lasts" ,done)
    '("a3" "a2" message "longer")
    '("a4" "a3" reply "longer it is")
    '("b3" "a2" message "shorter")
    '("b4" "b3" reply "shorter it is")
    '("b1" "r2" message "log in again")
    `("b2" "b1" reply "" ,(agents:outcome cancelled))
    '("d1" "r2" message "use a refresh token" #f "best")
    `("d2" "d1" reply "it renews" ,done)))

(define t (chat/rows:tree login "d2"))

(test "the current branch is flat, and the ways left hang closed from what was gone on with"
  (check-equal? '("m1" "r1" "t1" "t2" "r2" ("d1" ("a1" "a2" ("b3" ("a3" "a4")) "b4") ("b1" "b2")) "d2" here) (rows-of t 'default)))

(test "each view leaves out its kinds, and never a way that was left"
  (check-equal? '("m1" "r1" "r2" ("d1" ("a1" "a2" ("b3" ("a3" "a4")) "b4") ("b1" "b2")) "d2" here) (rows-of t 'no-tools))
  (check-equal? '("m1" ("d1" ("a1" ("b3" "a3")) "b1") here) (rows-of t 'yours))
  (check-equal? '("set" "m1" "r1" "t1" "t2" "r2" ("d1" ("a1" "a2" ("b3" ("a3" "a4")) "b4") ("b1" "b2")) "d2" here) (rows-of t 'all))
  (check-equal? '("d1" here) (rows-of t 'labelled)))

(test "a reply that only calls tools has a row where the conversation stands"
  (check-equal? '("m1" "r1" "t1" "c1" (here ("t2" "r2" ("d1" ("a1" "a2" ("b3" ("a3" "a4")) "b4") ("b1" "b2")) "d2")))
    (rows-of (chat/rows:tree login "c1") 'default)))

(test "where nothing follows the current place, the ways on hang from it"
  (check-equal? '("m1" "r1" "t1" "t2" "r2" (here ("a1" "a2" ("b3" ("a3" "a4")) "b4") ("b1" "b2") ("d1" "d2"))) (rows-of (chat/rows:tree login "r2") 'default)))

(test "a match narrows the rows, a way down to one of them stays, and where you are always shows"
  (check-equal? '(("d1" ("a1" "b4")) here)
    (rows-of t 'default (lambda (n) (member (chat/source:node-text n) '("use a refresh token" "shorter it is"))))))

(test "a summary and what an agent notes for itself stand between a place and what was said there"
  (let ([t (chat/rows:tree
             (nodes '("m" #f message) '("r" "m" reply) '("x" "r" message) '("l" "r" other) '("s" "r" summary) '("y" "s" message) '("z" "l" message) '("w" "z" other)) "y")])
    (check-equal? '("x" "z" "y") (chat/rows:versions t "x"))
    (check-equal? '("m" "r" "s" ("y" "x" "z") here) (rows-of t 'default)))
  (let ([t (chat/rows:tree (nodes '("m" #f message) '("r" "m" reply) '("s" "r" summary) '("y" "s" message) '("x" "r" message) '("e" "r" summary) '("n" "r" other)) "x")])
    (check-equal? '("m" "r" ("x" ("y" "s") "e") here) (rows-of t 'default))
    (check-equal? '("m" "r" ("x" ("y" "s") "e" "n") here) (rows-of t 'all))
    (check-equal? '("r" "x") (list (chat/rows:standing (chat/rows:tree (chat/rows:nodes t) "n") "n") (chat/rows:standing t "x")))))

(test "a way that starts with a reply has a row of that reply, in every view but the labels"
  (let ([t (chat/rows:tree (nodes '("m" #f message) '("r" "m" reply) '("q" "m" reply)) "r")])
    (check-equal? '("m" ("r" "q") here) (rows-of t 'default))
    (check-equal? '("m" (here "q")) (rows-of t 'yours))
    (check-equal? '(here) (rows-of t 'labelled))))

(test "versions are the messages said at one place, oldest first, and other nodes have none"
  (check-equal? '("a1" "b1" "d1") (chat/rows:versions t "b1"))
  (check-equal? '("a3" "b3") (chat/rows:versions t "a3"))
  (check-equal? '("m1") (chat/rows:versions t "m1"))
  (check-equal? '(() ()) (list (chat/rows:versions t "r1") (chat/rows:versions t "gone"))))

(test "the newest end through a place, and whether it is on the current branch"
  (check-equal? '("b4" "a4" "d2") (map (lambda (id) (chat/rows:newest t id)) '("a1" "a3" "m1")))
  (check-equal? '(#t #f) (list (chat/rows:current? t "r1") (chat/rows:current? t "a1"))))

(test "finished work is left when a turn after the parting ended by itself"
  (check-equal? '(#t #t #f #f)
    (list (chat/rows:leaves-finished-turn? t "d2" "a2") (chat/rows:leaves-finished-turn? t "d2" "d1")
          (chat/rows:leaves-finished-turn? t "d2" "d2") (chat/rows:leaves-finished-turn? (chat/rows:tree login "b2") "b2" "b1"))))

(test "a tool's result leads to the last result of its reply"
  (let ([t (chat/rows:tree (nodes '("r" #f reply) '("t1" "r" tool) '("t2" "t1" tool) '("e" "t2" reply)) "e")])
    (check-equal? '("t2" "t2" "r") (map (lambda (id) (chat/rows:last-result t id)) '("t1" "t2" "r")))))

(test "a stretch runs from a fork or the start to the next fork"
  (let ([rows (chat/rows:rows t 'default)])
    (check-equal? '("m1" "m1" "d1" "d1" here) (map (lambda (k) (chat/rows:stretch-start rows k)) '("m1" "r2" "d1" "d2" here)))
    (check-equal? '("d1" here #f) (map (lambda (k) (chat/rows:next-stretch rows k)) '("t1" "d2" here)))))

(test "nodes that are no tree are refused"
  (check-raises assertion-violation? (chat/rows:tree (nodes '("b" "a" reply) '("a" #f reply)) "a"))
  (check-raises assertion-violation? (chat/rows:tree (nodes '("a" #f reply) '("a" #f reply)) "a"))
  (check-raises assertion-violation? (chat/rows:tree (nodes '("a" #f reply)) "b")))

(test "a tree with nothing in it says where you are"
  (check-equal? '(here) (rows-of (chat/rows:tree '() #f) 'default)))

(define (since? words . specs)
  (let ([t (chat/rows:tree (apply nodes '("m1" #f message "one") '("r1" "m1" reply "One") '("x" "r1" note "the task ended") '("m2" "x" message "two") '("r2" "m2" reply "Two") specs)
             (car (car (reverse specs))))])
    (list (chat/rows:said-since? t "r2" "m2" words) (chat/rows:said-since? t "r2" "x" words))))

(test "a message is found that was said at a place since, past a compaction, a summary, or a copy of the place, by its words"
  (check-equal? '(#t #t) (since? "three" '("n" "x" message "three")))
  (check-equal? '(#t #t) (since? "three" '("c" "x" note "[compaction] so far") '("s" "c" summary "s") '("n" "s" message "three")))
  (check-equal? '(#t #t) (since? "three" '("copy" "r1" note "the task ended") '("n" "copy" message "three")))
  (check-equal? '(#t #t) (since? "three\n\nand   more" '("n" "x" message "three and more"))))

(test "not other words there, the same words elsewhere or from before, nor none"
  (check-equal? '(#f #f) (since? "three" '("n" "x" message "other")))
  (check-equal? '(#f #f) (since? "three" '("n" "r2" message "three")))
  (check-equal? '(#f #f) (since? "two" '("r3" "r2" note "n")))
  (check-equal? '(#f #f) (since? "three" '("s" "x" summary "s"))))
