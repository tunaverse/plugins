#!tuna
(import (tuna) (test) (top rows))

;; A process of a pid, its parent, its name, its share of a core and its
;; memory; one with a higher pid started later.
(define (process pid parent name cpu memory)
  (make-process pid parent pid name (list (string-append "/usr/bin/" name) "--of" (number->string pid)) "jay" 1 memory 0.01 cpu #f))

(define all
  (list (process 1 0 "init" 0.0 1000)
        (process 10 1 "shell" 0.01 2000)
        (process 11 10 "make" 0.2 3000)
        (process 12 11 "cc" 0.9 9000)
        (process 13 11 "cc" 0.4 8000)
        (process 20 1 "editor" 0.0 5000)))

(define (nowhere pid) #f)

(define (places . pids) (lambda (pid) (let loop ([l pids] [i 0]) (cond [(null? l) #f] [(eqv? pid (car l)) i] [else (loop (cdr l) (+ i 1))]))))

(define (pids processes) (map process-pid processes))

(define (by column descending?) (pids (sorted all column descending? 1 nowhere)))

(test "rows sort by each column"
  (check-equal? '(12 13 11 10 1 20) (by 'cpu #t))
  (check-equal? '(1 20 10 11 13 12) (by 'cpu #f))
  (check-equal? '(12 13 20 11 10 1) (by 'memory #t))
  (check-equal? '(12 13 20 1 11 10) (by 'name #f))
  (check-equal? '(20 13 12 11 10 1) (by 'pid #t)))

(test "rows that show the same figure keep the places they had, and a new one comes after them"
  (let ([rows (list (process 1 0 "a" 0.0101 1) (process 2 0 "b" 0.0104 1) (process 3 0 "c" 0.0099 1) (process 4 0 "d" 0.01 1))])
    (check-equal? '(3 1 4 2) (pids (sorted rows 'cpu #t 1 (places 3 1 4))))
    (check-equal? '(3 1 4 2) (pids (sorted rows 'cpu #f 1 (places 3 1 4))))))

(test "a share of the whole machine makes more rows alike"
  (let ([rows (list (process 1 0 "a" 0.010 1) (process 2 0 "b" 0.014 1))])
    (check-equal? '(2 1) (pids (sorted rows 'cpu #t 1 (places 1 2))))
    (check-equal? '(1 2) (pids (sorted rows 'cpu #t 16 (places 1 2))))))

(test "a figure not known yet comes last either way"
  (let ([rows (list (process 1 0 "a" #f 1) (process 2 0 "b" 0.5 1) (process 3 0 "c" 0.1 1))])
    (check-equal? '(2 3 1) (pids (sorted rows 'cpu #t 1 nowhere)))
    (check-equal? '(3 2 1) (pids (sorted rows 'cpu #f 1 nowhere)))))

(define (found text) (pids (matching all (search-words text))))

(test "a filter keeps rows with every one of its words in the pid, the name, the user or the command, in any case"
  (check-equal? '(12 13) (found "CC"))
  (check-equal? '(13) (found "bin/cc 13"))
  (check-equal? '(1 10 11 12 13 20) (found "jay"))
  (check-equal? '(1 10 11 12 13 20) (found "  "))
  (check-equal? '() (found "nothing")))

(test "a title written over a command line shows without the blanks after it"
  (check-equal? "pi" (process-command (make-process 1 0 1 "pi" '("pi   " "" "") "jay" 1 1 0.1 0.1 #f))))

(test "a command line is one line"
  (check-equal? "sh -c a  b" (process-command (make-process 1 0 1 "sh" '("sh" "-c" "a\n\tb") "jay" 1 1 0.1 0.1 #f))))

(define (tree words folded)
  (map (lambda (e) (list (process-pid (entry-process e)) (entry-depth e) (entry-children e) (entry-folded? e)))
       (tree-entries all words (lambda (p) (memv (process-pid p) folded)) 'cpu #t 1 nowhere)))

(test "a tree has each process under its parent, siblings in order"
  (check-equal? '((1 0 2 #f) (10 1 1 #f) (11 2 2 #f) (12 3 0 #f) (13 3 0 #f) (20 1 0 #f)) (tree '() '())))

(test "a folded process hides its descendants and shows their figures with its own, and takes its place by them"
  (let* ([entries (tree-entries all '() (lambda (p) (memv (process-pid p) '(11))) 'cpu #t 1 nowhere)]
         [folded (entry-process (list-ref entries 2))])
    (check-equal? '(1 10 11 20) (map (lambda (e) (process-pid (entry-process e))) entries))
    (check (entry-folded? (list-ref entries 2)))
    (check-equal? '(3 20000 1.5) (list (process-threads folded) (process-memory folded) (process-cpu folded)))))

(test "a process without children does not fold"
  (check-equal? '(#f #f #f #f #f #f) (map cadddr (tree '() '(12 20)))))

(test "a filtered tree shows a match with all its descendants"
  (check-equal? '((11 0 2 #f) (12 1 0 #f) (13 1 0 #f)) (tree '("make") '()))
  (check-equal? '((12 0 0 #f) (13 0 0 #f)) (tree '("cc") '())))

(test "processes that name each other as parent, as after a pid is used again, still show"
  (let ([rows (list (make-process 5 6 1 "a" '() "jay" 1 1 0.1 0.1 #f) (make-process 6 5 2 "b" '() "jay" 1 1 0.1 0.1 #f))])
    (check-equal? '(5 6) (map (lambda (e) (process-pid (entry-process e))) (tree-entries rows '("a") (lambda (p) #f) 'cpu #t 1 nowhere)))))

(test "a share is the mean of the readings within a window, the newest always one of them"
  (let ([times '(100.0 98.0 96.1 94.0 60.0)])
    (check-equal? '(1 1 3 4) (map (lambda (seconds) (count-within times seconds)) '(0 2 6 7))))
  (check-equal? '(1 2 2 2) (map (lambda (n) (mean-of-first '(1 3 #f) n)) '(1 2 3 10)))
  (check-equal? #f (mean-of-first '(#f 4) 1)))
