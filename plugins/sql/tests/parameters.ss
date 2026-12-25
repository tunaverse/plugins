#!tuna
(import (tuna) (test) (sql parameters))

(define (named dialect sql)
  (map (lambda (p) (list (sql-parameter-name p) (substring sql (sql-parameter-start p) (sql-parameter-end p))))
       (statement-parameters sql dialect)))

(test "PostgreSQL's parameters are $n, :name and :'name'; casts, :=, slices and text in strings are none"
  (check-equal? '(("a" ":a") ("b_c" ":'b_c'") ("$1" "$1"))
    (named 'postgres "SELECT :a, :'b_c', :'no name', $1"))
  (check-equal? '() (named 'postgres "SELECT x::int, a[1:n], a[:n], a[f(x):n], ':no', \"a:b\" -- :no\n, $$ :no $$"))
  (check-equal? '(("i" ":i") ("j" ":j"))
    (named 'postgres "SELECT a[1 + :i], ARRAY[:j], x := 1"))
  (check-equal? '(("x" ":x") ("y" ":y") ("z" ":z"))
    (named 'postgres "SELECT ARRAY[[:x, 1], [2, :y]] = ANY(ARRAY[:z])")))

(test "SQLite's parameters are ?, ?n, :a, @a and $a, named as SQLite names them"
  (check-equal? '((#f "?") ("?2" "?2") (":a" ":a") ("@b" "@b") ("$c" "$c"))
    (named 'sqlite "SELECT ?, ?2, :a, @b, $c, ':d', [e:f]")))

(test "a SQLite parameter written against an operator is one"
  (check-equal? '((#f "?")) (named 'sqlite "WHERE id=?"))
  (check-equal? '((#f "?")) (named 'sqlite "SELECT a||?"))
  (check-equal? '((#f "?")) (named 'sqlite "WHERE c>=?"))
  (check-equal? '(("?1" "?1")) (named 'sqlite "WHERE a<>?1"))
  (check-equal? '(("@x" "@x")) (named 'sqlite "SELECT 1-@x"))
  (check-equal? '(("#y" "#y") (":z" ":z") ("$w" "$w")) (named 'sqlite "SELECT 1+#y*:z/$w")))

(test "a PostgreSQL subscript's :name after BETWEEN, LIKE, ILIKE or IN is a parameter"
  (check-equal? '(("lo" ":lo") ("hi" ":hi")) (named 'postgres "SELECT a[x BETWEEN :lo AND :hi]"))
  (check-equal? '(("p" ":p") ("q" ":q") ("r" ":r") ("s" ":s"))
    (named 'postgres "SELECT a[i LIKE :p], a[i ILIKE :q], a[i IN (1) OR i SIMILAR TO :r], a[i LIKE 'x' ESCAPE :s]")))

(define (bound sql)
  (let-values ([(sent names back) (bind-parameters sql)])
    (list sent names)))

(test "bind-parameters sends each :name as the $n of its name"
  (check-equal? '("SELECT * FROM t WHERE a = $1 AND b = $2 OR c = $1 AND nope" ("id" "name"))
    (bound "SELECT * FROM t WHERE a = :id AND b = :'name' OR c = :id AND nope"))
  (check-equal? '("SELECT ':no', x::int, a[1:n] -- :no\n, $$ :no $$, $1" ("yes"))
    (bound "SELECT ':no', x::int, a[1:n] -- :no\n, $$ :no $$, :yes"))
  (check-equal? '("SELECT $1, $2" ()) (bound "SELECT $1, $2")))

(test "a $n that would join the word before it is sent apart from it, and positions still map back"
  (check-equal? '("SELECT 1 LIMIT $1" ("n")) (bound "SELECT 1 LIMIT:n"))
  (check-equal? '("SELECT $1 $2 $1" ("a" "b")) (bound "SELECT :a :b:a"))
  (let-values ([(sent names back) (bind-parameters "SELECT 1 LIMIT:n x")])
    (check-equal? "SELECT 1 LIMIT $1 x" sent)
    (check-equal? '(9 14 14 14 17) (map back '(10 15 16 17 19)))))

(test "bind-parameters refuses :\"name\" and $n beside :name"
  (check-raises error? (bound "SELECT * FROM :\"tbl\""))
  (check-raises error? (bound "SELECT $1, :a")))

(test "a position in the sent text maps back to the typed text, one inside a $n to its parameter's start"
  (let ([sql "SELECT :a_very_long_name, emal FROM t WHERE x = :b AND y = 'é'"])
    (let-values ([(sent names back) (bind-parameters sql)])
      (define (find text what)
        (let loop ([i 0]) (if (string=? (substring text i (+ i (string-length what))) what) i (loop (+ i 1)))))
      (for-each (lambda (what) (check-equal? (find sql what) (back (+ 1 (find sent what)))))
        '("SELECT" "emal" "FROM" "x =" "AND" "'é'"))
      (check-equal? 7 (back 8))
      (check-equal? 7 (back 9))
      (check-equal? (find sql ":b") (back (+ 1 (find sent "$2"))))
      (check-equal? (string-length sql) (back (+ 1 (string-length sent)))))))
