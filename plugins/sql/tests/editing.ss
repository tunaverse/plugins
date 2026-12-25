#!tuna
(import (tuna) (test) (test-user) (sql) (modes) (options) (files) (buffers) (document) (views) (syntax) (outline) (auto-mode) (tables)
        (editing-test scene) (sexp-test scene))

(define (lexemes b)
  (let ([doc (buffers:document b)])
    (map (lambda (l) (list (syntax:lexeme-class l) (document:text doc (syntax:lexeme-start l) (syntax:lexeme-end l))))
         (syntax:lexemes b 0 (document:length doc)))))

(define (sql-buffer text)
  (let ([b (buffers:make (buffers:free-name "q.sql") text)])
    (modes:set-major-mode sql:mode b)
    b))

(define (read-as text)
  (map (lambda (l) (list (syntax:lexeme-class l) (document:text (document:from-datum text) (syntax:lexeme-start l) (syntax:lexeme-end l))))
       (vector->list ((syntax:lexer sql:mode) (document:from-datum text)))))

(test "dollar quotes, E'' strings, nested comments and backquoted names are read whole, and brackets are () and []"
  (check-equal? '((atom "DO") (string "$$ it's ( $$") (atom ";")) (read-as "DO $$ it's ( $$;"))
  (check-equal? '((string "$f$ $$ ) $f$")) (read-as "$f$ $$ ) $f$"))
  (check-equal? '((string "E'it\\'s ('") (atom "x")) (read-as "E'it\\'s (' x"))
  (check-equal? '((comment "/* a /* b ( */ c ) */") (atom "x")) (read-as "/* a /* b ( */ c ) */ x"))
  (check-equal? '((string "`a(b`") (atom "a") (open "[") (atom "1:n") (close "]")) (read-as "`a(b` a[1:n]"))
  (check-equal? '((atom "\\echo it's (") (atom "SELECT")) (read-as "\\echo it's (\nSELECT"))
  (check-equal? '((atom "x=") (string "`a(`") (atom "AND") (open "(") (atom "1") (close ")")) (read-as "x=`a(` AND (1)")))

;; A line starting with ( inside a string does not start a form, as the
;; lexer keeps its state line by line.
(define long-body
  (string-append "CREATE FUNCTION f() RETURNS void AS $$\n"
                 (apply string-append (map (lambda (i) "(a) it's\n") (iota 40)))
                 "$$ LANGUAGE sql;\nSELECT (1);\n"))

(define (class-at b text)
  (let* ([doc (buffers:document b)]
         [s (let find ([i 0]) (if (string=? (document:text doc i (+ i (string-length text))) text) i (find (+ i 1))))]
         [l (syntax:string-or-comment-at b (+ s 1))])
    (and l (syntax:lexeme-class l))))

(test "inside a long dollar-quoted body the text is a string, before and after an edit inside it"
  (let ([b (sql-buffer long-body)])
    (check-equal? #f (class-at b "(1)"))
    (check-equal? 'string (class-at b "(a) it's\n$$"))
    (buffers:insert! b (document:line-start (buffers:document b) 20) "/* ' ")
    (check-equal? 'string (class-at b "(a) it's\n$$"))
    (check-equal? #f (class-at b "(1)"))
    (buffers:insert! b (document:line-start (buffers:document b) 43) "' ")
    (check-equal? 'string (class-at b "(1)"))))

(test "after edits, the lexemes are those the mode's lexer reads from the start"
  (let ([b (sql-buffer "SELECT 'a\n(b)' /* c\n/* d */\ne */ E'x'\n'y\\'z' (f)\n$$\n)\n$$ g\n")])
    (define (agree)
      (let ([whole (vector->list ((syntax:lexer sql:mode) (buffers:document b)))]
            [kept (syntax:lexemes b 0 (document:length (buffers:document b)))])
        (check-equal? (map (lambda (l) (list (syntax:lexeme-class l) (syntax:lexeme-start l) (syntax:lexeme-end l))) whole)
          (map (lambda (l) (list (syntax:lexeme-class l) (syntax:lexeme-start l) (syntax:lexeme-end l))) kept))))
    (agree)
    (for-each (lambda (line)
                (buffers:insert! b (document:line-start (buffers:document b) line) "x ")
                (agree))
      '(8 2 6 4 5 3 7 2))))

(define src
  (string-append "-- about a\nCREATE TABLE a (x int);\n\nSELECT ';' FROM a;\n"
                 "CREATE FUNCTION f() RETURNS int AS $$\n  SELECT 1;\n$$ LANGUAGE sql;\nSELECT 2;\n"))

(define (shown-after marked keys)
  (sexp-test/scene:show-in! sql:mode marked)
  (test-user:press! keys)
  (sexp-test/scene:shown))

(test "C-M-a moves to the start of the statement, then of the one before; C-M-e past its ;, then of the next"
  (check-equal? "SELECT 1;\n|SELECT ';' x;\nSELECT 3;" (shown-after "SELECT 1;\nSELECT ';' |x;\nSELECT 3;" "C-M-a"))
  (check-equal? "|SELECT 1;\nSELECT ';' x;\nSELECT 3;" (shown-after "SELECT 1;\n|SELECT ';' x;\nSELECT 3;" "C-M-a"))
  (check-equal? "SELECT 1;\nSELECT ';' x;|\nSELECT 3;" (shown-after "SELECT 1;\nSEL|ECT ';' x;\nSELECT 3;" "C-M-e"))
  (check-equal? "SELECT 1;\nSELECT ';' x;\nSELECT 3;|" (shown-after "SELECT 1;\nSELECT ';' x;|\nSELECT 3;" "C-M-e"))
  (check-equal? "SELECT 1;\n|SELECT ';' x;\nSELECT 3;" (shown-after "|SELECT 1;\nSELECT ';' x;\nSELECT 3;" "M-2 C-M-e C-M-a"))
  (check-equal? "DO $$ a; b; $$;|" (shown-after "|DO $$ a; b; $$;" "C-M-e")))

(test "C-M-a before the first statement raises and does not move"
  (sexp-test/scene:show-in! sql:mode "|SELECT 1;")
  (check-equal? '((sql:beginning-of-statement "no previous statement")) (editing-test/scene:press-reports! "C-M-a"))
  (check-equal? "|SELECT 1;" (sexp-test/scene:shown)))

(define (entries b)
  (let ([doc (buffers:document b)])
    (map (lambda (e)
           (list (outline:entry-name e) (outline:entry-kind e)
                 (document:text doc (outline:entry-start e) (outline:entry-end e))
                 (document:text doc (outline:entry-point e) (+ (outline:entry-point e) 1))))
         (outline:roots (outline:get b)))))

(define expected-entries
  (list (list "a" 'table "-- about a\nCREATE TABLE a (x int);" "a")
        (list "f" 'function "CREATE FUNCTION f() RETURNS int AS $$\n  SELECT 1;\n$$ LANGUAGE sql;" "f")))

(test "the outline lists what CREATE statements make, in a buffer and in a file's, whose positions count its root"
  (check-equal? expected-entries (entries (sql-buffer src)))
  (let ([path (string-append (getenv "HOME") "/s.sql")])
    (call-with-output-file path (lambda (p) (put-string p src)))
    (let ([b (files:visit path)])
      (check-equal? sql:mode (buffers:with-buffer b (modes:major-mode b)))
      (check-equal? expected-entries (entries b))
      (check-equal? src (sql:buffer-text b))
      (check-equal? (list 0 8) (list (sql:buffer-index b (sql:buffer-position b 0)) (sql:buffer-index b (sql:buffer-position b 8))))
      (check-equal? "C" (document:text (buffers:document b) (sql:buffer-position b 11) (+ 1 (sql:buffer-position b 11))))
      (check-equal? 'comment (syntax:lexeme-class (syntax:string-or-comment-at b (sql:buffer-position b 3)))))))

(test "a file's lexemes stay those of its whole text after edits, and an empty file has none"
  (let ([path (string-append (getenv "HOME") "/l.sql")] [empty (string-append (getenv "HOME") "/e.sql")])
    (call-with-output-file path (lambda (p) (put-string p "SELECT $$\n(\n$$, 'a';\nSELECT /* \n */ 2;\n")))
    (call-with-output-file empty (lambda (p) (put-string p "")))
    (check-equal? '() (lexemes (files:visit empty)))
    (let* ([b (files:visit path)]
           [agree (lambda ()
                    (check-equal? (map (lambda (l) (list (syntax:lexeme-class l) (syntax:lexeme-start l) (syntax:lexeme-end l)))
                                       (vector->list ((syntax:lexer sql:mode) (buffers:document b))))
                      (map (lambda (l) (list (syntax:lexeme-class l) (syntax:lexeme-start l) (syntax:lexeme-end l)))
                           (syntax:lexemes b 0 (document:length (buffers:document b))))))])
      (agree)
      (buffers:insert! b (document:line-start (buffers:document b) 5) "(x) ")
      (agree)
      (buffers:insert! b (sql:buffer-position b 0) "' ")
      (agree))))

(test "every kind of object a CREATE statement makes has a group in the outline"
  (let ([b (sql-buffer (string-append "CREATE TABLE a (x int);CREATE VIEW b AS SELECT 1;CREATE INDEX c ON a (x);"
                         "CREATE TRIGGER d BEFORE INSERT ON a EXECUTE FUNCTION f();CREATE FUNCTION e() RETURNS int AS '';"
                         "CREATE PROCEDURE f() AS '';CREATE AGGREGATE g (int) (sfunc = s);CREATE TYPE h AS ENUM ();"
                         "CREATE DOMAIN i AS int;CREATE SEQUENCE j;CREATE SCHEMA k;CREATE EXTENSION l;"
                         "CREATE RULE m AS ON INSERT TO a DO NOTHING;CREATE POLICY n ON a;CREATE DATABASE o;"
                         "CREATE ROLE p;CREATE USER q;CREATE SERVER r FOREIGN DATA WRAPPER w;"
                         "CREATE PUBLICATION s;CREATE SUBSCRIPTION t CONNECTION '' PUBLICATION s;"))])
    (let ([found (outline:roots (outline:get b))])
      (check-equal? 20 (length found))
      (check-equal? '()
        (filter (lambda (e) (not (tables:ref outline:kinds (outline:entry-kind e) #f))) found)))))

(test "the dialect of a buffer decides where its statements end"
  (let ([b (sql-buffer "CREATE TRIGGER g AFTER INSERT ON t BEGIN SELECT 1; END;")])
    (check-equal? '("g") (map outline:entry-name (outline:roots (outline:get b))))
    (buffers:with-buffer b (options:set-local! sql:dialect 'sqlite))
    (outline:forget! b)
    (check-equal? "CREATE TRIGGER g AFTER INSERT ON t BEGIN SELECT 1; END;"
      (let ([e (car (outline:roots (outline:get b)))])
        (document:text (buffers:document b) (outline:entry-start e) (outline:entry-end e))))))
