#!tuna
(import (tuna) (test) (test-user) (views) (buffers) (hooks) (sql) (sexp) (editing-test scene) (sexp-test scene))

(define after sexp-test/scene:after)
(define press-reports! editing-test/scene:press-reports!)

(test "M-( inserts a pair at the cursor, with a space before an atom after it"
  (check-equal? "a (|) b" (after "a |b" "M-("))
  (check-equal? "a (|) b" (after "a |b" "M-0 M-(")))

(test "M-( with a count wraps that many sexps"
  (check-equal? "a (|b c)" (after "a |b c" "M-2 M-(")))

(test "M-( wraps the region, which is then gone, the cursor after the opening bracket"
  (check-equal? "a (|b c)" (after "a |b c@" "M-("))
  (check-equal? #f (sexp-test/scene:mark)))

(test "insert-pair with a negative count wraps the sexps before the cursor"
  (sexp-test/scene:show! "a b|")
  (sexp:insert-pair (editing-test/scene:view) -1 "(" ")")
  (check-equal? "a (|b)" (sexp-test/scene:shown)))

(test "no space goes where the opening bracket joins a lexeme that starts before the cursor"
  (check-equal? "#(|)" (after "#|" "M-("))
  (check-equal? "#vu8(|)" (after "#vu8|" "M-(")))

(test "an entry of space-before-pair?, local to a buffer, that returns #f leaves out the space before the opening bracket, and only there"
  (let ([b (sexp-test/scene:show! "a b|")] [asked '()])
    (buffers:with-buffer b
      (hooks:add-local! sexp:space-before-pair? (lambda (buffer p open) (set! asked (list buffer p open)) #f)))
    (test-user:press! "M-(")
    (check-equal? "a b(|)" (sexp-test/scene:shown))
    (check-equal? (list b 4 "(") asked)
    (check-equal? "a b (|)" (after "a b|" "M-("))))

(test "delete-pair deletes the brackets of the list after the cursor"
  (sexp-test/scene:show! "(a |(b c) d)")
  (editing-test/scene:run sexp:delete-pair)
  (check-equal? "(a |b c d)" (sexp-test/scene:shown)))

(test "check-parens moves to an opening bracket that never closes, and raises"
  (sexp-test/scene:show! "(a b|")
  (check-equal? '((sexp:check-parens "unmatched bracket or quote"))
                (editing-test/scene:reports-during (lambda () (editing-test/scene:run sexp:check-parens))))
  (check-equal? "|(a b" (sexp-test/scene:shown)))

(test "check-parens moves to a closing bracket with no opener"
  (sexp-test/scene:show! "(a b))|")
  (editing-test/scene:reports-during (lambda () (editing-test/scene:run sexp:check-parens)))
  (check-equal? "(a b)|)" (sexp-test/scene:shown)))

(test "check-parens does nothing in balanced text"
  (sexp-test/scene:show! "(a [b] \"c\")|")
  (check-equal? '() (editing-test/scene:reports-during (lambda () (editing-test/scene:run sexp:check-parens))))
  (check-equal? "(a [b] \"c\")|" (sexp-test/scene:shown)))

(test "M-( raises inside a character literal"
  (for-each
    (lambda (marked keys)
      (sexp-test/scene:show! marked)
      (check-equal? '((sexp:insert-pair "in a character literal")) (press-reports! keys))
      (check-equal? marked (sexp-test/scene:shown)))
    '("(x #\\| a)" "(x #|\\( a)")
    '("M-1 M-(" "M-(")))

(test "M-( refuses a region that would leave a bracket without its partner"
  (for-each
    (lambda (marked)
      (sexp-test/scene:show! marked)
      (check-equal? '((sexp:insert-pair "the region is not balanced")) (press-reports! "M-(")))
    '("[a |b] (c@ d)" "(a |b) c@")))

(test "M-( puts the closer of a region that ends in a line comment on the next line"
  (check-equal? "(a (|b ; c\n)\n)" (after "(a |b ; c@\n)" "M-(")))

(test "M-( raises where the pair would turn a block comment's end into a symbol left open"
  (sexp-test/scene:show! "(#‸| a| |#)" #\‸ #\¦)
  (check-equal? '((sexp:insert-pair "the brackets would not balance")) (press-reports! "M-("))
  (check-equal? "(#‸| a| |#)" (sexp-test/scene:shown #\‸)))

(test "M-( wraps a region inside a string that opens with no quote, whatever quotes its text holds"
  (sexp-test/scene:show-in! sql:mode "$$ @a 'b' c| $$")
  (check-equal? '() (press-reports! "M-("))
  (check-equal? "$$ (|a 'b' c) $$" (sexp-test/scene:shown)))

(test "M-( raises between a string's escape and its character, though a later quote would balance the result"
  (sexp-test/scene:show! "\"a\\|\"b\" ?\"")
  (check-equal? '((sexp:insert-pair "in an escape")) (press-reports! "M-("))
  (check-equal? "\"a\\|\"b\" ?\"" (sexp-test/scene:shown)))
