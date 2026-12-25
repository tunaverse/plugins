#!tuna
(plugin (sexp-test texts))
(import (property) (syntax) (buffers) (document) (modes)
        (chez-scheme) (racket) (emacs-lisp) (javascript) (clojure) (ron) (dust) (sql))

(define-record-type %language
  (sealed #t)
  (fields mode atoms strings brackets prefixes comments))

;; A line break in these is followed by a space: syntax lexes from a
;; bracket in column 0 even inside a list, string or comment.
(define %languages
  (list
    (cons 'chez-scheme
      (make-%language chez-scheme:mode
        '("a" "bc" "1" "#\\(" "#\\)" "#\\\"" "#\\;" "#\\|" "#\\ " "#\\a" "#\\\\" "#\\x41" "#\\#" "|q r|" "|(|" "x\\x41;" "#t" "#")
        '("\"x\"" "\"\"" "\"(\"" "\"a\\\"b\"" "\"a\\b\"" "\"\\\\\"" "\"l\n (m\"" "\";\"")
        '(("(" . ")") ("[" . "]") ("#(" . ")") ("#vu8(" . ")"))
        '("'" "`" "," ",@" "#'")
        '("; c\n " "; (\n " ";\n " "; )\"\n " "#| c |#" "#| ( \" |#" "#| ; |#" "#;x " "#;(y) " "#;\n (z)")))
    (cons 'racket
      (make-%language racket:mode
        '("a" "bc" "1" "#\\(" "#\\)" "#\\\"" "#\\;" "#\\ " "#\\a" "|q r|" "#:k" "#t")
        '("\"x\"" "\"(\"" "\"a\\\"b\"" "#rx\"a\"" "#\"b\"")
        '(("(" . ")") ("[" . "]") ("{" . "}") ("#(" . ")") ("#hash(" . ")"))
        '("'" "`" "," ",@" "#'")
        '("; c\n " "; (\n " ";\n " "#| c |#" "#| ( |#" "#;x " "#;(y) ")))
    (cons 'emacs-lisp
      (make-%language emacs-lisp:mode
        '("a" "bc" "1" "?(" "?\\(" "?)" "?\\)" "?\"" "?;" "?\\;" "?\\ " "? " "?a" ".")
        '("\"x\"" "\"(\"" "\"a\\\"b\"")
        '(("(" . ")") ("[" . "]") ("#(" . ")"))
        '("'" "`" "," ",@" "#'")
        '("; c\n " "; (\n " ";\n " "; )\"\n ")))
    (cons 'javascript
      (make-%language javascript:mode
        '("a" "bc" "1" "+" "," ";" "x.y" "=")
        '("\"x\"" "'('" "'\\''" "\"(\"" "\"a\\\"b\"" "`t`")
        '(("(" . ")") ("[" . "]") ("{" . "}"))
        '()
        '("// c\n " "// (\n " "//\n " "/* c */" "/* ( \" */" "/*\n )*/")))
    (cons 'clojure
      (make-%language clojure:mode
        '("a" "bc" "1" ":k" "#")
        '("\"x\"" "\"(\"" "\"a\\\"b\"")
        '(("(" . ")") ("[" . "]") ("{" . "}"))
        '()
        '("; c\n " "; (\n " ";\n ")))
    (cons 'ron
      (make-%language ron:mode
        '("a" "bc" "1" "k:" ":" "(" "a(b" "'a b'" "#")
        '("'x'" "'('" "''" "'''\n (x\n '''" "'a\\'b'")
        '(("[" . "]") ("{" . "}") ("[\n " . "\n ]") ("{\n " . "\n }"))
        '()
        '("; c\n " "; (\n " ";\n ")))
    (cons 'dust
      (make-%language dust:mode
        '("a" "bc" "1" "#")
        '("\"x\"" "\"(\"" "\"a\\\"b\"")
        '(("(" . ")") ("[" . "]"))
        '()
        '("; c\n " "; (\n " ";\n " "#;x ")))
    (cons 'sql
      (make-%language sql:mode
        '("a" "bc" "1" "," ";" "x=")
        '("'x'" "\"(\"" "'('" "$$ a 'b' $$" "E'a\\'b'")
        '(("(" . ")") ("[" . "]"))
        '()
        '("-- c\n " "-- (\n " "/* c */" "/* ( ' */" "/*\n )*/")))))

(define languages (map car %languages))

(define (%language-named name) (cdr (assq name %languages)))

(define (mode name) (%language-mode (%language-named name)))

(define %separator
  (weighted (cons 4 (element-of '(" " ""))) (cons 1 (element-of '("\n " "  " "\n\n ")))))

(define %deepest 3)

;; Only two lists may touch: splice and transpose join what a bracket or a
;; blank no longer separates, as Emacs's commands do. A # before a list's
;; closer would join the next bracket the same way.
(define (%between previous blank next)
  (if (and (string=? blank "")
           (not (and (%bracketed? previous) (%bracketed? next) (not (%ends-in-hash? previous)))))
      " "
      blank))

(define (%ends-in-hash? datum)
  (let ([n (string-length datum)])
    (and (fx> n 1) (char=? (string-ref datum (fx- n 2)) #\#))))

(define (%bracketed? datum) (and (memv (string-ref datum 0) '(#\( #\[ #\{)) #t))

(define (%list language depth pair least)
  (lambda ()
    (let ([inside (draw (%data language (fx+ depth 1) least))])
      (string-append (car pair) inside (cdr pair)))))

;; Two lists of one kind, or two strings, side by side, which join needs.
(define (%twins language depth)
  (lambda ()
    (let* ([pair (draw (element-of (cons #f (%language-brackets language))))]
           [one (if pair (%list language depth pair 1) (element-of (%language-strings language)))]
           [first (draw one)]
           [between (draw %separator)])
      (let ([second (draw one)])
        (string-append first (%between first between second) second)))))

(define (%datum language depth)
  (let ([atom (element-of (%language-atoms language))]
        [prefixes (%language-prefixes language)]
        [deeper? (fx< depth %deepest)])
    (weighted
      (cons 6 atom)
      (cons 2 (element-of (%language-strings language)))
      (cons 1 (element-of (%language-comments language)))
      (if (null? prefixes)
          (cons 0 atom)
          (cons 1 (lambda ()
                    (let* ([prefix (draw (element-of prefixes))]
                           [datum (draw (if deeper? (%datum language (fx+ depth 1)) atom))])
                      (string-append prefix datum)))))
      (cons (if deeper? (if (fx= depth 0) 10 5) 0)
        (lambda ()
          (let ([pair (draw (element-of (%language-brackets language)))])
            (draw (%list language depth pair 0)))))
      (cons (if deeper? 2 0) (%twins language depth)))))

(define (%spaced language depth)
  (lambda ()
    (let* ([blank (draw %separator)] [datum (draw (%datum language depth))])
      (cons blank datum))))

(define (%written parts after)
  (let loop ([parts parts] [previous #f] [texts '()])
    (if (null? parts)
        (apply string-append (reverse (cons after texts)))
        (let ([blank (caar parts)] [datum (cdar parts)])
          (loop (cdr parts) datum
                (cons* datum (if previous (%between previous blank datum) blank) texts))))))

(define (%data language depth least)
  (lambda ()
    (let* ([parts (draw (list-of (%spaced language depth) least 3))]
           [after (draw %separator)])
      (%written parts after))))

;; A whole text holds a list with something in it, or two that join can
;; join, so a structure command drawn a position in it has work to do.
(define (%top language)
  (let ([full-list (lambda ()
                     (let ([pair (draw (element-of (%language-brackets language)))])
                       (draw (%list language 0 pair 1))))])
    (lambda ()
      (let* ([before (draw (list-of (%spaced language 0) 0 2))]
             [blank (draw %separator)]
             [core (draw (one-of full-list (%twins language 0)))]
             [behind (draw (list-of (%spaced language 0) 0 2))]
             [after (draw %separator)])
        (%written (append before (list (cons blank core)) behind) after)))))

;; A few such texts still lex as unbalanced, where two pieces written side
;; by side join into another lexeme, so ask balanced?.
(define (text name)
  (%top (%language-named name)))

(define (lexemes buffer)
  (vector->list ((syntax:lexer (modes:major-mode buffer)) (buffers:document buffer))))

(define (%class? l class) (eq? (syntax:lexeme-class l) class))

;; A line comment may run to the text's end; a string, block comment or
;; symbol left open does not count as balanced.
(define (balanced? buffer)
  (let ([doc (buffers:document buffer)])
    (let loop ([ls (lexemes buffer)] [depth 0])
      (if (null? ls)
          (fx= depth 0)
          (let ([l (car ls)])
            (cond
              [(%class? l (syntax:class open)) (loop (cdr ls) (fx+ depth 1))]
              [(%class? l (syntax:class close))
               (and (fx> depth 0) (not (syntax:lexeme-mismatched? l)) (loop (cdr ls) (fx- depth 1)))]
              [(syntax:lexeme-open-ended? l)
               (let ([start (syntax:lexeme-start l)])
                 (and (%class? l (syntax:class comment))
                      (or (eqv? (document:token doc start) #\;)
                          (and (memv (document:token doc start) '(#\/ #\-))
                               (eqv? (document:token doc (fx+ start 1)) (document:token doc start))))
                      (loop (cdr ls) depth)))]
              [else (loop (cdr ls) depth)]))))))

;; Comments are left out. A node's start counts the prefixes before it,
;; and its bracket does not.
(define-record-type node
  (sealed #t)
  (fields kind start bracket end inner-start inner-end children))

(define (tree buffer)
  (let ([length (document:length (buffers:document buffer))])
    (let loop ([ls (lexemes buffer)] [children '()] [open '()] [prefix #f])
      (if (null? ls)
          (make-node 'list 0 0 length 1 (fx- length 1) (reverse children))
          (let* ([l (car ls)] [start (syntax:lexeme-start l)] [end (syntax:lexeme-end l)])
            (cond
              [(%class? l (syntax:class comment)) (loop (cdr ls) children open prefix)]
              [(%class? l (syntax:class prefix)) (loop (cdr ls) children open (or prefix start))]
              [(%class? l (syntax:class open))
               (loop (cdr ls) '() (cons (list (or prefix start) start end children) open) #f)]
              [(%class? l (syntax:class close))
               (let ([outer (car open)])
                 (loop (cdr ls)
                       (cons (make-node 'list (car outer) (cadr outer) end (caddr outer) start (reverse children)) (cadddr outer))
                       (cdr open) #f))]
              [else
               (loop (cdr ls)
                     (cons (make-node (if (%class? l (syntax:class string)) 'string 'atom) (or prefix start) start end #f #f '())
                           children)
                     open #f)]))))))
