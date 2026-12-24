#!tuna
(import (tuna) (test) (test-runner) (treesit) (dust lexer) (tree-sitter))

;; Stardust's tree-sitter grammar is the reference for where strings,
;; comments and brackets are; it is not distributed, so the comparison
;; runs where a user names it, as the highlighting tests do.
(define grammar-file (getenv "DUST_GRAMMAR"))
(unless (and grammar-file (path-absolute? grammar-file) (file-regular? grammar-file))
  (test-runner:skip-file "set DUST_GRAMMAR to the absolute path of a Stardust DUST grammar to compare the lexer with it"))

(define parser (make-parser (load-language grammar-file "dust")))

(define (character-indices text)
  (let ([v (make-vector (+ (bytevector-length (string->utf8 text)) 1) 0)])
    (let loop ([i 0] [b 0])
      (vector-set! v b i)
      (when (< i (string-length text))
        (let ([c (char->integer (string-ref text i))])
          (loop (+ i 1) (+ b (cond [(< c #x80) 1] [(< c #x800) 2] [(< c #x10000) 3] [else 4]))))))
    v))

;; A template's string starts after its ~, which the lexer reads as a
;; prefix.
(define (reference-spans text)
  (let ([at (character-indices text)] [spans '()] [errors '()])
    (let walk ([node (tree-root-node (parser-parse parser text))])
      (let ([start (vector-ref at (node-start-byte node))] [end (vector-ref at (node-end-byte node))] [type (node-type node)])
        (when (or (node-error? node) (node-missing? node))
          (set! errors (cons (cons start end) errors)))
        (cond
          [(member type '("string" "fence_string" "multiline_string")) (set! spans (cons (list 'string start end) spans))]
          [(string=? type "quoted_template") (set! spans (cons (list 'string (+ start 1) end) spans))]
          [(string=? type "comment") (set! spans (cons (list 'comment start end) spans))]
          [(and (not (node-named? node)) (< start end) (member type '("(" "[" "{"))) (set! spans (cons (list 'open start end) spans))]
          [(and (not (node-named? node)) (< start end) (member type '(")" "]" "}"))) (set! spans (cons (list 'close start end) spans))]
          [else (for-each walk (node-children node))])))
    (values (reverse spans) errors)))

(define (lexer-spans text)
  (let ([spans '()])
    (lex text start-state values values #t
      (lambda (class start end depth open-ended? mismatched?)
        (when (memq class '(string comment open close)) (set! spans (cons (list class start end) spans))))
      (lambda (index state) #f))
    (reverse spans)))

;; Each difference as the span, the side that has it, and whether it is in
;; text the grammar reads as an error.
(define (differences text)
  (let-values ([(reference errors) (reference-spans text)])
    (let ([lexed (lexer-spans text)])
      (define (in-error? span) (exists (lambda (e) (and (< (car e) (caddr span)) (> (cdr e) (cadr span)))) errors))
      (define (marked side span) (list side span (substring text (cadr span) (caddr span)) (in-error? span)))
      (values (length reference)
              (append (map (lambda (s) (marked 'reference s)) (filter (lambda (s) (not (member s lexed))) reference))
                      (map (lambda (s) (marked 'lexer s)) (filter (lambda (s) (not (member s reference))) lexed)))))))

(define (resumed-differences text)
  (let ([all '()] [lines '()])
    (lex text start-state values values #t
      (lambda lexeme (set! all (cons lexeme all)))
      (lambda (index state) (set! lines (cons (cons index state) lines))))
    (filter values
      (map (lambda (line)
             (let* ([state (cdr line)] [from (or (state-open-start state) (car line))] [acc '()])
               (lex (substring text from (string-length text)) state (lambda (i) (+ i from)) (lambda (i) (+ i from)) #t
                 (lambda (class start . rest) (set! acc (cons (cons* class start rest) acc)))
                 (lambda (index state) #f))
               (and (not (equal? (reverse acc) (filter (lambda (l) (>= (cadr l) from)) (reverse all))))
                    (car line))))
           lines))))

(define cases
  '("(def x 1) ;c\n[don't 'a ; b' a;b]\n[don't 'a ; b' a ;b\n]\n(;first\n def x 1) ;last\n"
    "'a\\nb'\n~'a ,(str 'x') b'\n~''\n~'''\n hi ,name\n '''\n''don't''\n'''two consecutive apostrophes: '' here'''\n"
    "''ends with an apostrophe'''\n''\\u0027tis the season''\n'C:\\\\my files\\\\notes.txt'\n"
    "(get m /items/0/-1/01/-0)\n/a~1b\n/1,id\n/users/,id,/name\n/users/,id/name\n/a(b)c/d\n/a/,(f x)/b\n(/ 10 2)\n{/a 1}\n"
    "(do \\(if true 'yes' 'no') (other x))\n(def a #link 1 b `name c 2)\n#mute (f x)\n"
    "{[name age] true false 'name' name /a 1 a[;b 2}\n{\n 'long key' null\n}\n(import <text/rope>)\n<staff !admin 'a b'>\n"
    "(< n 1)\n(<= a b)\n[a,b c, d]\n~'Hi ,name,!'\n~'Hi ,name,, there'\n~'a, b'\n~'x,,y'\n~''a ,'x' b''\n"
    "(let [name 'Ada']\n  ~'''\n    Hello ,name\n    Sum ,(+ 1 2)\n    ''')\n{rates {arrakis 10 caladan 15}\n ; reserve percent\n reserve 10}\n"
    "x \\;y ,;z\n(f x);c\n'a';b\n[a'b'c 'd'e]\n`(a ,b ,@c)\n(defn greet 'Hello.' [name] ~'Hi ,name,!')\n{true false}\n{'true' 'false'}\n"
    "(str 'a' 'b')'c'\n~'multi\nline ,(f\n x) template'\n(f ~'a ,(g ;c\n  1) b')\n<a ;x\n b>\n(f <a b>)\n{/people/{id} 1}\n"
    "(rope/create text) (/ 10 2) (< n 1) (define defn x)\n(def text (str 'aé🙂中' '中𝄞'))\n/users/,id/name\n"
    "(defquery older [n] {find [?name]})\n(events/defworker job event handler)\n(defmacro ;name\n hi ;doc\n ''don't'' [] 'body')\n"
    "'''\n unterminated multiline\n"))

(test "for every string, comment and bracket the grammar finds in each case, the lexer has the same, and no other"
  (for-each (lambda (text) (let-values ([(count found) (differences text)]) (check-equal? (list text '()) (list text found)))) cases))

(test "in text the grammar reads as an error, a string its line leaves open ends there and a map being typed keeps its brace"
  (let-values ([(count found) (differences "(def x 'Ada\n(def y 1)\n{a}\n")])
    (check-equal? '((lexer (string 7 11) "'Ada" #t) (lexer (close 24 25) "}" #t)) found)))

(define (files-under path)
  (cond
    [(file-directory? path)
     (apply append (map (lambda (name) (files-under (string-append path "/" name))) (list-sort string<? (directory-list path))))]
    [(file-regular? path) (list path)]
    [else '()]))

(define (suffix? s suffix)
  (let ([n (string-length s)] [m (string-length suffix)]) (and (>= n m) (string=? (substring s (- n m) n) suffix))))

(define (lines-of text)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length text)) (reverse (if (< start i) (cons (substring text start i) acc) acc))]
      [(char=? (string-ref text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) acc))]
      [else (loop (+ i 1) start acc)])))

(define (dust-blocks text)
  (let loop ([lines (lines-of text)] [block #f] [blocks '()])
    (cond
      [(null? lines) (reverse blocks)]
      [(and (not block) (string=? (car lines) "```dust")) (loop (cdr lines) '() blocks)]
      [(and block (string=? (car lines) "```")) (loop (cdr lines) #f (cons (apply string-append (reverse block)) blocks))]
      [block (loop (cdr lines) (cons (string-append (car lines) "\n") block) blocks)]
      [else (loop (cdr lines) #f blocks)])))

;; DUST_CORPUS names files and folders, separated by colons: each .dust
;; file is a text, and so is each ```dust block of a .md file.
(define (corpus)
  (let ([paths (let ([v (getenv "DUST_CORPUS")]) (if v (filter (lambda (s) (> (string-length s) 0)) (split-colons v)) '()))])
    (apply append
      (map (lambda (file)
             (cond
               [(suffix? file ".dust") (list (cons file (call-with-input-file file get-string-all)))]
               [(suffix? file ".md")
                (let loop ([blocks (dust-blocks (call-with-input-file file get-string-all))] [i 0] [acc '()])
                  (if (null? blocks) (reverse acc) (loop (cdr blocks) (+ i 1) (cons (cons (format "~a#~a" file i) (car blocks)) acc))))]
               [else '()]))
           (apply append (map files-under paths))))))

(define (split-colons s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) #\:) (loop (+ i 1) (+ i 1) (cons (substring s start i) acc))]
      [else (loop (+ i 1) start acc)])))

(test "over the corpus, every difference from the grammar is in text it reads as an error, and each line resumes as the whole text lexes"
  (let ([texts (corpus)] [compared 0] [in-errors '()])
    (when (getenv "DUST_CORPUS") (check (pair? texts)))
    (for-each
      (lambda (named)
        (let-values ([(count found) (differences (cdr named))])
          (set! compared (+ compared count))
          (check-equal? (list (car named) '()) (list (car named) (filter (lambda (d) (not (cadddr d))) found)))
          (set! in-errors (append in-errors (map (lambda (d) (cons (car named) d)) found)))
          (check-equal? (list (car named) '()) (list (car named) (resumed-differences (cdr named))))))
      texts)
    (printf "~a texts, ~a spans of the grammar, ~a differences in text it reads as an error\n" (length texts) compared (length in-errors))
    (for-each (lambda (d) (printf "  ~s\n" d)) in-errors)))
