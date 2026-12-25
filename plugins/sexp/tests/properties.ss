#!tuna
(import (tuna) (test) (property) (options) (buffers) (document) (views) (modes) (kill-ring) (syntax) (sexp)
        (editing-test scene) (sexp-test scene) (sexp-test texts) (buffers-test edits))

;; What opens the strings the generator writes, stated here rather than
;; found as sexp finds it, so that a wrong rule there is seen.
(define (opening-length s)
  (define (opens? opener)
    (let ([n (string-length opener)])
      (and (<= n (string-length s)) (string=? opener (substring s 0 n)))))
  (string-length (or (find opens? '("#rx\"" "#\"" "E'" "$$")) " ")))

(define (closing-length s) (if (char=? (string-ref s 0) #\$) 2 1))

(define (char-literal? language atom)
  (and (> (string-length atom) 1)
       (or (and (char=? (string-ref atom 0) #\#) (char=? (string-ref atom 1) #\\))
           (and (eq? language 'emacs-lisp) (char=? (string-ref atom 0) #\?)))))

;; A piece is what a command must not lose: an atom, a character of a
;; string or a comment, without its blanks and parentheses. Each comes
;; with the position where it ends. An atom is split at the positions of
;; cuts, though never a character literal after its escape. A # alone is
;; no piece: a bracket put or moved against it opens a vector with it, as
;; typing one there would.
(define (pieces language buffer cuts)
  (define doc (buffers:document buffer))
  (define (text from to) (buffers:text-between doc from to))
  (define (atom-pieces start end)
    (let ([inside (filter (lambda (q)
                            (and (< start q end) (not (and (char-literal? language (text start end)) (<= (- q start) 2)))))
                          cuts)])
      (let loop ([ends (append (list-sort < inside) (list end))] [from start])
        (if (null? ends)
            '()
            (let ([rest (loop (cdr ends) (car ends))] [atom (text from (car ends))])
              (if (string=? atom "#") rest (cons (cons (car ends) atom) rest)))))))
  (define (string-pieces start end)
    (let* ([s (text start end)] [last (- (string-length s) (closing-length s))])
      (let loop ([i (opening-length s)] [found '()])
        (cond
          [(>= i last) (reverse found)]
          [(memv (string-ref s i) '(#\( #\))) (loop (+ i 1) found)]
          [else (loop (+ i 1) (cons (cons (+ start i 1) (list 'string (string-ref s i))) found))]))))
  (define (comment-piece start end)
    (list (cons end (list 'comment
                      (list->string (filter (lambda (c) (not (memv c '(#\space #\newline #\( #\)))))
                                            (string->list (text start end))))))))
  (apply append
    (map (lambda (l)
           (let ([start (syntax:lexeme-start l)] [end (syntax:lexeme-end l)] [class (syntax:lexeme-class l)])
             (cond
               [(eq? class (syntax:class atom)) (atom-pieces start end)]
               [(eq? class (syntax:class string)) (string-pieces start end)]
               [(eq? class (syntax:class comment)) (comment-piece start end)]
               [else '()])))
         (sexp-test/texts:lexemes buffer))))

(define (values-of pieces) (map cdr pieces))

(define (ending-by pieces position) (length (filter (lambda (p) (<= (car p) position)) pieces)))

(define (variants language buffer cuts)
  (list (pieces language buffer '()) (pieces language buffer cuts)))

(define (slice items from to) (list-head (list-tail items from) (- to from)))

;; A cursor there splits a bracket, a prefix, a comment's delimiter,
;; what opens a string or a # from what it starts, as typing would, so
;; only the balance is checked.
(define (inside-a-token? buffer position)
  (let ([l (syntax:lexeme-at buffer position)])
    (and l (< (syntax:lexeme-start l) position)
         (cond
           [(eq? (syntax:lexeme-class l) (syntax:class atom))
            (and (= position (+ (syntax:lexeme-start l) 1))
                 (eqv? (document:token (buffers:document buffer) (syntax:lexeme-start l)) #\#))]
           [(eq? (syntax:lexeme-class l) (syntax:class string))
            (let* ([start (syntax:lexeme-start l)] [end (syntax:lexeme-end l)]
                   [s (buffers:text-between (buffers:document buffer) start end)])
              (not (<= (+ start (opening-length s)) position (- end (closing-length s)))))]
           [else #t]))))

(define (all-nodes node)
  (cons node (apply append (map all-nodes (sexp-test/texts:node-children node)))))

(define (kind? node . kinds) (and (memq (sexp-test/texts:node-kind node) kinds) #t))

(define (lists root) (filter (lambda (n) (kind? n 'list)) (cdr (all-nodes root))))

(define (between from to) (if (> from to) '() (cons from (between (+ from 1) to))))

(define (within node) (between (+ (sexp-test/texts:node-start node) 1) (- (sexp-test/texts:node-end node) 1)))

(define (inside node)
  (let ([inner (filter (lambda (n) (kind? n 'list)) (sexp-test/texts:node-children node))])
    (filter (lambda (p)
              (not (exists (lambda (n) (< (sexp-test/texts:node-start n) p (sexp-test/texts:node-end n))) inner)))
            (between (sexp-test/texts:node-inner-start node) (sexp-test/texts:node-inner-end node)))))

(define (innermost root position)
  (fold-left (lambda (found n) (if (memv position (inside n)) n found)) #f (lists root)))

(define (siblings root)
  (apply append
    (map (lambda (n)
           (let ([children (sexp-test/texts:node-children n)])
             (if (null? children) '() (map cons (list-head children (- (length children) 1)) (cdr children)))))
         (all-nodes root))))

(define (gap pair) (between (sexp-test/texts:node-end (car pair)) (sexp-test/texts:node-start (cdr pair))))

(define (positions-of procedure nodes) (apply append (map procedure nodes)))

(define (starts nodes) (map sexp-test/texts:node-start nodes))
(define (ends nodes) (map sexp-test/texts:node-end nodes))
(define (atom-interiors nodes) (positions-of within (filter (lambda (n) (kind? n 'atom)) nodes)))
(define (string-interiors root) (positions-of within (filter (lambda (n) (kind? n 'string)) (all-nodes root))))

(define (kill-positions root n)
  (let ([nodes (cdr (all-nodes root))])
    (append ((if (> n 0) starts ends) nodes) (atom-interiors nodes))))

(define (raise-positions root n)
  (let ([held (positions-of sexp-test/texts:node-children (lists root))])
    (append ((if (> n 0) starts ends) held) (atom-interiors held))))

(define (split-positions root n)
  (append (positions-of inside (lists root)) (string-interiors root) (atom-interiors (cdr (all-nodes root)))))

(define (join-positions root n)
  (positions-of gap
    (filter (lambda (pair)
              (and (kind? (car pair) 'list 'string) (kind? (cdr pair) (sexp-test/texts:node-kind (car pair)))))
            (siblings root))))

(define (splice-positions root n)
  (append (positions-of inside (lists root)) (string-interiors root)))

(define (with-children root)
  (filter (lambda (n) (pair? (sexp-test/texts:node-children n))) (lists root)))

(define (slurp-positions neighbour)
  (lambda (root n)
    (positions-of inside
      (if (< n 0)
          (with-children root)
          (filter (lambda (l) (kind? l 'list)) (map neighbour (siblings root)))))))

(define (barf-positions root n) (positions-of inside (with-children root)))

(define (transpose-positions root n) (positions-of gap (siblings root)))

(define (pair-positions root n)
  (cond
    [(= n 0) (between 1 (- (sexp-test/texts:node-end root) 1))]
    [else ((if (> n 0) starts ends) (cdr (all-nodes root)))]))

(define (delete-pair-positions root n)
  (positions-of (lambda (node)
                  (between (max 1 (- (sexp-test/texts:node-bracket node) 1)) (sexp-test/texts:node-bracket node)))
    (filter (lambda (n) (kind? n 'list 'string)) (cdr (all-nodes root)))))

(define refusals
  '("in a string" "in a comment" "in a character literal" "in an escape" "at top level" "no next sexp" "no previous sexp"
    "no sexp to give up" "no two sexps to swap" "no list or string to join" "not before a list or string"
    "the lists are of different kinds" "the strings are of different kinds" "the region is not balanced"
    "the brackets do not match" "the brackets would not balance"))

(define (empty-kill-ring!)
  (editing-test/scene:with-setting kill-ring:max 0 (lambda () (kill-ring:push! (list "")))))

(define (buffer-of language text)
  (buffers-test/edits:killed-after-case
    (sexp-test/scene:show-in! (sexp-test/texts:mode language) (string-append "‸" text) #\‸ #\¦)))

(define (contents buffer) (document:text (buffers:document buffer)))

;; What a kill takes is one stretch of the text, and the pieces left are
;; the pieces there were, less one stretch.
(define (kill-problems language buffer text after before-variants check-pieces?)
  (let* ([killed (if (null? (kill-ring:entries)) "" (kill-ring:text (car (kill-ring:entries))))]
         [n (string-length after)]
         [left (values-of (pieces language buffer '()))])
    (append
      (if (exists (lambda (i) (string=? text (string-append (substring after 0 i) killed (substring after i n))))
                  (between 0 n))
          '()
          (list (list 'killed killed 'left after)))
      (if (or (not check-pieces?) (exists (lambda (there) (stretch-gone? (values-of there) left)) before-variants))
          '()
          (list (list 'pieces (map values-of before-variants) 'left left))))))

(define (stretch-gone? there left)
  (let ([more (- (length there) (length left))])
    (and (>= more 0)
         (exists (lambda (i) (equal? left (append (list-head there i) (list-tail there (+ i more)))))
                 (between 0 (length left))))))

;; A raise drops what its list holds on either side of what it keeps,
;; which starts or ends at the cursor, or is the region.
(define (raised? there left point mark n)
  (let* ([values (values-of there)] [size (length values)]
         [anchor (ending-by there (if mark (min point mark) point))]
         [other (and mark (ending-by there (max point mark)))]
         [starts (cond [mark (list anchor)] [(> n 0) (list anchor)] [else (between 0 anchor)])]
         [stops (lambda (j) (cond [mark (list other)] [(> n 0) (between j size)] [else (list anchor)]))])
    (exists (lambda (j)
              (exists (lambda (k)
                        (let ([kept (slice values j k)])
                          (exists (lambda (i)
                                    (exists (lambda (l)
                                              (equal? left (append (list-head values i) kept (list-tail values l))))
                                            (between k size)))
                                  (between 0 j))))
                      (stops j)))
            starts)))

(define (without-quotes text string)
  (let* ([start (- (syntax:lexeme-start string) 1)] [end (- (syntax:lexeme-end string) 1)]
         [q (+ start (opening-length (substring text start end)) -1)])
    (string-append (substring text 0 q) (substring text (+ q 1) (- end 1)) (substring text end (string-length text)))))

(define (without-blanks s) (filter (lambda (c) (not (memv c '(#\space #\newline)))) (string->list s)))

(define (sorted values)
  (list-sort (lambda (a b) (string<? (format "~s" a) (format "~s" b))) values))

;; splice inside a string, and delete-pair before one, take its quotes,
;; so what it held is code and need not be balanced.
(define (string-losing-quotes who buffer point)
  (define (string-lexeme l) (and l (eq? (syntax:lexeme-class l) (syntax:class string)) l))
  (case who
    [(splice)
     (let ([l (syntax:string-or-comment-at buffer point)])
       (and l (< (syntax:lexeme-start l) point) (string-lexeme l)))]
    [(delete-pair)
     (let ([doc (buffers:document buffer)])
       (let skip ([q point])
         (if (memv (document:token doc q) '(#\space #\tab #\newline))
             (skip (+ q 1))
             (string-lexeme (syntax:lexeme-starting-at buffer q)))))]
    [else #f]))

(define (command-problems who command arguments language buffer text point mark n)
  (let* ([cuts (if mark (list point mark) (list point))]
         ;; ron reads the same characters as a key or a value by where
         ;; they stand, so its atoms change with its structure.
         [check-pieces? (not (or (eq? language 'ron) (exists (lambda (p) (inside-a-token? buffer p)) cuts)))]
         [before-variants (variants language buffer (if (memq who '(kill backward-kill raise split insert-parentheses)) cuts '()))]
         [string (string-losing-quotes who buffer point)])
    (empty-kill-ring!)
    (let* ([reports (editing-test/scene:reports-during
                      (lambda () (apply editing-test/scene:run command arguments)))]
           [after (contents buffer)])
      (cond
        [(pair? reports)
         (cond
           [(not (and (null? (cdr reports)) (member (cadar reports) refusals))) (list (list 'reported reports))]
           [(string=? text after) '()]
           [else (list (list 'refused (cadar reports) 'but-changed-to after))])]
        [string
         (if (equal? (without-blanks (without-quotes text string)) (without-blanks after))
             '()
             (list (list 'took-more-than-the-quotes after)))]
        [else
         (let ([balance (if (sexp-test/texts:balanced? buffer) '() (list (list 'unbalanced after)))])
           (append balance
             (case who
               [(kill backward-kill) (kill-problems language buffer text after before-variants check-pieces?)]
               [else
                (let ([left (pieces language buffer '())])
                  (if (or (not check-pieces?)
                          (exists (lambda (there) (kept? who there left point mark n)) before-variants))
                      '()
                      (list (list 'pieces (map values-of before-variants) 'became (values-of left) 'in after))))])))]))))

(define (kept? who there left point mark n)
  (case who
    [(raise) (raised? there (values-of left) point mark n)]
    [(transpose) (equal? (sorted (values-of there)) (sorted (values-of left)))]
    ;; Joining two strings drops what is between them, a comment too, as
    ;; paredit-join-sexps does.
    [(join) (or (equal? (values-of there) (values-of left))
                (equal? (without-comments there) (without-comments left)))]
    [else (equal? (values-of there) (values-of left))]))

(define (without-comments pieces)
  (filter (lambda (v) (not (and (pair? v) (eq? (car v) 'comment)))) (values-of pieces)))

(define (position applies length)
  (let ([anywhere (integer-in 1 (- length 1))]
        [applies (list-sort < (filter (lambda (p) (< 0 p length)) applies))])
    (if (null? applies)
        anywhere
        (weighted (cons 8 (element-of applies)) (cons 1 anywhere)))))

;; Known faults, each an example in structure.ss, so no cursor is drawn
;; there: after a backslash in a string of a mode that names no escape;
;; inside a |bar| symbol or a symbol with an escape, which the commands cut
;; as any atom; inside a character literal that has no backslash, such as
;; Emacs Lisp's ?(.
(define (known-fault? language buffer position)
  (let ([l (syntax:lexeme-at buffer position)] [doc (buffers:document buffer)])
    (and l (< (syntax:lexeme-start l) position)
         (let ([text (buffers:text-between doc (syntax:lexeme-start l) (syntax:lexeme-end l))])
           (cond
             [(eq? (syntax:lexeme-class l) (syntax:class string))
              (and (not (syntax:mode-escape (sexp-test/texts:mode language)))
                   (eqv? (document:token doc (- position 1)) #\\))]
             [(not (eq? (syntax:lexeme-class l) (syntax:class atom))) #f]
             [(char-literal? language text)
              (and (char=? (string-ref text 0) #\?) (not (char=? (string-ref text 1) #\\)))]
             [else (exists (lambda (c) (memv c '(#\| #\\))) (string->list text))])))))

;; A fault that needs one kind of text, such as two lists that touch, is
;; missed by most runs of 100 cases.
(property-cases 300)

(define (check-command who command counts positions region? languages)
  (check-property ([language (element-of languages)]
                   [text (sexp-test/texts:text language)]
                   [n (element-of counts)])
    (let ([b (buffer-of language text)])
      (assume (sexp-test/texts:balanced? b))
      ;; Known faults, with examples in structure.ss: split and join take
      ;; one character for the whole of SQL's $$ or E'.
      (assume (not (and (memq who '(split join)) (eq? language 'sql) (exists (lambda (c) (memv c '(#\$ #\E))) (string->list text)))))
      (let* ([root (sexp-test/texts:tree b)]
             [length (document:length (buffers:document b))]
             [point (begin (assume (> length 1)) (draw (position (positions root n) length)))]
             [mark (and region?
                        (let* ([holding (innermost root point)]
                               [same (if holding (inside holding) '())])
                          (draw (weighted (cons 4 (constant #f))
                                          (cons 2 (position same length))
                                          (cons 1 (integer-in 1 (- length 1)))))))]
             [view (editing-test/scene:view)])
        (assume (not (exists (lambda (p) (and p (known-fault? language b p))) (list point mark))))
        (views:set-point! view point)
        (views:set-mark! view mark)
        (check-equal? '()
          (command-problems who command
            (cond [(memq who '(split join splice transpose delete-pair)) '()] [else (list n)])
            language b text point (and mark (not (= mark point)) mark) n))))))

(test "kill keeps balanced text balanced and takes exactly what it puts on the kill ring"
  (check-command 'kill sexp:kill '(1 1 2 -1) kill-positions #f sexp-test/texts:languages))

(test "backward-kill keeps balanced text balanced and takes exactly what it puts on the kill ring"
  (check-command 'backward-kill sexp:backward-kill '(1 1 2 -1) (lambda (root n) (kill-positions root (- n))) #f sexp-test/texts:languages))

(test "raise keeps balanced text balanced and keeps what it raises whole"
  (check-command 'raise sexp:raise '(1 1 2 -1) raise-positions #t sexp-test/texts:languages))

(test "split keeps balanced text balanced and loses no atom"
  (check-command 'split sexp:split '(1) split-positions #f sexp-test/texts:languages))

(test "join keeps balanced text balanced and loses no atom"
  (check-command 'join sexp:join '(1) join-positions #f sexp-test/texts:languages))

(test "splice keeps balanced text balanced and loses no atom"
  (check-command 'splice sexp:splice '(1) splice-positions #f sexp-test/texts:languages))

(test "slurp-forward keeps balanced text balanced and loses no atom"
  (check-command 'slurp-forward sexp:slurp-forward '(1 2 -1) (slurp-positions car) #f sexp-test/texts:languages))

(test "slurp-backward keeps balanced text balanced and loses no atom"
  (check-command 'slurp-backward sexp:slurp-backward '(1 2 -1) (slurp-positions cdr) #f sexp-test/texts:languages))

(test "barf-forward keeps balanced text balanced and loses no atom"
  (check-command 'barf-forward sexp:barf-forward '(1 2 -1) barf-positions #f sexp-test/texts:languages))

(test "barf-backward keeps balanced text balanced and loses no atom"
  (check-command 'barf-backward sexp:barf-backward '(1 2 -1) barf-positions #f sexp-test/texts:languages))

(test "transpose keeps balanced text balanced and only swaps"
  (check-command 'transpose sexp:transpose '(1) transpose-positions #f sexp-test/texts:languages))

(test "insert-parentheses keeps balanced text balanced and loses no atom"
  (check-command 'insert-parentheses sexp:insert-parentheses '(0 1 2 -1) pair-positions #t (remq 'ron sexp-test/texts:languages)))

(test "delete-pair keeps balanced text balanced and loses no atom"
  (check-command 'delete-pair sexp:delete-pair '(1) delete-pair-positions #f sexp-test/texts:languages))
