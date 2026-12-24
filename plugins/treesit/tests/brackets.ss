#!tuna
(import (tuna) (test) (test-runner) (tables) (buffers) (document) (modes) (languages) (syntax) (syntax-highlighting)
        (treesit) (treesit highlight) (python) (treesit-test) (treesit-test grammar) (treesit-test session))

(define python python:python)
(treesit-test/grammar:build-python! (languages:grammar-commit python) (treesit:grammar-file python))

(define used '())

(tables:set! syntax:bracket-users 'brackets-test (lambda (b) (and (memq b used) #t)))

(define (use! b)
  (set! used (cons b used))
  (syntax-highlighting:update! b)
  b)

(define (brackets b)
  (let ([doc (buffers:document b)])
    (map (lambda (s) (list (document:text doc (car s) (cadr s)) (cdr (assq 'bracket (caddr s)))))
         (buffers:spans (buffers:layer b syntax:brackets) 0 (document:length doc)))))

(define (brackets-become b expected) (test-runner:wait-for-value expected (lambda () (brackets b))))

(define (spans-of b) (buffers:spans (buffers:layer b syntax:brackets) 0 (document:length (buffers:document b))))

(define (python-buffer text) (treesit-test:buffer "brackets.py" text python:mode))

;; A buffer opened on the edited text is the reference for what the edits
;; must leave.
(define (as-fresh b)
  (let ([fresh (use! (python-buffer (treesit-test:text-of b)))])
    ;; The job answers brackets with its first answer, before any face.
    (test-runner:wait-until
      (lambda () (and (pair? (treesit-test:spans fresh)) (equal? (spans-of fresh) (spans-of b)))))
    (buffers:kill! fresh)))

(test "a bracket of Python code gets a span with its depth, counted from the start of the text"
  (brackets-become (use! (python-buffer "x = f(a[1], {'k': g()})\ny = [(1,\n      2)]\n"))
    '(("(" 1) ("[" 2) ("]" 2) ("{" 2) ("(" 3) (")" 3) ("}" 2) (")" 1) ("[" 1) ("(" 2) (")" 2) ("]" 1))))

(test "a bracket inside a string or a comment gets none; an f-string's replacement field is code, so its braces do"
  (brackets-become (use! (python-buffer "s = '(['  # ) and {\nt = \"\"\"\n(\n\"\"\"\nu = f'({v})'\n"))
    '(("{" 1) ("}" 1))))

(test "a closing bracket with no opening is unmatched, and one of another shape than its opening mismatched"
  (brackets-become (use! (python-buffer "x = 1)\ny = (2]\n"))
    '((")" unmatched) ("(" 1) ("]" mismatched))))

(test "the spans go while no plugin uses brackets, and come back when one does"
  (let ([b (use! (python-buffer "f(x)\n"))])
    (brackets-become b '(("(" 1) (")" 1)))
    (set! used (remq b used))
    (syntax-highlighting:update! b)
    (brackets-become b '())
    (use! b)
    (brackets-become b '(("(" 1) (")" 1)))))

(test "after an edit, the depths of the brackets after it are counted again"
  (let ([b (use! (python-buffer "a = (b)\nc = [d, (e)]\n"))])
    (brackets-become b '(("(" 1) (")" 1) ("[" 1) ("(" 2) (")" 2) ("]" 1)))
    (buffers:insert! b (treesit-test:line-start b 2) "(")
    (brackets-become b '(("(" 1) (")" 1) ("(" 1) ("[" 2) ("(" 3) (")" 3) ("]" 2)))
    (as-fresh b)
    (buffers:insert! b (- (document:length (buffers:document b)) 1) ")")
    (brackets-become b '(("(" 1) (")" 1) ("(" 1) ("[" 2) ("(" 3) (")" 3) ("]" 2) (")" 1)))
    (as-fresh b)
    (let ([at (treesit-test:line-start b 2)])
      (buffers:replace! b at (+ at 1) "'")
      (buffers:insert! b (+ at 1) "'"))
    (brackets-become b '(("(" 1) (")" 1) ("[" 1) ("(" 2) (")" 2) ("]" 1) (")" unmatched)))
    (as-fresh b)
    (let ([at (treesit-test:line-start b 2)])
      (buffers:replace! b at (+ at 2) ""))
    (brackets-become b '(("(" 1) (")" 1) ("[" 1) ("(" 2) (")" 2) ("]" 1) (")" unmatched)))
    (as-fresh b)))

(test "a string made by an edit takes the brackets in it out of the code, and unmaking it puts them back"
  (let ([b (use! (python-buffer "x = 1\ny = (2)\nz = [3]\n"))])
    (brackets-become b '(("(" 1) (")" 1) ("[" 1) ("]" 1)))
    (buffers:insert! b (treesit-test:line-start b 2) "\"\"\"")
    (as-fresh b)
    (buffers:insert! b (treesit-test:line-start b 3) "\"\"\"")
    (brackets-become b '(("[" 1) ("]" 1)))
    (as-fresh b)
    (let ([at (treesit-test:line-start b 2)])
      (buffers:replace! b at (+ at 3) "(")
      (buffers:replace! b (treesit-test:line-start b 3) (+ (treesit-test:line-start b 3) 3) ")"))
    (brackets-become b '(("(" 1) ("(" 2) (")" 2) (")" 1) ("[" 1) ("]" 1)))
    (as-fresh b)))

(test "brackets count characters where tree-sitter counts bytes"
  (let ([b (use! (python-buffer "s = 'é日😀'; f([s])\n"))])
    (brackets-become b '(("(" 1) ("[" 2) ("]" 2) (")" 1)))
    (buffers:insert! b 1 "😀 = 1\n")
    (brackets-become b '(("(" 1) ("[" 2) ("]" 2) (")" 1)))
    (as-fresh b)))

(define shipped (map (lambda (file) (cons file #f)) (treesit-test/session:shipped)))

(define (input pairs) (list (treesit:grammar-file python) "python" shipped '() '() pairs))

(define pairs '((#\( . #\)) (#\[ . #\]) (#\{ . #\})))

;; Each character's bracket value, as a buffer's layer would hold it.
(define (painted! v answer)
  (let-values ([(start end spans) (if (vector? answer) (values 0 (vector-length v) answer) (apply values answer))])
    (do ([i start (+ i 1)]) ((= i end)) (vector-set! v i #f))
    (vector-for-each (lambda (s) (vector-set! v (car s) (cdr (assq 'bracket (caddr s))))) spans)
    v))

(define (settled! highlight doc since v)
  (let loop ([since since])
    (let-values ([(layers data . more) (highlight doc (input pairs) since)])
      (painted! v (cadr layers))
      (if (and (pair? more) (car more)) (loop '()) v))))

(define (fresh-values text)
  (settled! (make-highlight (make-compiled-queries)) (document:from-utf8 (string->utf8 text)) '() (make-vector (string-length text) #f)))

(define (slice v from to)
  (let ([out (make-vector (- to from))])
    (do ([i from (+ i 1)]) ((= i to) out) (vector-set! out (- i from) (vector-ref v i)))))

(define pieces '#("(" ")" "[" "]" "{" "}" "'" "\"" "\"\"\"" "#" "\n" "x" "f(" " " "é" "{a}"))

(test "after any edits, the brackets are those of the text read afresh"
  (let ([highlight (make-highlight (make-compiled-queries))] [seed 7])
    (define (random! n) (set! seed (mod (+ (* seed 1103515245) 12345) 2147483648)) (mod (quotient seed 65536) n))
    (let loop ([round 0] [text (treesit-test:sample "sample")] [v #f])
      (let ([v (or v (settled! highlight (document:from-utf8 (string->utf8 text)) '() (make-vector (string-length text) #f)))])
        (check-equal? (fresh-values text) v)
        (when (< round 60)
          (let edit ([k (+ 1 (random! 3))] [text text] [v v] [since '()])
            (if (= k 0)
                (loop (+ round 1) text (settled! highlight (document:from-utf8 (string->utf8 text)) (reverse since) v))
                (let* ([at (random! (+ (string-length text) 1))]
                       [removed (min (random! 4) (- (string-length text) at))]
                       [piece (vector-ref pieces (random! (vector-length pieces)))])
                  (edit (- k 1)
                        (string-append (substring text 0 at) piece (substring text (+ at removed) (string-length text)))
                        (vector-append (slice v 0 at) (make-vector (string-length piece) #f)
                                       (slice v (+ at removed) (vector-length v)))
                        (cons (list at removed (string-length piece)) since))))))))))
