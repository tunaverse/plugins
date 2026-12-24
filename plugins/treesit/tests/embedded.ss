#!tuna
(import (tuna) (test) (test-runner) (buffers) (document) (modes) (languages) (syntax-highlighting) (treesit) (python) (treesit highlight)
        (treesit-test grammar) (treesit-test session) (syntax-highlighting-test marks) (syntax-highlighting-test embedding))

(define python python:python)
(treesit-test/grammar:build-python! (languages:grammar-commit python) (treesit:grammar-file python))

(define faces syntax-highlighting-test/marks:faces)

(define code "def f(x):\n    return 'a' + x  # note\n")

(test "a range in Python is coloured as a Python buffer of its text is"
  (let ([own (buffers:make "own.py" code)])
    (modes:set-major-mode python:mode own)
    (test-runner:wait-until (lambda () (pair? (faces own))))
    (test-runner:wait-for-batch)
    (let ([b (syntax-highlighting-test/embedding:hosted "hosted-python" (string-append "<<py\n" code ">>"))])
      (test-runner:wait-for-value (append '(("<<py\n" string)) (faces own) '((">>" string))) (lambda () (faces b))))))

(test "the highlights of one job load a grammar and compile its query once for all their documents"
  (let* ([compiled (make-compiled-queries)]
         [input (list (treesit:grammar-file python) "python"
                      (map (lambda (file) (cons file #f)) (treesit-test/session:shipped)) '() '() #f)]
         [run (lambda (text)
                (let ([highlight (make-highlight compiled)] [doc (document:from-utf8 (string->utf8 text))])
                  (let loop ()
                    (call-with-values (lambda () (highlight doc input '()))
                      (case-lambda
                        [(layers data) (void)]
                        [(layers data more) (when more (loop))])))))])
    (run "x = 1\n")
    (let ([first (vector-ref (hashtable-values compiled) 0)])
      (run "def f():\n    pass\n")
      (check-equal? 1 (hashtable-size compiled))
      (check (eq? first (vector-ref (hashtable-values compiled) 0))))))
