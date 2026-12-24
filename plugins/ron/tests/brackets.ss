#!tuna
(import (tuna) (test) (test-runner) (tables) (buffers) (document) (modes) (languages) (syntax) (syntax-highlighting) (treesit)
        (ron))

;; The grammar is not distributed, so the test runs where a user names
;; it, as the highlighting tests do.
(define grammar-file (getenv "RON_GRAMMAR"))
(unless (and grammar-file (path-absolute? grammar-file) (file-regular? grammar-file))
  (test-runner:skip-file "set RON_GRAMMAR to the absolute path of a Stardust RON grammar to test its brackets"))

(languages:define-grammar ron (file grammar-file))
(languages:define-language "ron" (grammar ron))

(tables:set! syntax:bracket-users 'brackets-test (lambda (b) #t))

(define (ron-buffer text)
  (let ([b (buffers:make (buffers:free-name "brackets.ron") text)])
    (modes:set-major-mode ron:mode b)
    b))

(define (brackets b)
  (let ([doc (buffers:document b)])
    (map (lambda (s) (list (document:text doc (car s) (cadr s)) (cdr (assq 'bracket (caddr s)))))
         (buffers:spans (buffers:layer b syntax:brackets) 0 (document:length doc)))))

;; The mode's lexer reads the same brackets: the last character of each
;; bracket lexeme, valued as the layer values it.
(define (lexed b)
  (let ([doc (buffers:document b)])
    (fold-right
      (lambda (l acc)
        (if (memq (syntax:lexeme-class l) '(open close))
            (cons (list (document:text doc (- (syntax:lexeme-end l) 1) (syntax:lexeme-end l))
                        (cond
                          [(syntax:lexeme-mismatched? l) 'mismatched]
                          [(and (eq? (syntax:lexeme-class l) 'close) (= (syntax:lexeme-depth l) 0)) 'unmatched]
                          [else (syntax:lexeme-depth l)]))
                  acc)
            acc))
      '() (syntax:lexemes b 0 (document:length doc)))))

(define (brackets-become b expected) (test-runner:wait-for-value expected (lambda () (brackets b))))

(define (as-lexed b) (brackets-become b (lexed b)))

(test "a bracket of RON gets a span with its depth; one in a line value, a string or a comment gets none"
  (let ([b (ron-buffer "person {\n name Ada {x}\n tags [don't (x) '[' ; ]\n ]\n age 36}\n")])
    (brackets-become b '(("{" 1) ("}" 1) ("[" 1) ("]" 1) ("}" unmatched)))
    (check-equal? (lexed b) (brackets b))))

(test "after edits, the brackets are those the mode's lexer reads"
  (let ([b (ron-buffer "a {k [1 2]}\nb [{c 1}]\n")])
    (as-lexed b)
    (buffers:insert! b 1 "[")
    (as-lexed b)
    (buffers:insert! b (document:line-start (buffers:document b) 2) "; ")
    (as-lexed b)
    (buffers:replace! b 1 2 "")
    (as-lexed b)))
