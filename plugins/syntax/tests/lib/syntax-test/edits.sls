#!tuna
(plugin (syntax-test edits))
(import (test) (property) (tables) (buffers) (document) (modes) (syntax) (buffers-test edits))

(define (%listed l)
  (and l (list (syntax:lexeme-class l) (syntax:lexeme-start l) (syntax:lexeme-end l) (syntax:lexeme-depth l)
               (syntax:lexeme-open-ended? l) (syntax:lexeme-mismatched? l))))

(define (%size b) (document:length (buffers:document b)))

(define (%lexer b) (syntax:lexer (modes:major-mode b)))

(define (%matched b ls)
  (map (lambda (l)
         (list (%listed l)
               (and (memq (syntax:lexeme-class l) (list (syntax:class open) (syntax:class close))) (%listed (syntax:match b l)))))
       ls))

(define (%at b p) (%listed (syntax:lexeme-at b p)))

(define (%ending b p) (%listed (syntax:lexeme-ending-at b p)))

(define (%openings b p) (map %listed (syntax:openings b p)))

(define (%near b p) (%matched b (syntax:lexemes b (fxmax 0 (fx- p 6)) (fxmin (%size b) (fx+ p 6)))))

(define (%all read)
  (rec all
    (lambda (b p)
      (let ([ls (syntax:lexemes b 0 (%size b))])
        (check-equal? (map %listed (vector->list (read b (buffers:document b)))) (map %listed ls))
        (%matched b ls)))))

(define (%inserted read pieces)
  (rec inserted
    (lambda (b p)
      (and (tables:ref syntax:resumers (%lexer b) #f)
           (map (lambda (piece)
                  (let ([found (%listed (syntax:inserted-lexeme b p piece))]
                        [ls (read b (document:replace (buffers:document b) p p (document:from-datum piece)))])
                    (check-equal? (%listed (find (lambda (l) (and (<= (syntax:lexeme-start l) p) (< p (syntax:lexeme-end l))))
                                                 (vector->list ls)))
                                  found)
                    found))
                pieces)))))

(define (%questions read) (list %at %ending %openings %near (%all read)))

(define (%read-by-lexer b doc) ((%lexer b) doc))

(define questions (%questions %read-by-lexer))

;; read gives the lexemes of a whole text from a buffer and the text's
;; document, for a lexer that reads a text alone otherwise than a buffer's.
(define check-lexemes
  (case-lambda
    [(fragments pieces open) (check-lexemes fragments pieces open %read-by-lexer)]
    [(fragments pieces open read)
     (parameterize ([property-cases 2000])
       (buffers-test/edits:check-buffer-edits fragments pieces open (append (%questions read) (list (%inserted read pieces)))))]))
