#!tuna
(import (tuna) (test) (options) (buffers) (document) (modes) (syntax) (chez-scheme) (electric-pair) (sexp-test scene))

(define after sexp-test/scene:after)

(options:set! electric-pair:mode #t)

;; What the questions answered when they read from the form at point to
;; the end of the text, and the whole text for a quote.
(define (closer-after? b p)
  (exists (lambda (l) (and (eq? (syntax:lexeme-class l) (syntax:class close)) (>= (syntax:lexeme-start l) p)
                           (= (syntax:lexeme-depth l) 0)))
          (syntax:lexemes b p (document:length (buffers:document b)))))

(define (ends-in-open-string? doc)
  (let ([v (chez-scheme:lexer doc)])
    (and (> (vector-length v) 0)
         (let ([last (vector-ref v (- (vector-length v) 1))])
           (and (eq? (syntax:lexeme-class last) (syntax:class string)) (syntax:lexeme-open-ended? last))))))

(define (quote-pairs-through-the-end? b p)
  (let ([doc (buffers:document b)])
    (and (not (ends-in-open-string? doc))
         (ends-in-open-string? (document:replace doc p p (document:from-datum "\""))))))

(define (marked text i) (string-append (substring text 0 i) "|" (substring text i (string-length text))))

(define (typed text i paired?)
  (string-append (substring text 0 i) (if paired? "\"|\"" "\"|") (substring text i (string-length text))))

;; The forms around the one typed in are balanced and hold their strings'
;; quotes in pairs; the one typed in may leave a list open or close one it
;; did not open.
(define before-forms "(define (f x) \"s\" (g x))\n")
(define after-forms "(define (z) '(1 2) \"q\")\n(define (w) [z])\n")
(define typed-forms
  '("(define (h y)\n  (let ([s \"a(b\"]) ; c)\n    (k s [y])))\n"
    "(define (h y) (k y)))\n"
    "(define (h y) (k \"y\"\n"))

(test "with the text around the form at point balanced, a bracket pairs and a quote pairs as when the questions read to the end of the text"
  (for-each
    (lambda (form)
      (let* ([text (string-append before-forms form after-forms)]
             [b (buffers:make "forms.ss" text)])
        (modes:set-major-mode chez-scheme:mode b)
        (do ([i (string-length before-forms) (+ i 1)]) ((= i (+ (string-length before-forms) (string-length form))))
          (let* ([p (+ i 1)] [in (syntax:string-or-comment-at b p)])
            (unless in
              (check-equal? (list form i (not (closer-after? b p))) (list form i (electric-pair:pair-typed? b p #\())))
            (let ([l (syntax:inserted-lexeme b p "\"")])
              (when (or (and (not in) l (= (syntax:lexeme-start l) p) (eq? (syntax:lexeme-class l) (syntax:class string)))
                        (and in (eq? (syntax:lexeme-class in) (syntax:class string)) (< (syntax:lexeme-start in) p)
                             (< p (- (syntax:lexeme-end in) 1))))
                (check-equal? (list form i (typed text i (quote-pairs-through-the-end? b p)))
                              (list form i (after (marked text i) "\"")))))))
        (buffers:kill! b)))
    typed-forms))

(test "a closing bracket with no opening one in a later form leaves a typed opening bracket paired"
  (check-equal? "(f (|)x)\n(g))\n" (after "(f |x)\n(g))\n" "(")))

(test "a string left open in a later form leaves a typed quote paired"
  (check-equal? "(f \"|\"x)\n(g \"a)\n" (after "(f |x)\n(g \"a)\n" "\"")))

(test "a quote typed in a form that already ends in an open string goes in alone"
  (check-equal? "(f \"|x ; \"\n  \"abc)\n" (after "(f |x ; \"\n  \"abc)\n" "\"")))
