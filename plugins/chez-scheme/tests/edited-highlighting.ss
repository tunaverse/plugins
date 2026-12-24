#!tuna
(import (tuna) (test) (test-runner) (buffers) (document) (syntax-highlighting) (outline) (chez-scheme)
        (chez-scheme-test scheme-buffers))

(define scheme-buffer chez-scheme-test/scheme-buffers:scheme-buffer)
(define faces chez-scheme-test/scheme-buffers:faces)
(define brackets chez-scheme-test/scheme-buffers:brackets)

(define text
  (string-append
    "; head\n(import (rnrs))\n(define (f x)\n  \"Doc.\"\n  (let ([y (g x \"s\\n\")])\n    #;(skip me) (h '(a . b) #(1 2) `(,y ,@z))))\n"
    "(define-syntax m\n  (syntax-rules ()\n    [(_ a) (list a #\\x 1.5 #t)]))\n#| block (\n|#\n"
    "(define-record-type point (fields x))\n'(quoted list)\n(library (my lib) (export f) (import (chezscheme)))\n"
    "#!r6rs\n(define n #e1)\n(f (m 1) ; note (\n   [2 3])\n(define last 'end)\n"))

(define pieces '#("a" "(" ")" "[" "]" "\"" ";" " " "#" "#|" "|#" "\\" "'" "\n" "define" "#!chezscheme" "#;"))

;; Longer than the highlighter reads at a time around an edit, so edits
;; land in one part of it and leave the others as they were.
(define long-text
  (let loop ([i 0] [acc '()])
    (if (fx= i 30)
        (apply string-append
          "#!r6rs\n(library (long one)\n  (export f)\n  (import (rnrs))\n"
          (append (reverse acc) (list "  (module inner (g) (define (g) 1))\n  (define tail\n    (lambda (q)\n      q)))\n" text)))
        (loop (fx+ i 1)
              (cons (format "  (define (f~a x)\n    \"Doc ~a.\"\n    (let ([y '(a . ~a)])\n      (list x y #\\x \"s\\n\" `(,x ,@y))))\n  (define v~a\n    ~a)\n  ; between\n  #;(define skipped ~a)\n"
                            i i i i i i)
                    acc)))))

(define (outline-entries b)
  (let ([o (chez-scheme:outline-source b)] [found '()])
    (and o
         (begin
           (outline:walk o
             (lambda (e ancestors)
               (set! found (cons (list (length ancestors) (outline:entry-name e) (outline:entry-kind e)
                                       (outline:entry-start e) (outline:entry-end e) (outline:entry-point e))
                                 found))))
           (reverse found)))))

(define (settled? b)
  (eqv? (syntax-highlighting:data-version b) (buffers:version b)))

(define (random-edits name text count seed)
  (let ([b (scheme-buffer name text)])
    (define (random! n)
      (set! seed (fxmod (fx+ (fx* seed 1103) 12345) 65536))
      (fxmod seed n))
    (test-runner:wait-until (lambda () (settled? b)))
    (do ([i 0 (fx+ i 1)]) ((fx= i count))
      (let* ([n (document:length (buffers:document b))]
             [p (fx+ 1 (random! (fx- n 2)))])
        (if (and (fx< p (fx- n 3)) (fx= (random! 3) 0))
            (buffers:replace! b p (fx+ p 1 (random! 2)) "")
            (buffers:insert! b p (vector-ref pieces (random! (vector-length pieces)))))
        (let ([fresh (scheme-buffer "fresh.ss" (document:text (buffers:document b)))])
          (test-runner:wait-until
            (lambda () (and (settled? b) (settled? fresh) (equal? (faces fresh) (faces b)) (equal? (brackets fresh) (brackets b))
                            (equal? (outline-entries fresh) (outline-entries b))))
            (lambda () (list (document:text (buffers:document b)) (faces fresh) (faces b) (outline-entries fresh) (outline-entries b))))
          (buffers:kill! fresh))))))

(test "after each random edit, an edited buffer's faces, brackets and outline become those of a buffer holding its text afresh"
  (random-edits "edited.ss" text 60 11))

(test "after each random edit in a text read in parts, its faces, brackets and outline become those of a buffer holding its text afresh"
  (random-edits "long.ss" long-text 60 5))

;; A first line of #!tuna or #! starts a module's scope or is a whole-line
;; directive only at the start of the text, which the reading state at a
;; line start does not hold.
(define (inserted-at-start text inserted)
  (let ([b (scheme-buffer "start.ss" text)])
    (define (scoped? b) (not (eq? (chez-scheme:names b) (chez-scheme:repl-names))))
    (define (found b) (map (lambda (s) (and (chez-scheme:find-name b s) #t)) '(define-public module-definitions display buffers:make)))
    ;; Text added once the names are known is read with them, so once it
    ;; shows, the job has its final input.
    (test-runner:wait-until (lambda () (scoped? b)))
    (let ([end (- (document:length (buffers:document b)) 1)])
      (buffers:replace! b end end " 7"))
    (test-runner:wait-until (lambda () (eq? 'number (chez-scheme-test/scheme-buffers:face-of b "7"))))
    ;; The text sits inside the document's root node, one position on.
    (buffers:insert! b 1 inserted)
    (check-equal? inserted (substring (document:text (buffers:document b)) 0 (string-length inserted)))
    (let ([fresh (scheme-buffer "fresh.ss" (document:text (buffers:document b)))])
      (test-runner:wait-until
        (lambda () (and (settled? b) (settled? fresh)
                        (equal? (faces fresh) (faces b)) (equal? (found fresh) (found b))))
        (lambda () (list (document:text (buffers:document b)) (faces fresh) (faces b) (found fresh) (found b))))
      (buffers:kill! fresh)
      (buffers:kill! b))))

(test "a line inserted at the start of a #!tuna file leaves it without a module's scope, as in a fresh buffer"
  (for-each (lambda (inserted) (inserted-at-start "#!tuna\n(plugin x)\n(define-public (y) (module-definitions 1))\n(buffers:make)\n" inserted))
            '("\n" "; c\n")))

(test "a line inserted at the start of a #! file ends its whole-line directive, as in a fresh buffer"
  (for-each (lambda (inserted) (inserted-at-start "#! /usr/bin/env scheme-script\n(import (rnrs))\n(display 1)\n" inserted))
            '("\n" "; c\n")))
