#!tuna
(import (tuna) (test) (test-runner) (modes) (buffers) (document) (tables) (syntax) (syntax-highlighting) (scribble))

(define (faces b)
  (map (lambda (s) (list (document:text (buffers:document b) (car s) (cadr s)) (cdr (assq 'face (caddr s)))))
       (buffers:spans (buffers:layer b syntax-highlighting:faces) 0 (document:length (buffers:document b)))))

(test "a Scribble buffer is coloured by its job: the #lang line, commands, Scheme and comments, and its text left plain"
  (let ([b (buffers:make (buffers:free-name "h.scrbl")
             "#lang scribble/manual\n@title[#:tag \"a\"]{Hi (there)}\n@;{c} See @racket['(#t 1.5 #\\a)].\n")])
    (modes:set-major-mode scribble:mode b)
    (test-runner:wait-until
      (lambda ()
        (equal? '(("#lang" keyword) ("scribble/manual" variable) ("@" function) ("title" function) ("#:tag" keyword)
                  ("\"a\"" string) ("@;{c}" comment) ("@" function) ("racket" function) ("'" punctuation.special)
                  ("#t" boolean) ("1.5" number) ("#\\a" character))
                (faces b))))))

(test "the brackets of commands, arguments, bodies and Scheme are marked with their depths for rainbow-delimiters"
  (let ([b (buffers:make (buffers:free-name "b.scrbl") "#lang scribble/base\n@f[(a)]{b {c}} )\n")])
    (tables:set! syntax:bracket-users 'test (lambda (buffer) (eq? buffer b)))
    (modes:set-major-mode scribble:mode b)
    (test-runner:wait-until
      (lambda ()
        (equal? '(("[" 1) ("(" 2) (")" 2) ("]" 1) ("{" 1) ("{" 2) ("}" 2) ("}" 1))
                (map (lambda (s) (list (document:text (buffers:document b) (car s) (cadr s)) (cdr (assq 'bracket (caddr s)))))
                     (buffers:spans (buffers:layer b syntax:brackets) 0 (document:length (buffers:document b)))))))
    (tables:remove! syntax:bracket-users 'test)))
