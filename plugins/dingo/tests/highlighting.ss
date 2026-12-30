#!tuna
(import (tuna) (test) (test-runner) (modes) (buffers) (document) (tables) (syntax) (syntax-highlighting) (dingo))

(define (faces b)
  (map (lambda (s) (list (document:text (buffers:document b) (car s) (cadr s)) (cdr (assq 'face (caddr s)))))
       (buffers:spans (buffers:layer b syntax-highlighting:faces) 0 (document:length (buffers:document b)))))

(define (page text)
  (let ([b (buffers:make (buffers:free-name "p.dm") text)])
    (modes:set-major-mode dingo:mode b)
    b))

(define (faces-become b expected)
  (test-runner:wait-until (lambda () (equal? expected (faces b)))))

(test "a page is coloured by its job: the #! line, commands, Chez's Scheme with #: keywords, and plain text"
  (faces-become (page "#!dingo\n# @em[#:a 1 #\\a \"b\"]{c} @; d\n")
    '(("#!dingo" keyword.directive) ("@" function) ("em" function) ("#:a" keyword) ("1" number) ("#\\a" character)
      ("\"b\"" string) ("@; d" comment))))

(test "editing the first line changes how the page reads"
  (tables:set! dingo:languages "test-other" #\x25CA)
  (let ([b (page "#!dingo\na @b ◊c\n")])
    (faces-become b '(("#!dingo" keyword.directive) ("@" function) ("b" function)))
    (buffers:replace! b 8 8 " test-other")
    (faces-become b '(("#!dingo test-other" keyword.directive) ("◊" function) ("c" function)))))
