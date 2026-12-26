#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (views) (layout) (modes) (hooks) (tables) (syntax-highlighting) (chez-scheme)
        (rich-text) (rich-text-test page))

(tables:define-table page-keymap)

(hooks:define-hook page-hook)

(modes:define-major-mode page-mode (lighter "Page") (keymap page-keymap) (hook page-hook))

(tables:set! syntax-highlighting:highlighters page-mode rich-text:highlighter)

(define (faces b)
  (let ([doc (buffers:document b)])
    (map (lambda (s) (cons (buffers:text-between doc (car s) (cadr s)) (cdr (assq 'face (caddr s)))))
         (buffers:spans (buffers:layer b syntax-highlighting:faces) 0 (document:length doc)))))

(define (coloured-texts b)
  (let ([doc (buffers:document b)])
    (map (lambda (s) (buffers:text-between doc (car s) (cadr s)))
         (buffers:spans (buffers:layer b syntax-highlighting:embedded) 0 (document:length doc)))))

(define (first-faces b)
  (test-runner:wait-until (lambda () (test-user:settle) (pair? (faces b))) (lambda () (faces b)))
  (faces b))

(define (check-faces expected b)
  (test-runner:wait-until (lambda () (test-user:settle) (equal? expected (faces b))) (lambda () (faces b))))

(define code "(define (double x) ; twice\n  (string-append \"a\" x))\n")

(define (show! name . blocks)
  (let ([b (apply rich-text-test/page:make name blocks)])
    (modes:set-major-mode page-mode b)
    (layout:switch-to-buffer b)
    (views:set-point! (layout:selected-view) 1)
    b))

(define coloured
  '(("define" . keyword) ("double" . function) ("; twice" . comment) ("string-append" . function.builtin) ("\"a\"" . string)))

(test "a code block has the colours a buffer of its language has, wherever in the text it stands; one with no language, or none known, has none"
  (let ([block (rich-text:code-block '((language . "scheme")) code)])
    (let ([b (buffers:make "code.ss" code)])
      (modes:set-major-mode chez-scheme:mode b)
      (check-faces coloured b))
    (check-faces coloured (show! "one" (rich-text:paragraph '() "Before (define x 1)\n") block))
    (check-faces (append coloured coloured)
      (show! "several" (rich-text:code-block '() code) (rich-text:quote '() (rich-text:list '() (rich-text:item '() block))) (rich-text:code-block '((language . "no-such")) code)
        (rich-text:code-block '((language . "Scheme")) code) (rich-text:code-block '((language . "scheme")))))))

(test "a block that grows keeps the colours it has while the rest is on its way"
  (let ([b (show! "growing" (rich-text:code-block '((language . "scheme")) "(define a 1)\n"))])
    (let ([first (first-faces b)])
      (do ([i 0 (+ i 1)]) ((= i 20))
        (let ([end (- (document:length (buffers:document b)) 2)])
          (buffers:insert! b end (format "(define b~a \"s\")\n" i))
          (test-user:settle)
          (check-equal? first (list-head (faces b) (length first)))))
      (test-runner:wait-until (lambda () (test-user:settle) (= 20 (length (filter (lambda (f) (equal? (car f) "\"s\"")) (faces b)))))))))

(test "of many blocks only those in sight are coloured, and others once they are"
  (let ([b (apply show! "many"
             (map (lambda (i) (rich-text:code-block '((language . "scheme")) (apply string-append (format "(define n~a 1)\n" i) (make-list 20 "\n")))) (iota 300)))])
    (define (seen) (map (lambda (t) (substring t 0 12)) (coloured-texts b)))
    (first-faces b)
    (check (< 0 (length (seen)) 60))
    (check-equal? "(define n0 1" (car (seen)))
    (let ([end (- (document:length (buffers:document b)) 3)])
      (views:set-point! (layout:selected-view) end)
      (views:place! (layout:selected-view) end (views:edge end))
      (test-runner:wait-until (lambda () (test-user:settle) (member "(define n299" (seen))) seen)
      (check (< (length (seen)) 60))
      (check (not (member "(define n0 1" (seen)))))))
