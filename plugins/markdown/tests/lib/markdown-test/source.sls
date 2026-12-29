#!tuna
(plugin (markdown-test source))
(import (buffers) (document) (modes) (test-runner) (syntax-highlighting) (markdown) (markdown highlight))

(define (markdown-buffer name text)
  (let ([b (buffers:make (buffers:free-name name) text)])
    (modes:set-major-mode markdown:mode b)
    b))

(define (settled b)
  (test-runner:wait-until (lambda () (eqv? (syntax-highlighting:data-version b) (buffers:version b))))
  b)

(define (spans b layer)
  (buffers:spans (buffers:layer b layer) 0 (document:length (buffers:document b))))

(define (faces b)
  (map (lambda (s) (list (document:text (buffers:document b) (car s) (cadr s)) (cdr (assq 'face (caddr s)))))
       (spans b syntax-highlighting:faces)))

(define roles
  '(markup markup-heading markup-list markup-quote markup-rule markup-table markup-reference markup-footnote markup-tag entity
    heading-1 heading-2 heading-3 heading-4 heading-5 heading-6 italic strong strikethrough raw raw-block link url
    title blockquote box underline constant language info key value comment tag attribute attribute-value math highlight
    code-block fixed-pitch
    callout callout-note callout-tip callout-important callout-warning callout-caution))

;; Each face role is its own name, so a run names the roles it holds.
(define (highlight text flags)
  ((make-highlight) (document:from-datum text) (list (map (lambda (r) (cons r r)) roles) #f flags #t (markdown:uri-types) #f #f #f) '()))

;; Where the job reads markdown-mode's patterns in text md4c read: the
;; definitions, reference links md4c gives no link, footnote labels and
;; markers in DATA; LAYERS' links are md4c's.
(define (pattern-ranges layers data)
  (append
    (map (lambda (d) (cons (vector-ref d 1) (vector-ref d 2))) (vector->list (vector-ref data 7)))
    (map (lambda (x) (cons (vector-ref x 1) (vector-ref x 2)))
         (filter (lambda (x)
                   (and (memq (vector-ref x 0) '(full collapsed))
                        (not (exists (lambda (l) (= (car l) (vector-ref x 1))) (vector->list (cadr layers))))))
                 (vector->list (vector-ref data 8))))
    (map (lambda (f) (cons (vector-ref f 1) (vector-ref f 2))) (vector->list (vector-ref data 9)))
    (map (lambda (m) (cons (vector-ref m 1) (vector-ref m 2))) (vector->list (vector-ref data 10)))))

(define (within-patterns? ranges s e)
  (exists (lambda (p) (and (<= (car p) s) (<= e (cdr p)))) ranges))
