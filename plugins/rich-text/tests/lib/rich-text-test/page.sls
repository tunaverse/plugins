#!tuna
(plugin (rich-text-test page))
(import (buffers) (rich-text))

(buffers:define-kind page (content nodes))

(define (make name . blocks) (buffers:make name (apply page '() blocks)))

(define (%cells attributes texts)
  (map (lambda (text) (rich-text:table-cell attributes (string-append text "\n"))) texts))

(define (grid header . rows)
  (apply rich-text:table `((columns . ,(length header)))
    (apply rich-text:table-row '() (%cells '((header . #t)) header))
    (map (lambda (row) (apply rich-text:table-row '() (%cells '() row))) rows)))
