#!tuna
(plugin (syntax-highlighting-test late))
(import (jobs) (syntax-highlighting) (syntax-highlighting-test embedding) (syntax-highlighting-test marks) (tables))

(jobs:define-worker (%late input emit receive)
  (import (syntax-highlighting job) (syntax-highlighting-test highlight))
  (serve input emit receive make-marks-highlight))

(tables:set! syntax-highlighting:highlighters syntax-highlighting-test/embedding:late
  (syntax-highlighting:make-highlighter %late (list syntax-highlighting:faces syntax-highlighting-test/marks:parens)
    (lambda (buffer language data) (list "#"))))
