#!tuna
(import (tuna) (test) (web) (tables) (design-tokens-test css) (geist))

(define rules (design-tokens-test/css:file-rules "geist/geist.css"))

(define font-faces
  (map (lambda (r)
         (let ([family (design-tokens-test/css:declaration r "font-family")] [src (design-tokens-test/css:declaration r "src")])
           (list (substring family 1 (- (string-length family) 1)) (design-tokens-test/css:declaration r "font-weight")
                 (let ([from (+ (design-tokens-test/css:search src "url(\"" 0) 5)]) (substring src from (design-tokens-test/css:search src "\"" from))))))
       (filter (lambda (r) (string=? "@font-face" (design-tokens-test/css:rule-selector r))) rules)))

(test "geist registers its stylesheet as the interface font"
  (check-equal? "geist/geist.css" (tables:ref web:stylesheets 'font-ui #f))
  (check (equal? '(geist) (tables:owner web:stylesheets 'font-ui))))

(test "its @font-face rules name the fonts in the plugin's folder, each there, with its licence beside it, and its theme sets only --tuna-font-ui"
  (check-equal? '(("Geist" "100 900" "Geist-Variable.woff2")) font-faces)
  (check-equal? '()
    (filter (lambda (file) (not (file-exists? (design-tokens-test/css:plugin-file (string-append "geist/" file)))))
            (append (map caddr font-faces) '("OFL.txt"))))
  (check-equal? '(("--tuna-font-ui" . "\"Geist\", var(--tuna-font-sans)"))
    (design-tokens-test/css:rule-declarations (find (lambda (r) (string=? "themes" (design-tokens-test/css:rule-layer r))) rules))))
