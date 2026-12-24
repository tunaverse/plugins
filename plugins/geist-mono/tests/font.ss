#!tuna
(import (tuna) (test) (web) (tables) (design-tokens-test css) (geist-mono))

(define rules (design-tokens-test/css:file-rules "geist-mono/geist-mono.css"))

(define font-faces
  (map (lambda (r)
         (let ([family (design-tokens-test/css:declaration r "font-family")] [src (design-tokens-test/css:declaration r "src")])
           (list (substring family 1 (- (string-length family) 1)) (design-tokens-test/css:declaration r "font-weight")
                 (let ([from (+ (design-tokens-test/css:search src "url(\"" 0) 5)]) (substring src from (design-tokens-test/css:search src "\"" from))))))
       (filter (lambda (r) (string=? "@font-face" (design-tokens-test/css:rule-selector r))) rules)))

(test "geist-mono registers its stylesheet as the code font"
  (check-equal? "geist-mono/geist-mono.css" (tables:ref web:stylesheets 'font-code #f))
  (check (equal? '(geist-mono) (tables:owner web:stylesheets 'font-code))))

(test "its @font-face rules name the fonts in the plugin's folder, each there, with its licence beside it, and its theme sets only --tuna-font-code"
  (check-equal? '(("Geist Mono" "100 900" "GeistMono-Variable.woff2")) font-faces)
  (check-equal? '()
    (filter (lambda (file) (not (file-exists? (design-tokens-test/css:plugin-file (string-append "geist-mono/" file)))))
            (append (map caddr font-faces) '("OFL.txt"))))
  (check-equal? '(("--tuna-font-code" . "\"Geist Mono\", var(--tuna-font-monospace-code)"))
    (design-tokens-test/css:rule-declarations (find (lambda (r) (string=? "themes" (design-tokens-test/css:rule-layer r))) rules))))
