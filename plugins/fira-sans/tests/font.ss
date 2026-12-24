#!tuna
(import (tuna) (test) (web) (tables) (design-tokens-test css) (fira-sans))

(define rules (design-tokens-test/css:file-rules "fira-sans/fira-sans.css"))

(define font-faces
  (map (lambda (r)
         (let ([family (design-tokens-test/css:declaration r "font-family")] [src (design-tokens-test/css:declaration r "src")])
           (list (substring family 1 (- (string-length family) 1)) (design-tokens-test/css:declaration r "font-weight")
                 (let ([from (+ (design-tokens-test/css:search src "url(\"" 0) 5)]) (substring src from (design-tokens-test/css:search src "\"" from))))))
       (filter (lambda (r) (string=? "@font-face" (design-tokens-test/css:rule-selector r))) rules)))

(test "fira-sans registers its stylesheet as the interface font"
  (check-equal? "fira-sans/fira-sans.css" (tables:ref web:stylesheets 'font-ui #f))
  (check (equal? '(fira-sans) (tables:owner web:stylesheets 'font-ui))))

(test "its @font-face rules name the fonts in the plugin's folder, each there, with its licence beside it, and its theme sets only --tuna-font-ui"
  (check-equal? '(("Fira Sans" "400" "FiraSans-Regular.woff2") ("Fira Sans" "600" "FiraSans-SemiBold.woff2") ("Fira Sans" "700" "FiraSans-Bold.woff2")) font-faces)
  (check-equal? '()
    (filter (lambda (file) (not (file-exists? (design-tokens-test/css:plugin-file (string-append "fira-sans/" file)))))
            (append (map caddr font-faces) '("OFL.txt"))))
  (check-equal? '(("--tuna-font-ui" . "\"Fira Sans\", var(--tuna-font-humanist)"))
    (design-tokens-test/css:rule-declarations (find (lambda (r) (string=? "themes" (design-tokens-test/css:rule-layer r))) rules))))
