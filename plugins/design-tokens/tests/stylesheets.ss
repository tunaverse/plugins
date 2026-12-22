(import (test-runner) (tuna) (test) (design-tokens-test css) (design-tokens-test token-file))

(define stylesheets (design-tokens-test/css:stylesheets))

(test "every Tuna stylesheet declares the three layers first, so their order holds whichever file loads first"
  (check-equal? '()
    (filter (lambda (file) (not (equal? "@layer defaults, themes, preferences" (car (design-tokens-test/css:statements (design-tokens-test/css:file-text file))))))
            stylesheets)))

(test "no stylesheet uses !important, which would reverse the layers' order"
  (check-equal? '()
    (filter (lambda (file)
              (exists (lambda (r) (exists (lambda (d) (design-tokens-test/css:search (cdr d) "!important" 0)) (design-tokens-test/css:rule-declarations r)))
                      (design-tokens-test/css:file-rules file)))
            stylesheets)))

(test "the check for combinators nested in :has() finds each form, and passes those WebKit is quick with"
  (define (found? selector) (pair? (design-tokens-test/css:nested-combinators (string-append selector " { color: red; }"))))
  (check-equal? '(#t #t #t #t #t)
    (map found? '(".a:has(.b:not(.c *))" ".a:has(:is(.b > .c):hover)" ".a:not(:has(.d, .b:not(.x, [data-c~=\"d\"] *)))"
                  ".a:has(:where(.b ~ .c))" ".a:has(.b:not(:is(.c\n .d)))")))
  (check-equal? '(#f #f #f #f #f #f)
    (map found? '(".a:has(> .b .c)" ".a:has(:is([data-b~=\"c d\"], .e):hover)" ".a:has(.b:not(.c, .d))" ".a:has(.b:not(.c, :is(.d, .e)))"
                  ".a:not(.b *):has(.c)"
                  "/* .a:has(.b:not(.c *)) */ .d"))))

;; WebKit takes up to a millisecond over each change of an element while
;; the page has such a rule, whatever the element: a screen that changes
;; thousands froze Safari for seconds, where Chromium took milliseconds.
;; A combinator outside them, as in :has(.a > .b), costs nothing.
(test "no :has() holds a :not(), :is() or :where() with a combinator in it"
  (check-equal? '()
    (apply append
      (map (lambda (file) (map (lambda (has) (list file has)) (design-tokens-test/css:nested-combinators (design-tokens-test/css:file-text file))))
           stylesheets))))

;; A plugin's draw writes a computed value as its own custom property in
;; a style attribute, so its Scheme names the property.
(define (set-by-scheme? file name)
  (let* ([plugin (substring file 0 (design-tokens-test/css:search file "/" 0))]
         [source (string-append (test-runner:plugins-folder) "/" plugin "/src/" plugin ".sls")])
    (and (design-tokens-test/css:prefix? (string-append "--" plugin "-") name)
         (file-exists? source)
         (design-tokens-test/css:search (call-with-input-file source get-string-all) name 0)
         #t)))

;; Modus leaves these options undeclared until the user sets one, so the
;; faces that read them take the weight and slant of the text around them.
(define modus-options '("--modus-bold-constructs" "--modus-italic-constructs"))

;; A design token must be declared; any other custom property is a
;; component token or a plugin's own, which nobody need declare, so it
;; must carry a fallback unless its own file declares it or its plugin's
;; Scheme sets it.
(test "a design token a stylesheet reads is declared, and any other custom property it reads has a fallback or is its own"
  (check-equal? '()
    (apply append
      (map (lambda (file)
             (let* ([rules (design-tokens-test/css:file-rules file)]
                    [own (apply append (map (lambda (r) (map car (design-tokens-test/css:rule-declarations r))) rules))])
               (map (lambda (r) (list file (car r)))
                    (filter (lambda (r) (not (if (design-tokens-test/css:prefix? "--tuna-" (car r))
                                                 (design-tokens-test/token-file:declared? (car r))
                                                 (or (cdr r) (member (car r) own) (set-by-scheme? file (car r))
                                                     (and (string=? file "modus/modus.css") (member (car r) modus-options))))))
                            (apply append (map (lambda (r) (apply append (map (lambda (d) (design-tokens-test/css:references (cdr d))) (design-tokens-test/css:rule-declarations r))))
                                               rules))))))
           stylesheets))))

;; A component token is read and never declared, so its name alone tells a
;; theme which plugin draws it. A property another stylesheet declares is
;; that stylesheet's to name.
(test "every custom property a stylesheet reads with a fallback starts with a plugin's name, unless a stylesheet declares it"
  (let ([declared (apply append
                    (map (lambda (file)
                           (apply append (map (lambda (r) (map car (design-tokens-test/css:rule-declarations r))) (design-tokens-test/css:file-rules file))))
                         stylesheets))]
        [plugins (directory-list (test-runner:plugins-folder))])
    (check-equal? '()
      (apply append
        (map (lambda (file)
               (map (lambda (name) (list file name))
                    (filter (lambda (name)
                              (not (or (design-tokens-test/css:prefix? "--tuna-" name)
                                       (member name declared)
                                       (exists (lambda (p) (design-tokens-test/css:prefix? (string-append "--" p "-") name)) plugins))))
                            (map car (filter cdr (apply append (map (lambda (r) (apply append (map (lambda (d) (design-tokens-test/css:references (cdr d))) (design-tokens-test/css:rule-declarations r))))
                                                                    (design-tokens-test/css:file-rules file))))))))
             stylesheets)))))

;; Without the token file a declaration that reads a token with no
;; fallback is invalid as a whole, so a fallback beside it never shows. A
;; custom property's declaration draws nothing itself.
(define (bare-tokens file selector) (bare-tokens-in (design-tokens-test/css:file-rules file) "defaults" selector))

(define (bare-tokens-in rules layer selector)
  (let ([r (find (lambda (r) (and (string=? layer (design-tokens-test/css:rule-layer r))
                                  (member selector (map design-tokens-test/css:trim (design-tokens-test/css:split (design-tokens-test/css:rule-selector r) #\,)))))
                 rules)])
    (map car (filter (lambda (ref) (not (cdr ref)))
                     (apply append (map (lambda (d) (design-tokens-test/css:references (cdr d)))
                                        (filter (lambda (d) (not (design-tokens-test/css:prefix? "--" (car d)))) (design-tokens-test/css:rule-declarations r))))))))

(test "without the token file the region and the selected view's edge still show"
  (check-equal? '(() () () () ())
    (map (lambda (r) (apply bare-tokens r))
         '(("views/views.css" "::highlight(views-region)")
           ("views/views.css" ".view .line.region-line") ("views/views.css" ".view.nowrap .line.region-line")
           ("layout/layout.css" ".layout-view:not(.locked)") ("layout/layout.css" ".layout-view.selected:not(.locked) > .view:last-child::after")))))

;; A view's element paints the carets in its own shadow tree, by rules its
;; script gives that tree, in no layer.
(define (caret-rules)
  (let* ([script (design-tokens-test/css:file-text "views/scroller.js")] [open "sheet.replaceSync(`"]
         [from (+ (design-tokens-test/css:search script open 0) (string-length open))])
    (design-tokens-test/css:rules (substring script from (design-tokens-test/css:search script "`)" from)))))

(test "without the token file the primary cursor's caret still shows; only other cursors' carets need the tokens"
  (check-equal? '(("--tuna-text-muted") ())
    (map (lambda (selector) (bare-tokens-in (caret-rules) "" selector)) '("#carets > i" "#carets > i[part~=\"primary\"]"))))

(test "so do the focus outline and a list's selected row, which ui draws; the row loses nothing"
  (check-equal? '(() ())
    (map (lambda (r) (apply bare-tokens r))
         '(("ui/ui.css" ":where(:focus-visible)") ("ui/ui.css" ".ui-list-row[aria-current=\"true\"]")))))
