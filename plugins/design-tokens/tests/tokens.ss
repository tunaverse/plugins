#!tuna
(import (tuna) (test) (design-tokens-test css) (design-tokens-test colours) (design-tokens-test token-file))

(define token design-tokens-test/token-file:token)

(test "the token file declares 567 custom properties: 499 primitives, 194 of them colours, and 68 semantic tokens"
  (check-equal? '(567 499 194 68)
    (list (length design-tokens-test/token-file:tokens) (length design-tokens-test/token-file:primitives) (length design-tokens-test/token-file:colour-primitives) (length design-tokens-test/token-file:semantic-names)))
  (check (for-all design-tokens-test/token-file:declared? (map (lambda (n) (string-append "--tuna-" n)) design-tokens-test/token-file:semantic-names))))

(test "each semantic token reads primitives only, though an overlay mixes one with transparent, a fluid size or a base reads none, and a scaled size reads its base"
  (check-equal? '()
    (filter (lambda (n) (not (for-all (lambda (r) (or (assoc (car r) design-tokens-test/token-file:primitives) (string=? (car r) (string-append "--tuna-" n "-base"))))
                                      (design-tokens-test/css:references (token n)))))
            design-tokens-test/token-file:semantic-names)))

(test "semantic tokens have the documented defaults"
  (check-equal? '("light-dark(oklch(100% 0 0), oklch(20.5% 0.004 260))" "light-dark(oklch(95.5% 0.003 260), oklch(16.5% 0.004 260))" "var(--tuna-blue-5)"
                  "light-dark(oklch(25% 0.006 260), oklch(88% 0.004 260))" "var(--tuna-blue-10)"
                  "light-dark(oklch(54% 0.006 260), oklch(62% 0.006 260))" "var(--tuna-shadow-3)" "var(--tuna-ease-out-5)" "var(--tuna-duration-3)"
                  "calc(10 / 7)" "1.6" "var(--tuna-space-4)" "var(--tuna-space-3)")
    (map token '("surface" "chrome" "region" "cursor" "focus" "text-faint" "shadow-raised" "ease" "duration"
                 "line-height-code" "line-height-prose" "panel-inset" "row-padding"))))

(test "hover and pressed are overlays, which work over any background"
  (check-equal? '("color-mix(in oklch, var(--tuna-gray-12) 8%, transparent)" "color-mix(in oklch, var(--tuna-gray-12) 14%, transparent)")
    (map token '("hover" "pressed"))))

(test "bars and controls are fixed sizes, whatever the window"
  (check-equal? '("1.5rem" "1.625rem")
    (map token '("bar-size" "control-size"))))

(test "text around buffers and buffer text fall back to system stacks, since the plugin serves no font"
  (check-equal? '("var(--tuna-font-sans)" "var(--tuna-font-monospace-code)")
    (map token '("font-ui" "font-code")))
  (check-equal? '() (filter (lambda (r) (string=? "@font-face" (design-tokens-test/css:rule-selector r))) (design-tokens-test/css:rules design-tokens-test/token-file:text))))

(test "each colour step is one light-dark() pair, and translucency is mixed where used"
  (check-equal? '("light-dark(oklch(55% 0.18 255), oklch(55% 0.18 255))" "light-dark(oklch(99% 0.002 260), oklch(17% 0.004 260))" "oklch(100% 0 0)")
    (map token '("blue-9" "gray-1" "white")))
  (check-equal? "0 1px 2px -1px color-mix(in oklch, var(--tuna-shadow-color) 50%, transparent),\n      0 4px 8px -3px color-mix(in oklch, var(--tuna-shadow-color) 70%, transparent)"
    (token "shadow-2")))

(test "fluid sizes and conditional radii follow the view, not the window"
  (check-equal? '("calc(clamp(1.5rem, 6cqi, 2.5rem) * var(--tuna-text-scale))" "clamp(0px, calc(100cqi - 100%) * 1e5, var(--tuna-radius-6))")
    (map token '("font-size-fluid-3" "radius-conditional-6"))))

(test "every colour is inside sRGB, so no browser clips it and changes its contrast"
  (check-equal? '()
    (filter (lambda (d)
              (exists (lambda (v) (not (for-all (lambda (x) (<= -1e-6 x (+ 1 1e-6))) (apply design-tokens-test/colours:oklch->linear v))))
                      (design-tokens-test/colours:oklch-values (cdr d))))
            design-tokens-test/token-file:colour-primitives)))

(test "every text and background pair the tokens are meant for meets its contrast in light and dark"
  (check-equal? 135 (length design-tokens-test/token-file:pairs))
  (check-equal? '()
    (fold-right
      (lambda (p acc)
        (fold-right
          (lambda (mode acc)
            (let ([r (design-tokens-test/token-file:token-contrast (car p) (cadr p) mode)])
              (if (< r (caddr p)) (cons (list (car p) (cadr p) mode r) acc) acc)))
          acc '(light dark)))
      '() design-tokens-test/token-file:pairs)))

(test "the chrome stands off the islands on it by at least 1.05:1, and the islands' border draws the edge"
  (check (for-all (lambda (mode) (>= (design-tokens-test/token-file:token-contrast "chrome" "surface" mode) 1.05)) '(light dark))))

(test "21 animations, each naming a keyframe rule of the same name shipped beside it"
  (let ([animations (filter (lambda (d) (design-tokens-test/css:prefix? "--tuna-animation-" (car d))) design-tokens-test/token-file:tokens)]
        [keyframes (design-tokens-test/css:keyframe-names design-tokens-test/token-file:text)])
    (check-equal? '(21 21) (list (length keyframes) (length animations)))
    (check-equal? '()
      (filter (lambda (d)
                (let ([name (substring (cdr d) 0 (design-tokens-test/css:search (cdr d) " " 0))])
                  (not (and (member name keyframes) (string=? name (string-append "tuna-" (substring (car d) 17 (string-length (car d)))))))))
              animations))))

(test "under prefers-reduced-motion, in preferences, every duration is 0s and every animation none"
  (check (pair? design-tokens-test/token-file:reduced))
  (check-equal? '()
    (filter (lambda (d)
              (let ([r (assoc (car d) design-tokens-test/token-file:reduced)])
                (cond
                  [(design-tokens-test/css:prefix? "--tuna-duration" (car d)) (not (and r (string=? (cdr r) "0s")))]
                  [(design-tokens-test/css:prefix? "--tuna-animation-" (car d)) (not (and r (string=? (cdr r) "none")))]
                  [else #f])))
            design-tokens-test/token-file:tokens)))

(test "light and dark come from each device's setting"
  (check (exists (lambda (r) (equal? "light dark" (design-tokens-test/css:declaration r "color-scheme"))) (design-tokens-test/css:rules design-tokens-test/token-file:text))))

(define type-scale-names
  (append (map (lambda (n) (format "font-size-~a" (+ n 1))) (iota 10))
          (map (lambda (n) (format "font-size-fluid-~a" (+ n 1))) (iota 4))
          '("font-size-ui" "font-size-ui-small" "font-size-ui-tiny" "font-size-code" "font-size-prose" "icon-size")))

(test "the font-size tokens and the icon size are declared on :root and again on any element marked data-text-scale, each step and each semantic size's base times --tuna-text-scale, 1 by default"
  (let ([r (find (lambda (r) (and (string=? "defaults" (design-tokens-test/css:rule-layer r))
                                  (design-tokens-test/css:declaration r "--tuna-font-size-3")))
                 (design-tokens-test/css:rules design-tokens-test/token-file:text))])
    (check-equal? ":root, [data-text-scale]" (design-tokens-test/css:rule-selector r))
    (check-equal? (map (lambda (n) (string-append "--tuna-" n)) type-scale-names)
                  (map car (design-tokens-test/css:rule-declarations r)))
    (check-equal? '("calc(0.75rem * var(--tuna-text-scale))" "calc(clamp(1.5rem, 6cqi, 2.5rem) * var(--tuna-text-scale))"
                    "calc(var(--tuna-font-size-ui-base) * var(--tuna-text-scale))" "calc(var(--tuna-font-size-code-base) * var(--tuna-text-scale))"
                    "calc(1rem * var(--tuna-text-scale))")
                  (map token '("font-size-1" "font-size-fluid-3" "font-size-ui" "font-size-code" "icon-size")))
    (check-equal? '("0.8125rem" "0.75rem" "0.6875rem" "0.875rem" "0.875rem")
                  (map token '("font-size-ui-base" "font-size-ui-small-base" "font-size-ui-tiny-base" "font-size-code-base" "font-size-prose-base")))
    (check-equal? "1" (token "text-scale"))))
