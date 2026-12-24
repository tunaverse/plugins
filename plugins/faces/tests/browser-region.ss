#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (design-tokens) (faces) (views) (layout) (layout-split) (editing)
        (echo-area) (status-line) (minibuffer) (faces-test))

(define page (test-browser:open (page-options [width 1400] [height 1000] [color-scheme (color-scheme light)])))

(define transparent "rgba(0, 0, 0, 0)")

(define (style-of shot text face property) (faces-test:style shot (faces-test:faced shot text face) property))

;; What the highlight that colours the region gives the text drawn in
;; FACE that reads TEXT, as its background and its colour, or #f where
;; the highlight holds none of that text.
(define (region-over text face)
  (let* ([answer (test-browser:call
                   (lambda ()
                     (cdp-call (page-session page) "Runtime.evaluate"
                       (list (cons "expression"
                                   (format (string-append
                                             "(() => { const el = [...document.querySelectorAll('[data-face=\"~a\"]')].find((e) => e.textContent === ~s);"
                                             " const name = ['views-region', 'views-region-above'].find((n) => [...(CSS.highlights.get(n) ?? [])].some((r) => r.intersectsNode(el.firstChild)));"
                                             " if (name === undefined) return null;"
                                             " const c = getComputedStyle(el, `::highlight(${name})`); return [c.backgroundColor, c.color]; })()")
                                           face text))
                             (cons "returnByValue" #t)))))]
         [value (assoc "value" (cdr (assoc "result" answer)))])
    (and value (vector? (cdr value)) (vector->list (cdr value)))))

(define (region-background text face) (car (region-over text face)))

(define (region-color text face) (cadr (region-over text face)))

(faces-test:show-fixture!)

(faces-test:set-case! page #f "")

(define keyword-color (style-of (faces-test:snapshot page) "if" faces:keyword "color"))

(faces-test:region! "ab" 0 "rka")

(test-browser:wait-for-applied page)

(test "the region draws its background over a face's and keeps the face's colour, weight and slant"
  (let ([region (region-background "rkw" faces:keyword)])
    (check-equal? (list keyword-color region)
                  (list (region-color "rkw" faces:keyword) (region-background "r+" faces:diff.plus)))
    (faces-test:set-case! page #f
      ":root { --faces-keyword-font-weight: bold; --faces-keyword-font-style: italic; --faces-keyword-background: rgb(4, 5, 6); }")
    (let ([shot (faces-test:snapshot page)])
      (check-equal? (list "700" "italic" region)
                    (append (map (lambda (p) (style-of shot "rkw" faces:keyword p)) '("font-weight" "font-style"))
                            (list (region-background "rkw" faces:keyword)))))
    (faces-test:set-case! page #f "")))

(test "a match drawn above the region keeps its background on it; a keyword above shows the region's"
  (let* ([shot (faces-test:snapshot page)] [region (region-background "rkw" faces:keyword)]
         [match (style-of shot "rm" faces:match "background-color")])
    (check (not (member match (list transparent region))))
    (check-equal? #f (region-over "rm" faces:match))
    (check-equal? (list transparent region)
                  (list (style-of shot "rka" faces:keyword "background-color") (region-background "rka" faces:keyword)))
    (faces-test:region! "mmrr" 2 "mmrr")
    (test-browser:wait-for-applied page)
    ;; Where the region crosses a match above it, the match keeps its
    ;; background and the region colours none of it.
    (let* ([shot (faces-test:snapshot page)] [inside (faces-test:faced shot "mmrr" faces:match)])
      (check-equal? (list match #f)
                    (list (faces-test:style shot inside "background-color") (region-over "mmrr" faces:match))))
    (faces-test:no-region!)))

(test "under Modus the region gives a keyword its own colour"
  (faces-test:set-case! page #t "")
  (faces-test:region! "ab" 0 "rka")
  (test-browser:wait-for-applied page)
  (check-equal? "rgb(0, 0, 0)" (region-color "rkw" faces:keyword)))
