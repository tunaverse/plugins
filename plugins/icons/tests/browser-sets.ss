#!tuna
(import (tuna) (test) (test-browser) (test-runner) (cdp page) (haml) (tables) (web) (buffers) (document) (views) (layout) (icons)
        (icons-test glyphs) (icons-test more-glyphs) (icons-test pictures) (views-test settled) (views-test pixels))

;; Only a browser that takes light-dark() over images can show a light
;; picture, so the probe tells the test which picture to expect.
(call-with-output-file (string-append (getenv "HOME") "/.config/tuna/probe.css")
  (lambda (p)
    (put-string p "@supports (background-image: light-dark(url(\"a.svg\"), url(\"b.svg\"))) { .probe { outline-style: solid; } }\n"))
  'replace)

(tables:set! web:stylesheets 'probe "probe.css")

(define page (test-browser:open (page-options [width 800] [height 600] [color-scheme (color-scheme light)])))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (draw-icons node view)
  (let ([icons (map (lambda (i) (if (eq? (car i) 'interface) (icons:icon (cdr i) "s") (icons:file-icon (cdr i)))) (document:node-attribute node 'icons))])
    (haml (:div
            (:p.probe)
            (:p.light ([style "color-scheme: light; color: rgb(200, 0, 0); background: rgb(255, 255, 255)"]) icons)
            (:p.dark ([style "color-scheme: dark; color: rgb(0, 200, 0); background: rgb(0, 0, 0)"]) icons)
            (:p.selected ([style "color: HighlightText; background: Highlight"]) icons)))))

(buffers:define-kind icon-page (content nodes))

(buffers:define-kind icon-row (content atom) (draw draw-icons))

(define shown 0)

(define (show! . icons)
  (set! shown (+ shown 1))
  (views:set-buffer! (layout:selected-view) (buffers:make (format "icons ~a" shown) (icon-page '() (icon-row (list (cons 'icons icons))))))
  (views-test/settled:settle! page (views:id (layout:selected-view))))

(define (in-page js part icon)
  (evaluate (format "(() => { const icon = document.querySelector('p.~a [data-icon=\"~a\"]'); return ~a; })()" part icon js)))

(define (colour part icon x y)
  (views-test/pixels:take! page)
  (let ([box (vector->list (in-page "(() => { const b = icon.getBoundingClientRect(); return [b.left, b.top]; })()" part icon))])
    (let ([left (+ (car box) x)] [top (+ (cadr box) y)])
      (car (views-test/pixels:colours page left top (+ left 2) (+ top 2))))))

(define (until-loaded! file)
  (test-runner:wait-until
    (lambda () (evaluate (format "performance.getEntriesByType('resource').some((r) => r.name.endsWith('~a') && r.responseEnd > 0)" file)))))

(define red '(200 0 0))
(define green '(0 200 0))
(define white '(255 255 255))
(define black '(0 0 0))

(test "a monochrome set's icon is drawn in the text's colour, on light parts and dark, inside its shape alone"
  (show! '(interface . star))
  (until-loaded! "star.svg")
  (check-equal? (list white red black green)
                (list (colour "light" "star" 3 7) (colour "light" "star" 11 7) (colour "dark" "star" 3 7) (colour "dark" "star" 11 7))))

(test "the lower-ranked set draws a name both have"
  (define (picture-of set)
    (let ([url (web:file-url set "close.svg")])
      (string-append "url(\"" (web:url) (substring url 1 (string-length url)) "\")")))
  (define (picture) (in-page "getComputedStyle(icon, '::before').maskImage" "light" "close"))
  (show! '(interface . close))
  (check-equal? (picture-of icons-test/glyphs:glyphs) (picture))
  (tables:set! icons:ranks icons-test/more-glyphs:more-glyphs 40)
  (show! '(interface . close))
  (check-equal? (picture-of icons-test/more-glyphs:more-glyphs) (picture))
  (tables:remove! icons:ranks icons-test/more-glyphs:more-glyphs))

(test "under forced colours a monochrome icon is still the text's colour, as on a selected row"
  (show! '(interface . star))
  (views-test/pixels:emulate! page 'dark #t)
  (let ([text (lambda (part) (in-page "getComputedStyle(icon).color.match(/\\d+/g).map(Number)" part "star"))])
    (check-equal? (list (text "light") (text "selected"))
                  (map (lambda (part) (list->vector (colour part "star" 11 7))) '("light" "selected")))
    (check (not (equal? (text "light") (text "selected"))))
    (check (not (equal? (colour "selected" "star" 3 7) (colour "selected" "star" 11 7)))))
  (views-test/pixels:emulate! page 'light #f))

(test "a drawn icon takes its box and hides its fallback"
  (show! '(interface . star))
  (check-equal? '#(16 16 "0px")
                (in-page "[icon.getBoundingClientRect().width, icon.getBoundingClientRect().height, getComputedStyle(icon).fontSize]" "light" "star"))
  (check-equal? "s" (evaluate "document.querySelector('p.light').textContent")))

(define (light-dark-images?) (equal? "solid" (evaluate "getComputedStyle(document.querySelector('.probe')).outlineStyle")))

(test "a picture's own colours show, and its light picture shows on a light part only, where the browser takes light-dark() over images"
  (show! '(files . toml) '(files . console))
  (for-each until-loaded! '("toml.svg" "console.svg"))
  (let ([toml '(#x42 #x42 #x42)] [light-toml '(#xee #xee #xee)] [console '(#x38 #x8e #x3c)])
    (check-equal? (list (if (light-dark-images?) light-toml toml) toml console console)
                  (list (colour "light" "toml" 7 7) (colour "dark" "toml" 7 7) (colour "light" "console" 7 7) (colour "dark" "console" 7 7)))))
