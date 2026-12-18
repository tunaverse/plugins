(import (tuna) (test) (test-browser) (test-runner) (cdp page) (haml) (tables) (web) (buffers) (document) (views) (layout) (icons)
        (icons-test glyphs) (icons-test more-glyphs) (icons-test pictures))

;; Only a browser that takes light-dark() over images can show a light
;; picture, so the probe tells the test which picture to expect.
(call-with-output-file (string-append (getenv "HOME") "/.config/tuna/probe.css")
  (lambda (p)
    (put-string p "@supports (background-image: light-dark(url(\"a.svg\"), url(\"b.svg\"))) { .probe { outline-style: solid; } }\n"))
  'replace)

(tables:set! web:stylesheets 'probe "probe.css")

(define page (test-browser:open (page-options [width 800] [height 600] [color-scheme (color-scheme light)])))

(define (draw-icons node view)
  (let ([icons (map (lambda (p) (icons:icon (car p) (cdr p))) (document:node-attribute node 'icons))])
    (haml (:div
            (:p.probe)
            (:p.light ([style "color-scheme: light"]) icons)
            (:p.dark ([style "color-scheme: dark"]) icons)))))

(buffers:define-kind icon-page (content nodes))

(buffers:define-kind icon-row (content atom) (draw draw-icons))

(define shown 0)

(define (show! . icons)
  (set! shown (+ shown 1))
  (views:set-buffer! (layout:selected-view) (buffers:make (format "icons ~a" shown) (icon-page '() (icon-row (list (cons 'icons icons))))))
  (test-browser:wait-for-applied page))

(define (snapshot) (test-browser:call (lambda () (page-snapshot page '("content" "font-family" "font-size" "background-image" "mask-image")))))

;; A pseudo-element's node in the snapshot is named for it, a child of
;; its element's.
(define (drawn part icon)
  (let* ([nodes (snapshot)]
         [indexes (iota (vector-length nodes))]
         [node (lambda (i) (vector-ref nodes i))]
         [in-part? (lambda (i)
                     (let up ([i i])
                       (and i (or (equal? part (assoc "class" (snapshot-node-attributes (node i))))
                                  (up (snapshot-node-parent (node i)))))))]
         [element (find (lambda (i) (and (equal? (cons "data-icon" icon) (assoc "data-icon" (snapshot-node-attributes (node i))))
                                         (in-part? i)))
                        indexes)])
    (and element
         (let ([before (find (lambda (i) (and (eqv? (snapshot-node-parent (node i)) element)
                                              (equal? "::before" (snapshot-node-name (node i)))))
                             indexes)])
           (list (snapshot-node-styles (node element)) (and before (snapshot-node-styles (node before))))))))

(define (style-of styles property) (cdr (assoc property styles)))

(define (until-styled thunk)
  (test-runner:wait-until (lambda () (guard (c [#t #f]) (thunk)))))

(test "two stylesheet sets loaded together each draw their own names, scoped to their set"
  (show! '(close . "c") '(star . "s") '(moon . "m"))
  (until-styled (lambda () (equal? "\"x\"" (style-of (cadr (drawn '("class" . "light") "close")) "content"))))
  (check-equal? '(("\"x\"" "monospace") ("\"*\"" "monospace") ("\"C\"" "serif"))
    (map (lambda (icon) (let ([before (cadr (drawn '("class" . "light") icon))]) (list (style-of before "content") (style-of before "font-family"))))
         '("close" "star" "moon"))))

(test "the lower rank draws a name both sets have"
  (tables:set! icons:ranks icons-test/more-glyphs:more-glyphs 40)
  (show! '(close . "c"))
  (check-equal? '("\"X\"" "serif")
    (let ([before (cadr (drawn '("class" . "light") "close"))]) (list (style-of before "content") (style-of before "font-family"))))
  (tables:remove! icons:ranks icons-test/more-glyphs:more-glyphs))

(test "a drawn icon hides its fallback, and a name no set draws shows the fallback alone"
  (show! '(star . "s") '(nowhere . "?"))
  (check-equal? "0px" (style-of (car (drawn '("class" . "light") "star")) "font-size"))
  (check-equal? #f (drawn '("class" . "light") "nowhere"))
  (check-equal? "s?" (test-browser:call (lambda () (element-text (car (page-query page "p.light")))))))

(define (light-dark-images?)
  (equal? "solid" (test-browser:call (lambda () (element-style (car (page-query page ".probe")) "outline-style")))))

(test "a picture's own colours show, and its light picture shows on a light part only, where the browser takes light-dark() over images"
  (show! '(toml . "") '(console . ""))
  (let ([light-toml (if (light-dark-images?) "toml_light.svg" "toml.svg")]
        [image (lambda (part icon) (let ([before (cadr (drawn (cons "class" part) icon))])
                                     (list (style-of before "background-image") (style-of before "mask-image"))))]
        [url (lambda (file) (let ([u (web:file-url icons-test/pictures:pictures file)])
                                (string-append "url(\"" (web:url) (substring u 1 (string-length u)) "\")")))])
    (check-equal? (list (list (url light-toml) "none") (list (url "toml.svg") "none")
                        (list (url "console.svg") "none") (list (url "console.svg") "none"))
                  (list (image "light" "toml") (image "dark" "toml") (image "light" "console") (image "dark" "console")))))
