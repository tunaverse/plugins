#!tuna
(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (document) (modes) (editing) (ui) (ui-test status)
        (views-test settled) (views-test previews) (views-test stops))

(define hunk ui-test/status:hunk)
(define file ui-test/status:file)

(define b
  (buffers:make "*status*"
    (ui-test/status:status-datum
      (ui:section '((type . untracked) (hidden . #t)) "Untracked files (1)" (ui:section '((type . file) (value . "new.txt")) "new.txt"))
      (ui:section '((type . unstaged)) "Unstaged changes (2)"
        (file "a.py" (hunk "@@ -1,3 +1,3 @@" " one" "-two" "+TWO" " three") (hunk "@@ -9,2 +9,2 @@" "-nine" "+NINE"))
        (file "b.txt" (hunk "@@ -1 +1 @@" "-beta" "+BETA")))
      (ui:section '((type . staged)) "Staged changes (1)" (file "b.txt" (hunk "@@ -1 +1 @@" "-alpha" "+ALPHA"))))))

(modes:set-major-mode ui:section-mode b)

(define page (test-browser:open (page-options [width 900] [height 600]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (show! p)
  (views:set-mark! v #f)
  (views:set-point! v p)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id v)))

(define (heading . identity) (ui:section-heading-start (ui:find-section b identity)))

(define (check! p keys) (views-test/previews:check-cursors! page v (lambda () (show! p)) keys))

(test "n goes from heading to heading at once, into a shown section and past a hidden one, where Tuna puts the cursor"
  (check! (heading '(untracked . #f)) '("n" "n" "n" "n" "n" "n" "n" "n" "n"))
  (check! (+ (heading '(unstaged . #f)) 4) '("n" "<end>" "n" "<down>" "<up>" "n")))

(define (shown p keys)
  (show! p)
  (views-test/previews:delay! page 800)
  (let ([seen (cdr (views-test/previews:cursors-shown page v keys))])
    (views-test/previews:wait-for-inputs! page v)
    (views-test/previews:delay! page 0)
    (map vector? seen)))

(define first-hunk (heading '(hunk . "@@ -1,3 +1,3 @@") '(file . "a.py") '(unstaged . #f)))

(test "p goes at once to the start of the section point is in, and from there from heading to heading, out of sections and past a hidden one"
  (check! (heading '(hunk . "@@ -1 +1 @@") '(file . "b.txt") '(staged . #f)) '("p" "p" "p" "p" "p" "p" "p" "p" "p"))
  (check! (+ first-hunk 4) '("p" "p" "n" "<right>" "p" "p"))
  (check! (+ first-hunk 20) '("p" "p" "<down>" "<down>" "<down>" "<end>" "p")))

(test "p from the text of a section after the sections in it goes to that section's own heading"
  (let ([mixed (buffers:make "*mixed*"
                 (ui-test/status:status-datum
                   (ui:section '((type . outer)) "Outer" (ui:section '((type . inner)) "Inner" "in it\n") "after it\nand more\n")
                   (ui:section '((type . last)) "Last")))])
    (modes:set-major-mode ui:section-mode mixed)
    (layout:switch-to-buffer mixed)
    (check! (- (ui:section-heading-start (ui:find-section mixed '((last . #f)))) 6) '("p" "n" "p"))
    (layout:switch-to-buffer b)))

(test "n from a section's body, and the motions by sibling, wait"
  (check-equal? '(#f) (shown (+ first-hunk 20) '("n")))
  (for-each (lambda (k) (check-equal? '(#f) (shown (heading '(unstaged . #f)) (list k)))) '("M-n" "M-p")))

(test "p from far down a section, whose heading is not drawn, waits, and goes to it"
  (let ([long (buffers:make "*long*"
                (ui-test/status:status-datum
                  (ui:section '((type . long)) "Long" (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 2000)))
                    (ui:section '((type . inner)) "Inner") (apply string-append (map (lambda (i) (format "after ~a\n" i)) (iota 20))))))])
    (modes:set-major-mode ui:section-mode long)
    (layout:switch-to-buffer long)
    (let ([end (ui:section-heading-start (ui:find-section long '((inner . #f) (long . #f))))])
      (check-equal? '(#f) (shown (- end 8) '("p")))
      (check-equal? (ui:section-heading-start (ui:find-section long '((long . #f)))) (views:point v))
      (check-equal? '(#f) (shown end '("p")))
      (check-equal? '(#f) (shown (- (document:length (buffers:document long)) 6) '("p"))))
    (layout:switch-to-buffer b)))

(test "the page puts a cursor where Tuna does at every place in the lines of sections, and has no line to put one in in a list, whose rows are nodes"
  (show! (heading '(unstaged . #f)))
  (views-test/stops:check-stops! page)
  (let ([rows (buffers:make "*rows*" (ui:list '()))])
    (ui:set-rows! rows (document:token (buffers:document rows) 0) 30 (lambda (i) (ui:label (format "row ~a" i))) (lambda (i) #f))
    (layout:switch-to-buffer rows)
    (test-browser:wait-for-applied page)
    (views-test/settled:settle! page (views:id v))
    (check-equal? '(0 ()) (views-test/stops:compared page))))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
