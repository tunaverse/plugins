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

(test "n from a section's body, and the motions back and by sibling, wait"
  (check-equal? '(#f) (shown (+ (heading '(hunk . "@@ -1,3 +1,3 @@") '(file . "a.py") '(unstaged . #f)) 20) '("n")))
  (for-each (lambda (k) (check-equal? '(#f) (shown (heading '(unstaged . #f)) (list k)))) '("p" "M-n" "M-p")))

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
