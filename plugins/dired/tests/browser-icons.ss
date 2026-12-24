#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (options) (buffers) (views) (layout)
        (codicons) (material-icons) (python) (dired) (dired-test) (views-test settled) (views-test box))

(for-each (lambda (name) (dired-test:touch! (string-append "d/" name) "x\n")) '("a.py" "b.unknown" "package.json"))
(dired-test:folder! "d/src")
(dired-test:touch! "odd/first\nsecond\nthird" "x\n")

(define page (test-browser:open (page-options [width 900] [height 600])))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (dired:visit (dired-test:home-path "d")))

(layout:switch-to-buffer b)

(dired:open (dired-test:home-path "d"))

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(define (across part)
  (string-append "[...document.querySelectorAll('.dired-entry')].map((row) => { const name = row.querySelector('.dired-name');"
                 " const icon = row.querySelector('.dired-icon')?.getBoundingClientRect();"
                 " const range = document.createRange(); range.selectNodeContents(name.querySelector('.line'));"
                 " const text = range.getBoundingClientRect(); const box = row.getBoundingClientRect();"
                 " return " part "; })"))

(define (rows part) (vector->list (evaluate (across part))))

(define (same? items) (for-all (lambda (item) (equal? item (car items))) items))

(define (caret-x) (evaluate (format "caretOf(document.getElementById('view-~a')).getBoundingClientRect().left" (views:id v))))

(define (name-x name)
  (exists (lambda (row) (and (equal? name (vector-ref row 0)) (vector-ref row 1))) (rows "[name.textContent.trim(), text.left]")))

(define columns "['dired-mark', 'dired-mode', 'dired-size', 'dired-time', 'dired-name'].map((c) => row.querySelector('.' + c).getBoundingClientRect().left)")

(define (near? a b) (< (abs (- a b)) 1.5))

(settle!)

(test "every icon has the same place, before its name and inside its row, and every name starts at the same place"
  (check-equal? 6 (length (rows "1")))
  (check (same? (rows "[icon.left, icon.width, text.left]")))
  (check (for-all values (rows "icon.width > 0 && icon.right < text.left && icon.top >= box.top && icon.bottom <= box.bottom"))))

(test "the cursor stands at the start of a name's text, after its icon, and moves through the text"
  (dired-test:goto! "src")
  (settle!)
  (check (near? (name-x "src") (caret-x)))
  (test-browser:press! page "C-f")
  (settle!)
  (check (< (name-x "src") (caret-x) (+ 20 (name-x "src")))))

(test "rows are as high and the other columns stand where they do without icons"
  (let ([heights (rows "box.height")] [places (rows columns)])
    (check (same? heights))
    (options:set! dired:icons? #f)
    (settle!)
    (check-equal? (list heights places) (list (rows "box.height") (rows columns)))
    (check-equal? '(#t #t #t #t #t #t) (rows "icon === undefined"))
    (check (near? (name-x "src") (vector-ref (car (rows columns)) 4)))
    (options:unset! dired:icons?)
    (settle!)))

(test "a click on an icon opens its file, as one on the name does"
  (test-browser:click! page
    (car (test-browser:call (lambda () (page-query page ".dired-icon:has([data-icon=python])")))))
  (test-runner:wait-until (lambda () (equal? "a.py" (buffers:name (views:buffer (layout:selected-view))))))
  (check-equal? "a.py" (buffers:name (views:buffer (layout:selected-view)))))

(define (line-boxes)
  (evaluate
    (string-append
      "(() => { const row = [...document.querySelectorAll('.dired-entry')].find((r) => r.querySelectorAll('.dired-name .line').length > 1);"
      " const boxes = [...row.querySelectorAll('.dired-name .line')].map((l) => l.getBoundingClientRect());"
      " const icon = row.querySelector('.dired-icon [data-icon]')?.getBoundingClientRect(); const first = boxes[0];"
      " return [boxes.length, boxes.every((b, i) => i === 0 || (b.left === first.left && b.top >= boxes[i - 1].bottom - 1)),"
      " row.getBoundingClientRect().height, icon === undefined || (icon.right < first.left"
      " && Math.abs((icon.top + icon.bottom) - (first.top + first.bottom)) < 2)]; })()")))

(test "a name that holds line breaks stacks its lines, as high with icons as without, and its icon stands beside the first"
  (dired:open (dired-test:home-path "odd"))
  (settle!)
  (let ([with-icons (line-boxes)])
    (options:set! dired:icons? #f)
    (settle!)
    (let ([without (line-boxes)])
      (options:unset! dired:icons?)
      (check-equal? '(3 #t #t) (list (vector-ref without 0) (vector-ref without 1) (vector-ref without 3)))
      (check-equal? without with-icons))))
