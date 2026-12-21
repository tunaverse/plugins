(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (tables) (views) (layout) (layout-split) (buffers) (document)
        (editing) (options) (views rows) (web-test relay) (views-test settled) (views-test box) (views-test reader) (views-test prose)
        (views-test md) (views-test one-line))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 1321] [height 900]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

;; A face with a background of its own, as a search's match has.
(define stylesheet (string-append (getenv "HOME") "/region-test.css"))

(call-with-output-file stylesheet
  (lambda (p)
    (put-string p ".view [data-face=\"match\"] { background-color: rgb(250, 200, 0); }\n:root { --region-test: loaded; }\n"))
  'replace)

(tables:set! web:stylesheets 'region-test stylesheet)

(define prose (buffers:make (buffers:free-name "prose") (views-test/prose:text 120)))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (settle! v) (views-test/settled:settle! page (views:id v)))

(define (show! b)
  (layout:switch-to-buffer b)
  (let ([v (layout:selected-view)])
    (test-browser:wait-for-applied page)
    (evaluate "document.fonts.ready.then(() => true)")
    (settle! v)
    v))

(define (resize! width height)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setDeviceMetricsOverride"
        `(("width" . ,width) ("height" . ,height) ("deviceScaleFactor" . 1) ("mobile" . #f))))))

(define (select! v mark point)
  (views:set-mark! v mark)
  (views:set-point! v point)
  (test-browser:wait-for-applied page)
  (settle! v))

(define (deselect! v)
  (views:set-mark! v #f)
  (test-browser:wait-for-applied page)
  (settle! v))

;; The text each stretch of a highlight holds that lies in the view, in
;; the order of the text.
(define (highlit v name)
  (vector->list
    (evaluate
      (format (string-append
                "(() => { const view = document.getElementById('view-~a'); const all = CSS.highlights.get('~a');"
                " if (all === undefined) return [];"
                " return [...all].filter((r) => view.contains(r.startContainer))"
                "   .sort((a, b) => a.compareBoundaryPoints(Range.START_TO_START, b)).map((r) => r.toString()); })()")
              (views:id v) name))))

(define (coloured v) (highlit v "views-region"))

;; The background of each box the view paints where the region goes on
;; past a line's end.
(define (end-colours v)
  (vector->list
    (evaluate
      (format "[...document.getElementById('view-~a').shadowRoot.querySelectorAll('#ends > i:not([hidden])')].map((el) => getComputedStyle(el).backgroundColor)"
              (views:id v)))))

;; Each box the view paints where the region goes on past a line's end.
(define (ends v)
  (vector->list
    (evaluate
      (format (string-append
                "[...document.getElementById('view-~a').shadowRoot.querySelectorAll('#ends > i:not([hidden])')]"
                ".map((el) => { const r = el.getBoundingClientRect(); return [r.left, r.top, r.width, r.height]; })")
              (views:id v)))))

(define (style-of v selector pseudo property)
  (evaluate (format "getComputedStyle(document.querySelector('#view-~a ~a'), ~a).~a" (views:id v) selector
                    (if pseudo (json->string pseudo) "null") property)))

(define (boxes v b) (evaluate (views-test/reader:call "boxes" (views:id v) (views-test/reader:plain b))))

(define (text-between b from to) (buffers:text-between (buffers:document b) from to))

(define (line-start b n) (document:line-start (buffers:document b) n))

;; An element around the region's text changed where a row broke at these
;; widths of the page, at some lengths of the region and not at others.
(test "no box of the text moves as the region grows over it a few characters at a time, at two widths of the page"
  (let ([v (show! prose)])
    (for-each
      (lambda (width)
        (resize! width 900)
        (settle! v)
        (deselect! v)
        (let ([still (boxes v prose)] [moved 0])
          (check (> (vector-length still) 2000))
          (do ([k 1 (+ k 1)]) ((> k 150))
            (select! v 1 (+ 1 (* 3 k)))
            (unless (equal? still (boxes v prose)) (set! moved (+ moved 1))))
          (check-equal? 0 moved)
          (check (pair? (coloured v)))))
      '(1321 1193))
    (deselect! v)
    (resize! 1321 900)
    (settle! v)))

(test "the region colours the text between point and mark and no other, a line at a time, and shows the end of each line it goes on past as a box after that line's last character, an empty line's too"
  (let* ([v (show! prose)] [from (+ (line-start prose 2) 10)] [to (+ (line-start prose 6) 4)])
    (select! v from to)
    (check-equal? (list (text-between prose from (- (line-start prose 3) 1))
                        (text-between prose (line-start prose 4) (- (line-start prose 5) 1))
                        (text-between prose (line-start prose 5) (- (line-start prose 6) 1))
                        (text-between prose (line-start prose 6) to))
                  (coloured v))
    (let ([end (ends v)]
          [last (evaluate (views-test/reader:call "caret" (views:id v) (views-test/reader:plain prose) (- (line-start prose 3) 1) 1))])
      (check-equal? 4 (length end))
      (let ([box (car end)])
        (check (< (abs (- (vector-ref box 0) (field last "x"))) 1))
        (check (< (field last "top") (+ (vector-ref box 1) (/ (vector-ref box 3) 2)) (field last "bottom")))
        (check (< 3 (vector-ref box 2) 12))))
    (deselect! v)
    (check-equal? '(() ()) (list (coloured v) (ends v)))))

(test "no line is filled to its edges: each newline inside the region, an empty line's too, shows in the colour the highlight has, which is the theme's"
  (let* ([v (show! prose)] [from (+ (line-start prose 2) 10)] [to (+ (line-start prose 6) 4)])
    (select! v from to)
    (let ([filled (evaluate (format "[...document.querySelectorAll('#view-~a .line')].filter((el) => getComputedStyle(el).backgroundColor !== 'rgba(0, 0, 0, 0)').length"
                                    (views:id v)))]
          [highlight (style-of v ".line" "::highlight(views-region)" "backgroundColor")])
      (check-equal? 0 filled)
      (check-equal? (list highlight highlight highlight highlight) (end-colours v))
      (check (not (member highlight '("rgba(0, 0, 0, 0)" "")))))
    (deselect! v)))

(test "under forced colours the highlight takes the system's highlight colours, as a newline's box does"
  (let* ([v (show! prose)] [media! (lambda (value)
                                     (test-browser:call
                                       (lambda ()
                                         (cdp-call (page-session page) "Emulation.setEmulatedMedia"
                                           `(("features" . ,(vector `(("name" . "forced-colors") ("value" . ,value)))))))))])
    (select! v (+ (line-start prose 2) 10) (+ (line-start prose 6) 4))
    (media! "active")
    (check (evaluate "matchMedia('(forced-colors: active)').matches"))
    (check-equal? (list (car (end-colours v))
                        (evaluate "(() => { const s = document.createElement('span'); s.style.color = 'HighlightText'; document.body.append(s); const c = getComputedStyle(s).color; s.remove(); return c; })()"))
                  (list (style-of v ".line" "::highlight(views-region)" "backgroundColor")
                        (style-of v ".line" "::highlight(views-region)" "color")))
    (media! "none")
    (deselect! v)))

(test "a region over the pieces of a cut line colours the text across them as one stretch"
  (let* ([text (views-test/one-line:text (+ wrap-whole-length 4000))]
         [b (buffers:make (buffers:free-name "cut") (string-append "first\n" text "\nlast\n"))]
         [v (show! b)] [start (line-start b 2)])
    (check (< 3 (evaluate (format "document.querySelectorAll('#view-~a [data-tuna-piece]').length" (views:id v)))))
    (select! v (+ start 300) (+ start 1400))
    (check-equal? (list (text-between b (+ start 300) (+ start 1400))) (coloured v))
    (deselect! v)))

(test "a region over two blocks and an atom colours each block's text and marks the atom; a span of a layer above it with a background keeps that, and one with none shows the region's and keeps its colour"
  (buffers:define-layer region-test-matches (priority 1000))
  (let* ([b (buffers:make (buffers:free-name "blocks")
              (views-test/md:doc '()
                (views-test/md:para '() "Alpha beta gamma.\n")
                (views-test/md:para '() "Al " (views-test/md:image '((src . "a.png"))) " needle here.\n")))]
         [v (show! b)] [doc (buffers:document b)] [end (- (document:length doc) 3)])
    (buffers:add-span! (buffers:layer b region-test-matches) 27 33 '((face . match)))
    (buffers:add-span! (buffers:layer b region-test-matches) 34 38 '((face . keyword)))
    (test-runner:wait-until (lambda () (equal? "loaded" (evaluate "getComputedStyle(document.documentElement).getPropertyValue('--region-test').trim()"))))
    (select! v 8 end)
    (check-equal? '("needle" "here") (list (text-between b 27 33) (text-between b 34 38)))
    (check-equal? (list (list "beta gamma." "Al  " " " (text-between b 38 end)) '("here"))
                  (list (coloured v) (highlit v "views-region-above")))
    (check-equal? (list (style-of v ".line" "::highlight(views-region)" "backgroundColor") "rgba(0, 0, 0, 0)")
                  (list (style-of v "[data-face=\"keyword\"]" "::highlight(views-region-above)" "backgroundColor")
                        (style-of v "[data-face=\"keyword\"]" #f "backgroundColor")))
    (check-equal? "rgb(250, 200, 0)" (style-of v "[data-face=\"match\"]" #f "backgroundColor"))
    (check-equal? 1 (evaluate (format "document.querySelectorAll('#view-~a .node[data-region]').length" (views:id v))))
    (deselect! v)
    (check-equal? '(() ()) (list (coloured v) (highlit v "views-region-above")))))

(test "a span with a background inside a span above the region that has none keeps its background, and the rest of the outer span shows the region's"
  (buffers:define-layer region-test-outer (priority 1000))
  (buffers:define-layer region-test-inner (priority 2000))
  (let* ([b (buffers:make (buffers:free-name "nested") "Alpha needle here.\n")] [v (show! b)])
    (buffers:add-span! (buffers:layer b region-test-outer) 7 18 '((face . keyword)))
    (buffers:add-span! (buffers:layer b region-test-inner) 9 12 '((face . match)))
    (select! v 3 19)
    (check-equal? '("needle here" "edl") (list (text-between b 7 18) (text-between b 9 12)))
    (check-equal? "edl" (evaluate (format "document.querySelector('#view-~a [data-face=\"keyword\"] [data-face=\"match\"]').textContent" (views:id v))))
    (check-equal? (list (list "pha " ".") '("ne" "e here"))
                  (list (coloured v) (highlit v "views-region-above")))
    (deselect! v)))

(test "of two windows on one buffer each colours its own region in its own text, and a view with three cursors colours each cursor's"
  (let ([v (show! prose)])
    (test-browser:press! page "C-x 3")
    (test-browser:wait-for-applied page)
    (let ([other (car (remq v (layout:views)))])
      (settle! other)
      (select! v (+ (line-start prose 4) 2) (+ (line-start prose 4) 9))
      (check-equal? (list (list (text-between prose (+ (line-start prose 4) 2) (+ (line-start prose 4) 9))) '())
                    (list (coloured v) (coloured other)))
      (views:set-mark! other (+ (line-start prose 2) 3))
      (views:set-point! other (+ (line-start prose 2) 6))
      (for-each
        (lambda (at)
          (let ([c (views:add-cursor! other (+ (line-start prose at) 5))])
            (views:set-cursor! c (+ (line-start prose at) 5) (+ (line-start prose at) 1))))
        '(5 6))
      (test-browser:wait-for-applied page)
      (settle! other)
      (check-equal? (list (text-between prose (+ (line-start prose 2) 3) (+ (line-start prose 2) 6))
                          (text-between prose (+ (line-start prose 5) 1) (+ (line-start prose 5) 5))
                          (text-between prose (+ (line-start prose 6) 1) (+ (line-start prose 6) 5)))
                    (coloured other))
      (check-equal? 1 (length (coloured v)))
      (for-each (lambda (c) (views:remove-cursor! other c)) (cdr (views:cursors other)))
      (deselect! other)
      (deselect! v)
      (layout:select! v)
      (test-browser:press! page "C-x 1")
      (test-browser:wait-for-applied page)
      (check-equal? '() (coloured v)))))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
