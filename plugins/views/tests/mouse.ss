#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (tables) (commands) (keys) (web) (test-user)
        (views-test page) (views-test md))

(options:set! views:scroll-margin 2 views:wrap-lines #f)

(define desktop (views-test/page:open 400))
(define c1 (views-test/page:client desktop))

(define (make-buffer name content) (buffers:make (buffers:free-name name) content))

(define seen '())

(define (note! entry) (set! seen (cons entry seen)))

(define (take!)
  (let ([s (reverse seen)]) (set! seen '()) s))

(define (point-of posn) (views:posn-point posn))

(define last-posn #f)

(commands:define-command (record [event (keys:command-event)])
  "Records the key and places of the event that ran it, and whether its view was current."
  (let ([key (keys:event-key event)] [start (keys:event-start event)])
    (set! last-posn start)
    (note! (append (list key (point-of start))
                   (if (equal? key "<drag-mouse-1>") (list (point-of (keys:event-end event))) '())
                   (list (eq? (views:current) (views:posn-view start)))))))

(for-each (lambda (k) (keys:bind! keys:global k record))
  '("<down-mouse-1>" "<mouse-1>" "<drag-mouse-1>" "<mouse-movement>" "<wheel-down>" "<mouse-3>"))

;; A page names a point by the marks of the elements under it, innermost
;; first, out to the view's, which carries the buffer it shows and the
;; version the screen was drawn at, and a count from the innermost mark's
;; start.
(define (view-mark view fields)
  (let ([field (lambda (name otherwise) (let ([f (assoc name fields)]) (if f (cdr f) otherwise)))])
    (format "v~a.~a.~a" (field "view" (views:id view)) (field "showing" (views:shown-count view))
            (field "version" (buffers:version (views:buffer view))))))

;; A COUNT field puts the caret that many code points into the innermost
;; mark's text, as a press on text does.
(define (item view marks fields)
  (let ([count (assoc "count" fields)])
    (append (remp (lambda (field) (member (car field) '("view" "showing" "version" "count"))) fields)
            (if count (list (cons "caret" (vector (car marks) (cdr count)))) '())
            (remp (lambda (field) (assoc (car field) fields))
                  `(("type" . "pointer") ("button" . 1) ("clicks" . 1) ("mods" . #())
                    ("at" . ,(list->vector (append marks (list (view-mark view fields))))))))))

(define (mouse! view marks . fields)
  (web:post-input! c1 (item view marks fields))
  (test-user:settle))

(define (text at) (format "t~a" at))

(define (token at) (format "n~a" at))

(define (reports-during thunk)
  (map condition-message (test-runner:reports-during thunk)))

(define stale '("Stale click: what was clicked is gone"))

(define b (make-buffer "plain" "one two\nthree\n"))
(define v (views:make b))

(test "a view's element names its buffer's version and how many buffers it has shown"
  (let ([e (views-test/page:view-element desktop v)])
    (check-equal? "0" (test-user:element-attribute e "data-version"))
    (check-equal? "0" (test-user:element-attribute e "data-showing"))))

(test "a press's place, characters after the start of a stretch of text or a token, is a position now, pressed in the view"
  (mouse! v (list (text 9)) '("action" . "up") '("count" . 2))
  (mouse! v (list (text 1)) '("action" . "down") '("count" . 3))
  (mouse! v (list (token 9)) '("action" . "up"))
  (check-equal? '(("<mouse-1>" 11 #t) ("<down-mouse-1>" 4 #t) ("<mouse-1>" 9 #t)) (take!)))

(test "a place on an older screen follows the token after it through the edits since, and one whose token went is stale"
  (buffers:replace! b 1 1 "XX")
  (mouse! v (list (text 9)) '("version" . 0) '("action" . "up") '("count" . 2))
  (mouse! v (list (text 1)) '("version" . 0) '("action" . "up") '("count" . 0))
  (check-equal? '(("<mouse-1>" 13 #t) ("<mouse-1>" 3 #t)) (take!))
  (buffers:replace! b 7 10 "")
  (check-equal? stale (reports-during (lambda () (mouse! v (list (text 1)) '("version" . 0) '("action" . "up") '("count" . 5)))))
  (mouse! v (list (text 1)) '("version" . 1) '("action" . "up") '("count" . 3))
  (check-equal? '(("<mouse-1>" 4 #t)) (take!)))

(test "a line's mark on an older screen counts from where that line started then"
  (buffers:replace! b 1 1 "\n\n")
  (mouse! v (list (text 8)) '("version" . 2) '("action" . "up") '("count" . 1))
  (check-equal? '(("<mouse-1>" 11 #t)) (take!))
  (check-equal? "\n\nXXone \nthree\n" (document:text (buffers:document b))))

(test "a press is kept for its drag's start, followed to now; a release off the pressed view ends the press there at no position, and a press with no place names none"
  (mouse! v (list (text 3)) '("action" . "down") '("count" . 0))
  (buffers:replace! b 1 1 "!")
  (mouse! v (list (text 4)) '("action" . "up") '("drag" . #t) '("count" . 4))
  (mouse! v (list (text 3)) '("action" . "down") '("count" . 0))
  (web:post-input! c1 '(("type" . "pointer") ("action" . "up") ("drag" . #t) ("button" . 1) ("clicks" . 1) ("mods" . #())))
  (test-user:settle)
  (mouse! v (list (text 3)) '("action" . "down") '("count" . 0))
  (web:post-input! c1 '(("type" . "pointer") ("action" . "up") ("button" . 1) ("clicks" . 1) ("mods" . #())))
  (test-user:settle)
  (let ([elsewhere (views:make (make-buffer "elsewhere" "far\n"))])
    (mouse! v (list (text 3)) '("action" . "down") '("count" . 0))
    (mouse! elsewhere (list (text 1)) '("action" . "up") '("drag" . #t) '("count" . 1)))
  (mouse! v '() '("action" . "down"))
  (check-equal? '(("<down-mouse-1>" 3 #t) ("<drag-mouse-1>" 4 8 #t) ("<down-mouse-1>" 3 #t) ("<drag-mouse-1>" 3 #f #t)
                  ("<down-mouse-1>" 3 #t) ("<mouse-1>" #f #t) ("<down-mouse-1>" 3 #t) ("<drag-mouse-1>" 3 #f #t)
                  ("<down-mouse-1>" #f #t))
                (take!)))

(test "a stale press reports once, and its release runs nothing and reports nothing more"
  (buffers:replace! b 1 2 "")
  (check-equal? stale (reports-during (lambda () (mouse! v (list (text 1)) '("version" . 4) '("action" . "down") '("count" . 0)))))
  (check-equal? '() (reports-during (lambda () (mouse! v (list (text 2)) '("version" . 4) '("action" . "up") '("drag" . #t) '("count" . 0)))))
  (check-equal? stale (reports-during (lambda () (mouse! v (list (text 1)) '("version" . 4) '("action" . "down") '("count" . 0)))))
  (check-equal? '() (reports-during (lambda () (mouse! v (list (text 1)) '("version" . 4) '("action" . "up") '("count" . 0)))))
  (check-equal? '() (take!)))

(commands:define-command (cut-on-press [event (keys:command-event)])
  "Removes the first characters of the pressed buffer, as a press that changes what it pressed does."
  (record event)
  (buffers:replace! b 1 2 ""))

(test "a click's release whose place only its own press's command removed runs nothing and reports nothing; another edit since makes it stale"
  (keys:bind! keys:global "<down-mouse-1>" cut-on-press)
  (let ([version (buffers:version b)])
    (mouse! v (list (text 1)) '("action" . "down") '("count" . 0))
    (check-equal? '() (reports-during (lambda () (mouse! v (list (text 1)) `("version" . ,version) '("action" . "up") '("count" . 0)))))
    (check-equal? '(("<down-mouse-1>" 1 #t)) (take!)))
  (keys:bind! keys:global "<down-mouse-1>" record)
  (let ([version (buffers:version b)])
    (mouse! v (list (text 1)) '("action" . "down") '("count" . 0))
    (buffers:replace! b 1 2 "")
    (check-equal? stale (reports-during (lambda () (mouse! v (list (text 1)) `("version" . ,version) '("action" . "up") '("count" . 0)))))
    (check-equal? '(("<down-mouse-1>" 1 #t)) (take!))))

(test "a release takes its press, so a drag with no press before it is stale"
  (mouse! v (list (text 1)) '("action" . "down") '("count" . 0))
  (mouse! v (list (text 1)) '("action" . "up") '("drag" . #t) '("count" . 2))
  (check-equal? stale (reports-during (lambda () (mouse! v (list (text 1)) '("action" . "up") '("drag" . #t) '("count" . 3)))))
  (check-equal? '(("<down-mouse-1>" 1 #t) ("<drag-mouse-1>" 1 3 #t)) (take!)))

(test "a view that has shown another buffer since, or a view that is gone, makes the click stale"
  (let ([other (make-buffer "other" "abc\n")] [before (views:shown-count v)])
    (views:set-buffer! v other)
    (check-equal? (+ before 1) (views:shown-count v))
    (mouse! v (list (text 1)) '("action" . "down") '("count" . 1))
    (check-equal? stale (reports-during (lambda () (mouse! v (list (text 1)) `("showing" . ,before) '("action" . "up") '("count" . 0)))))
    (check-equal? stale (reports-during (lambda () (mouse! v (list (text 1)) '("view" . 99999) '("action" . "up") '("count" . 0)))))
    (mouse! v (list (text 1)) '("action" . "up") '("count" . 2))
    (check-equal? '(("<down-mouse-1>" 2 #t) ("<mouse-1>" 3 #t)) (take!))
    (mouse! v (list (text 1)) '("action" . "down") '("count" . 1))
    (views:set-buffer! v b)
    (check-equal? stale (reports-during (lambda () (mouse! v (list (text 1)) '("action" . "up") '("drag" . #t) '("count" . 2)))))
    (check-equal? '(("<down-mouse-1>" 2 #t)) (take!))
    (views:set-buffer! v other)))

(test "an event with no action of a pointer's, marks that are not a list, or a count that is not a natural number is not a pointer event; a place past the text then is stale"
  (for-each
    (lambda (fields)
      (let* ([reported '()] [keep (lambda (next c) (set! reported (cons c reported)))])
        (advice-add! report keep)
        (apply mouse! v (list (text 1)) fields)
        (advice-remove! report keep)
        (check-equal? '(views:pointer-item) (map condition-who reported))))
    '((("action" . "click") ("count" . 0))
      (("action" . "up") ("count" . "x"))
      (("action" . "up") ("count" . -1))
      (("action" . "up") ("at" . "t1") ("count" . 0))))
  (for-each
    (lambda (fields)
      (check-equal? stale (reports-during (lambda () (apply mouse! v (list (text 1)) '("action" . "up") fields)))))
    '((("version" . 99) ("count" . 0))
      (("count" . 99)))))

(test "a move runs at its place, and one in a view showing another buffer since runs nothing"
  (mouse! v (list (token 2)) '("action" . "move") '("showing" . 0))
  (check-equal? '() (take!))
  (mouse! v (list (text 1)) '("action" . "move") '("count" . 1))
  (check-equal? '(("<mouse-movement>" 2 #t)) (take!)))

(tables:define-table link-keys)
(tables:define-table image-keys)
(tables:define-table own-keys)
(tables:define-table marked-keys)
(tables:define-table close-keys)
(tables:define-table tab-keys)
(tables:define-table part-keys)

(define (noting name)
  (lambda () (note! (list name (point-of (keys:event-start (keys:command-event)))))))

(commands:define-command (on-link) "Records a click on a link." ((noting 'link)))
(commands:define-command (on-image) "Records a click on an image." ((noting 'image)))
(commands:define-command (on-own) "Records a click on a span with its own keymap." ((noting 'own)))
(commands:define-command (on-marked) "Records a click on a span of the marked layer." ((noting 'marked)))
(commands:define-command (on-close) "Records a click on a close button." ((noting 'close)))
(commands:define-command (on-tab) "Records a click on a tab." ((noting 'tab)))

(keys:bind! link-keys "<mouse-1>" on-link)
(keys:bind! image-keys "<mouse-1>" on-image)
(keys:bind! own-keys "<mouse-1>" on-own)
(keys:bind! marked-keys "<mouse-1>" on-marked)
(keys:bind! close-keys "<mouse-1>" on-close)
(keys:bind! tab-keys "<mouse-1>" on-tab)
(keys:bind! tab-keys "<mouse-2>" on-tab)

(buffers:define-kind clicky-link (inline) (keymap link-keys))
(buffers:define-kind clicky-image (content atom) (inline) (keymap image-keys))
(buffers:define-layer marked (keymap marked-keys))

(define d (make-buffer "doc" (views-test/md:doc '() (views-test/md:para '() "See " (clicky-link '() "here") " and " (clicky-image '()) ".\n"))))
(define w (views:make d))

(test "each drawn node's element names its range; a token place on a node's opening names a position inside it, on an atom the one before it"
  (check-equal? '(("n1" "21") ("n6" "12") ("n17" "18"))
    (map (lambda (n) (list (test-user:element-attribute n "data-tuna-at") (test-user:element-attribute n "data-to")))
         (test-user:elements (views-test/page:view-element desktop w) "node")))
  (mouse! w (list (token 6)) '("action" . "up"))
  (mouse! w (list (text 7) (token 6)) '("action" . "up") '("count" . 2))
  (mouse! w (list (token 17)) '("action" . "up"))
  (mouse! w (list (text 12)) '("action" . "up") '("count" . 2))
  (check-equal? '((link 7) (link 9) (image 17) ("<mouse-1>" 14 #t)) (take!)))

(test "keymaps finds the atom right after the cursor too"
  (views:set-point! w 17)
  (check-equal? image-keys (car (views:keymaps w))))

(test "a click on a span looks the key up in the span's own keymap before its layer type's"
  (buffers:add-span! (buffers:layer d marked) 2 4 (list (cons 'keymap own-keys)))
  (buffers:add-span! (buffers:layer d marked) 4 6 '((face . highlight)))
  (mouse! w (list (text 2)) '("action" . "up") '("count" . 1))
  (mouse! w (list (text 2)) '("action" . "up") '("count" . 3))
  (check-equal? '((own 3) (marked 5)) (take!)))

(tables:define-table bold-keys)
(tables:define-table block-keys)

(commands:define-command (on-bold) "Records a click in bold text." ((noting 'bold)))
(commands:define-command (on-block) "Records a click in a block." ((noting 'block)))

(keys:bind! bold-keys "<mouse-1>" on-bold)
(keys:bind! block-keys "<mouse-1>" on-block)
(keys:bind! link-keys "<drag-mouse-1>" on-link)

(buffers:define-kind clicky-bold (inline) (keymap bold-keys))
(buffers:define-kind clicky-block (keymap block-keys))
(buffers:define-kind clicky-entry (content atom) (keymap image-keys))

(define lines
  (views:make
    (make-buffer "lines"
      (views-test/md:doc '()
        (views-test/md:para '() "See " (clicky-bold '() "it " (clicky-link '() "here")) "\n")
        (clicky-block '() "all " (clicky-image '()) "\n")
        (views-test/md:grid '() (views-test/md:para '() "In " (clicky-link '() "it") "\n"))
        (views-test/md:para '() (clicky-link '() "alone"))))))

;; A page puts the caret of a press past a line's text, or between two
;; of its rows, in the text nearest, and names the elements under the
;; pointer alone.
(define (press-at! over at count . fields)
  (web:post-input! c1 (cons (cons "caret" (vector at count)) (item lines over (cons* '("action" . "up") fields))))
  (test-user:settle)
  (take!))

(test "a press beside a link drawn in a line, its caret at the link's end or inside it, on the line or off it, runs nothing of the link's or of the text around it"
  (check-equal? '(("n1" "19") ("n6" "17") ("n10" "16") ("n19" "27") ("n24" "25") ("n27" "39") ("n28" "38") ("n32" "36")
                  ("n39" "48") ("n40" "47"))
    (map (lambda (n) (list (test-user:element-attribute n "data-tuna-at") (test-user:element-attribute n "data-to")))
         (test-user:elements (views-test/page:view-element desktop lines) "node")))
  (check-equal? '(((link 13)) (("<mouse-1>" 15 #t)) (("<mouse-1>" 13 #t)) (("<mouse-1>" 15 #t)))
    (list (press-at! (list (text 11) (token 10) (text 7) (token 6) (text 2) (token 1)) (text 11) 2)
          (press-at! (list (text 2) (token 1)) (text 11) 4)
          (press-at! (list (text 2) (token 1)) (text 11) 2)
          (press-at! '() (text 11) 4))))

(test "a press beside a link and over the text that holds it finds that text's keymap"
  (check-equal? '((bold 11)) (press-at! (list (text 7) (token 6) (text 2) (token 1)) (text 11) 0)))

(test "a press beside an atom in a line runs nothing of the atom's; the block's keymap takes it, and takes one off the block's own element"
  (check-equal? '(((image 24)) ((block 24)) ((block 24)))
    (list (press-at! (list (token 24) (text 20) (token 19)) (token 24) 0)
          (press-at! (list (text 20) (token 19)) (token 24) 0)
          (press-at! '() (token 24) 0))))

(test "a press beside a link inside a node drawn whole, or one that is all of its line, runs nothing of the link's"
  (check-equal? '(((link 35)) (("<mouse-1>" 35 #t)) ((link 46)) (("<mouse-1>" 46 #t)))
    (list (press-at! (list (text 33) (token 32) (text 29) (token 28) (token 27)) (text 33) 2)
          (press-at! (list (text 29) (token 28) (token 27)) (text 33) 2)
          (press-at! (list (text 41) (token 40) (token 39)) (text 41) 5)
          (press-at! '() (text 41) 5))))

(test "a press on the strip beside a line names the line's start and no node, and runs nothing of the text there, of an atom's or of the block's"
  (check-equal? '(((block 20)) (("<mouse-1>" 20 #t)) (("<mouse-1>" 24 #t)))
    (list (press-at! '() (text 20) 0)
          (press-at! '() (text 20) 0 '("strip" . #t))
          (press-at! '() (token 24) 0 '("strip" . #t))))
  (check-equal? #f (views:posn-node last-posn)))

(define entries
  (views:make (make-buffer "entries" (views-test/md:doc '() (views-test/md:para '() "x " (clicky-entry '()) "\n") (views-test/md:grid '() (clicky-entry '()))))))

(test "a press beside an atom of no inline kind, in a line's text or inside a node drawn whole, as a menu's entry, runs nothing of the atom's"
  (define (press! over at)
    (web:post-input! c1 (cons (cons "caret" (vector (token at) 0)) (item entries over '(("action" . "up")))))
    (test-user:settle)
    (take!))
  (check-equal? '(((image 4)) (("<mouse-1>" 4 #t)) ((image 8)) (("<mouse-1>" 8 #t)))
    (list (press! (list (token 4) (text 2) (token 1)) 4) (press! (list (text 2) (token 1)) 4)
          (press! (list (token 8) (token 7)) 8) (press! (list (token 7)) 8))))

(test "a drag that starts beside a link is not the link's"
  (web:post-input! c1 (cons (cons "caret" (vector (text 11) 4)) (item lines (list (text 2) (token 1)) '(("action" . "down")))))
  (check-equal? '(("<down-mouse-1>" 15 #t) ("<drag-mouse-1>" 15 3 #t)) (press-at! (list (text 2) (token 1)) (text 2) 1 '("drag" . #t))))

(test "on an older screen a press is over a link by where the link is since the edits"
  (buffers:insert! (views:buffer lines) 2 "Do ")
  (check-equal? '(((link 16)) (("<mouse-1>" 18 #t)))
    (list (press-at! (list (text 11) (token 10) (text 7) (token 6) (text 2) (token 1)) (text 11) 2 '("version" . 0))
          (press-at! (list (text 2) (token 1)) (text 11) 4 '("version" . 0)))))

(define (posn-of-click marks . fields)
  (apply mouse! w marks fields)
  (take!)
  last-posn)

(test "a posn is read through views' accessors; one off every grid has no cell"
  (keys:bind! link-keys "<mouse-1>" record)
  (keys:bind! image-keys "<mouse-1>" record)
  (let ([posn (posn-of-click (list (text 7) (token 6)) '("action" . "up") '("count" . 2))])
    (check-equal? (list w 9 #f '(#f #f))
      (list (views:posn-view posn) (views:posn-point posn) (views:posn-node posn)
            (call-with-values (lambda () (views:posn-cell posn)) list))))
  (check-raises (lambda (e) (equal? "not a position of a mouse key" (condition-message e))) (views:posn-point '#(2 1)))
  (check-raises (lambda (e) (equal? 'views:posn-view (condition-who e))) (views:posn-view '(2 1)))
  (check-raises (lambda (e) (equal? 'views:posn-cell (condition-who e))) (views:posn-cell 'here))
  (check-raises (lambda (e) (equal? "not a view" (condition-message e))) (views:shown-count 'v)))

(test "a part a mark names is the posn's part, as the page gives it; with none, #f"
  (keys:bind! link-keys "<mouse-1>" record)
  (check-equal? (list "pcpu" #f)
    (map (lambda (marks) (views:posn-part (posn-of-click marks '("action" . "up") '("count" . 2))))
         (list (list (text 7) (views:keymap-mark part-keys "pcpu")) (list (text 7))))))

(test "a place that names a token names the node the element stands for: the link, whose position is inside it, and the image atom"
  (check-equal? (list (buffers:kind-name (buffers:constructor-kind clicky-link))
                      (buffers:kind-name (buffers:constructor-kind clicky-image))
                      #f)
    (map (lambda (marks)
           (let ([n (views:posn-node (posn-of-click marks '("action" . "up") '("count" . 0)))])
             (and n (document:node-kind n))))
         (list (list (token 6)) (list (token 17)) (list (text 7))))))

(test "a press inside a grid is in the grid's cell its share of the grid falls in; off every grid it is in no cell"
  (let ([before (posn-of-click (list (text 1)) '("action" . "up") '("count" . 0))]
        [after (posn-of-click (list (views:grid-mark part-keys #f 80 24) (text 1)) '("action" . "up") '("in" . #(0.05 0.1)))])
    (check-equal? '((#f #f) (4 2))
      (list (call-with-values (lambda () (views:posn-cell before)) list)
            (call-with-values (lambda () (views:posn-cell after)) list)))))

(define (mark-number keymap)
  (let ([mark (views:keymap-mark keymap)])
    (string->number (substring mark 1 (let loop ([i 1]) (if (and (< i (string-length mark)) (char-numeric? (string-ref mark i))) (loop (+ i 1)) i))))))

(test "a keymap mark names its keymap by a lasting number, followed by its state"
  (let ([close-mark (mark-number close-keys)])
    (check (fixnum? close-mark))
    (check-equal? close-mark (mark-number close-keys))
    (check (not (eqv? close-mark (mark-number link-keys))))
    (check-equal? (format "k~a clickable" close-mark) (views:keymap-mark close-keys))
    (check-raises (lambda (e) (equal? "not a keymap" (condition-message e))) (views:keymap-mark 'close-keys))))

(test "a position's mark with a keymap and a part reads back as that position, keymap and part, and is the keymap's mark, a space and the position's"
  (mouse! w (list (views:position-mark 6 tab-keys)) '("action" . "up"))
  (check-equal? '((tab 7)) (take!))
  (let ([posn (posn-of-click (list (views:position-mark 6 part-keys "pcpu")) '("action" . "up"))])
    (check-equal? '(7 "pcpu") (list (views:posn-point posn) (views:posn-part posn))))
  (check-equal? (list (token 6)
                      (string-append (views:keymap-mark tab-keys) " " (token 6))
                      (string-append (views:keymap-mark part-keys "pcpu") " " (token 6)))
    (list (views:position-mark 6) (views:position-mark 6 tab-keys) (views:position-mark 6 part-keys "pcpu")))
  (check-raises (lambda (e) (equal? '(views:position-mark "not a position") (list (condition-who e) (condition-message e))))
    (views:position-mark -1 tab-keys))
  (check-raises (lambda (e) (equal? '(views:position-mark "not a keymap") (list (condition-who e) (condition-message e))))
    (views:position-mark 6 'tab-keys))
  (check-raises (lambda (e) (eq? 'views:position-mark (condition-who e))) (views:position-mark 6 tab-keys "two words")))

(test "a click in a marked element looks the key up there first, then in the marked keymaps around it, innermost first, then at the position"
  (let ([close (format "k~a" (mark-number close-keys))] [tab (format "k~a" (mark-number tab-keys))])
    (mouse! w (list (token 6) close) '("action" . "down"))
    (mouse! w (list (token 6) close) '("action" . "up"))
    (mouse! w (list (token 6)) '("action" . "up"))
    (check-equal? '(("<down-mouse-1>" 7 #t) (close 7) ("<mouse-1>" 7 #t)) (take!))
    (mouse! w (list (token 6) close tab) '("action" . "up"))
    (mouse! w (list (token 6) close tab) '("action" . "up") '("button" . 2))
    (mouse! w (list (token 6) tab close) '("action" . "up"))
    (mouse! w (list (token 6) close tab) '("action" . "down"))
    (check-equal? '((close 7) (tab 7) (tab 7) ("<down-mouse-1>" 7 #t)) (take!))
    (mouse! w (list (token 6) "k12345") '("action" . "up"))
    (check-equal? '(("<mouse-1>" 7 #t)) (take!))))

(test "a keymap's mark inside marked text gives both: the keymap is looked in first, and the position is the text's around it"
  (let ([close (views:keymap-mark close-keys)])
    (mouse! w (list close (text 2)) '("action" . "up") '("count" . 1))
    (mouse! w (list close (text 2) (token 1)) '("action" . "down") '("count" . 1))
    (check-equal? '((close 2) ("<down-mouse-1>" 2 #t)) (take!))))

(test "a wheel's turn is a wheel key at its place for each step, and every button is sent, a release taking its press's button"
  (mouse! v (list (text 1)) '("action" . "wheel") '("turn" . #(0 2)) '("count" . 2))
  (mouse! v (list (text 1)) '("action" . "down") '("button" . 3) '("count" . 1))
  (mouse! v (list (text 1)) '("action" . "up") '("button" . 3) '("count" . 1))
  (check-equal? '(("<wheel-down>" 3 #t) ("<wheel-down>" 3 #t) ("<mouse-3>" 2 #t)) (take!)))
