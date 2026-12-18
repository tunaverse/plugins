(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (keys) (commands) (ask) (options) (tables) (haml) (web-test relay) (views-test box) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700]) web-test/relay:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(define (cdp! method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method params))))

(define b (buffers:make (buffers:free-name "layer") "hello world\n"))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (text) (document:text (buffers:document b)))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (settle!) (test-browser:wait-for-applied page))

;; The page's helpers: the rows edited natively; a point in a line's text
;; the page may edit, K code units in; a native event the platform sends
;; over the range from A to B, each a line and K, or at the caret; and a
;; capture that makes a beforeinput's text unreadable while __unreadable
;; is set, as an iPhone's dictation sends some words, so the browser
;; writes it.
(define helpers-js
  (string-append
    "(() => { if (window.__layer) return true; window.__layer = true;"
    " window.__host = () => document.querySelector('.view-lines[contenteditable=\"true\"]');"
    " window.__lines = () => [...window.__host().querySelectorAll(':scope > .line')];"
    " const open = (t) => t.parentElement.closest('[contenteditable=\"false\"]') === null;"
    " window.__at = ([line, k]) => { const el = window.__lines()[line];"
    "   const w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT);"
    "   for (let t = w.nextNode(); t !== null; t = w.nextNode()) { if (!open(t)) continue; if (k <= t.data.length) return [t, k]; k -= t.data.length; }"
    "   return [el, 0]; };"
    " window.__text = (line) => { const el = window.__lines()[line]; if (el === undefined) return null; let s = '';"
    "   const w = document.createTreeWalker(el, NodeFilter.SHOW_TEXT); for (let t = w.nextNode(); t !== null; t = w.nextNode()) if (open(t)) s += t.data; return s; };"
    " window.__select = (a, b) => { const [s, so] = window.__at(a); const [e, eo] = window.__at(b ?? a); document.getSelection().setBaseAndExtent(s, so, e, eo); return true; };"
    " window.__dispatch = (inputType, data, a, b) => { const sel = document.getSelection();"
    "   const [s, so] = a === null ? [sel.focusNode, sel.focusOffset] : window.__at(a);"
    "   const [e, eo] = a === null ? [s, so] : window.__at(b ?? a);"
    "   sel.setBaseAndExtent(s, so, e, eo);"
    "   window.__host().dispatchEvent(new InputEvent('beforeinput', { bubbles: true, cancelable: true, inputType, data,"
    "     targetRanges: [new StaticRange({ startContainer: s, startOffset: so, endContainer: e, endOffset: eo })] })); return true; };"
    " window.__unreadable = false;"
    " window.addEventListener('beforeinput', (e) => { if (window.__unreadable) Object.defineProperty(e, 'data', { value: null }); }, { capture: true });"
    " window.__dimmed = () => [...(CSS.highlights.get('views-provisional') ?? [])].map((r) => {"
    "   const x = document.createRange(); x.setStart(r.startContainer, r.startOffset); x.setEnd(r.endContainer, r.endOffset); return x.toString(); }).join('|');"
    " window.__count = () => document.querySelector('main#screen').dataset.count;"
    " window.__confirmed = () => import('views-layer').then((m) => m.confirmed(() => window.__host().innerHTML));"
    " window.__caretLine = () => { const s = document.getSelection(); const lines = window.__lines();"
    "   const line = lines.findIndex((l) => l.contains(s.focusNode)); if (line < 0) return null;"
    "   const r = document.createRange(); r.setStart(lines[line], 0); r.setEnd(s.focusNode, s.focusOffset); return [line, [...r.toString()].length]; };"
    " return true; })()"))

(define (lines) (vector->list (evaluate "window.__lines().map((l, i) => window.__text(i))")))
(define (line k) (evaluate (format "window.__text(~a)" k)))
(define (dimmed) (evaluate "window.__dimmed()"))
(define (html) (evaluate "window.__host().innerHTML"))
(define (confirmed-html) (evaluate "window.__confirmed()"))
(define (caret-line) (evaluate "window.__caretLine()"))

(define (js-end end) (if end (format "[~a, ~a]" (car end) (cdr end)) "null"))

;; The platform's edit over the range from A to B, each a pair of a line
;; and a code unit in its text, or at the caret where A is #f.
(define (dispatch! type data a . b)
  (evaluate (format "window.__dispatch(~s, ~a, ~a, ~a)" type (if data (json->string data) "null") (js-end a)
                    (if (null? b) "undefined" (js-end (car b))))))

(define (select! a . b)
  (evaluate (format "window.__select(~a, ~a)" (js-end a) (if (null? b) "undefined" (js-end (car b))))))

;; Text the browser writes, as one whose text the page cannot read.
(define (browser-writes! s)
  (evaluate "(window.__unreadable = true)")
  (cdp! "Input.insertText" (cons "text" s))
  (evaluate "(window.__unreadable = false)"))

(define (hold!) (relay "hold('\"event\"')"))

;; A key pressed while posts are held: no post reaches the network.
(define (press-held! name) (test-browser:call (lambda () (page-press! page name (modifiers)))))

(define (release!)
  (relay "hold(null)")
  (let loop ()
    (when (> (vector-length (relay "bodies()")) 0)
      (relay "send(0)")
      (loop))))

(define (outcomes) (string->json (evaluate "document.querySelector('main#screen').dataset.inputs")))

(define (posted-count) (evaluate "window.__relay.log.length"))

;; What the page posted as inputs since the last call: each item's type,
;; with a key's name, an edit's text and range, a select's ends and a
;; press's caret. A receipt names an input by its number, counted here
;; from the first input of those posted.
(define (posted!)
  (let* ([bodies (filter (lambda (body) (assoc "event" (string->json body))) (vector->list (relay "log.splice(0)")))]
         [base (if (null? bodies) 0 (- (cdr (assoc "n" (cdr (assoc "event" (string->json (car bodies)))))) 1))])
    (define (end e) (if (and (vector? e) (= 3 (vector-length e))) (vector (- (vector-ref e 0) base) (vector-ref e 1) (vector-ref e 2)) e))
    (filter values
      (map (lambda (body)
             (let ([event (assoc "event" (string->json body))])
               (and event
                    (let* ([item (cdr event)] [field (lambda (name) (cdr (or (assoc name item) '(#f . #f))))])
                      (case (string->symbol (field "type"))
                        [(key) (list 'key (field "key"))]
                        [(edit) (list 'edit (field "text") (let ([r (field "range")]) (and r (vector-map end r))))]
                        [(select) (list 'select (end (field "anchor")) (end (field "head")))]
                        [(pointer) (list 'pointer (field "action") (end (field "caret")))]
                        [else (list (string->symbol (field "type")))])))))
           bodies))))

;; Text starts at 1: 0 is before the document's own opening.
(define (set-text! s . point)
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) s)
  (views:set-cursor! (car (views:cursors v)) (if (null? point) 1 (car point)) #f)
  (settle!)
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (settle!)
  (posted!))

(define (wait-for-text s)
  (test-runner:wait-until (lambda () (equal? s (text))) text)
  (settle!))

;; Every input posted has ended and the page shows no text of its own.
(define (quiet!)
  (test-runner:wait-until
    (lambda () (evaluate "(() => { const told = JSON.parse(document.querySelector('main#screen').dataset.inputs); return told[0] >= window.__posted && window.__dimmed() === '' })()")))
  (settle!))

;; A screen that changes no text of the view: its carets hidden.
(define (another-screen!)
  (let ([was (evaluate "window.__count()")])
    (options:set! views:cursor-visible (not (views:cursor-visible)))
    (test-runner:wait-until (lambda () (not (equal? was (evaluate "window.__count()")))))
    (options:set! views:cursor-visible (not (views:cursor-visible)))
    (test-runner:wait-until (lambda () (not (equal? was (evaluate "window.__count()")))))))

(evaluate views-test/settled:install-js)
(evaluate helpers-js)
(evaluate "(() => { window.__posted = 0; document.addEventListener('tuna-post', (e) => { if (e.detail?.event) window.__posted = e.detail.event.n; }, { capture: true }); return true; })()")
(settle!)
(posted!)

(test "an edit over a range across two lines joins them at once, and the screen that runs it draws what the page showed"
  (set-text! "hello world\nsecond line\nthird\n")
  (let ([drawn (html)])
    (hold!)
    (dispatch! "insertReplacementText" "X" '(0 . 5) '(1 . 6))
    (check-equal? '("helloX line" "third" "") (lines))
    (check-equal? "X" (dimmed))
    (check-equal? drawn (confirmed-html))
    (check-equal? '((edit "X" #(#("t6" 0) #("t19" 0)))) (posted!))
    (release!)
    (wait-for-text "helloX line\nthird\n")
    (quiet!)
    (check-equal? '("helloX line" "third" "") (lines))))

(test "a newline the platform puts in splits the line at once, and an edit across the split line names what the user saw"
  (set-text! "hello world\n")
  (let ([drawn (html)])
    (hold!)
    (dispatch! "insertParagraph" #f '(0 . 5))
    (check-equal? '("hello" " world" "") (lines))
    (dispatch! "insertReplacementText" "Y" '(0 . 3) '(1 . 3))
    (check-equal? '("helYrld" "") (lines))
    (check-equal? drawn (confirmed-html))
    (check-equal? '((edit "\n" #(#("t6" 0) #("t6" 0))) (edit "Y" #(#("t4" 0) #("t9" 0)))) (posted!))
    (release!)
    (wait-for-text "helYrld\n")))

(test "a screen that comes while edits are pending puts the page's text back where it was, and the caret with it"
  (set-text! "hello world\n")
  (hold!)
  (select! '(0 . 5))
  (dispatch! "insertText" "abc" #f)
  (let ([shown (lines)] [caret (caret-line)] [drawn (confirmed-html)])
    (evaluate "(() => { window.__morphed = null; window.addEventListener('datastar-fetch', (e) => { if (e.detail?.type === 'datastar-patch-elements' && window.__morphed === null) window.__morphed = window.__host().innerHTML; }, { capture: true }); return true; })()")
    (another-screen!)
    (check-equal? drawn (evaluate "window.__morphed"))
    (check-equal? shown (lines))
    (check-equal? caret (caret-line))
    (check-equal? "abc" (dimmed)))
  (release!)
  (wait-for-text "helloabc world\n"))

(buffers:define-layer faces-here (priority 0))

;; Text put in at one place twice: by the page, from a platform's edit,
;; and by the browser, as text the page cannot read. Both post the same
;; inputs and show the same text; the text is taken out for what the
;; page tells and put back after a screen; both end the same. SETUP!
;; puts the buffer's text and point; PRELUDE runs once inputs are held.
(define (both-ways name setup! k s prelude)
  (define (run write!)
    (setup!)
    (let ([drawn (html)])
      (hold!)
      (prelude)
      (posted!)
      (write! s)
      (let* ([posted (posted!)] [shown (line k)] [undone (equal? drawn (confirmed-html))] [caret (caret-line)])
        (another-screen!)
        (let ([replayed (line k)] [replayed-caret (caret-line)])
          (release!)
          (quiet!)
          (list posted shown undone caret replayed replayed-caret (line k) (text))))))
  (let ([page (run (lambda (s) (cdp! "Input.insertText" (cons "text" s))))]
        [browser (run browser-writes!)])
    (check-equal? (list name page) (list name browser))
    (check-equal? (list name #t) (list name (list-ref browser 2)))
    (check-equal? (list name (list-ref browser 1) (list-ref browser 3)) (list name (list-ref browser 4) (list-ref browser 5)))
    page))

(define plain "hello world\n\nab\x1;cd\nthe end\n")

(define (at-point s p . mark)
  (lambda ()
    (set-text! s p)
    (unless (null? mark)
      (views:set-cursor! (car (views:cursors v)) p (car mark))
      (settle!))))

(test "text the browser writes is read as the page writes it: mid line, at a line's ends, in an empty line, over a selected word"
  (check-equal? "helloxyz world" (list-ref (both-ways "mid line" (at-point plain 6) 0 "xyz" void) 6))
  (check-equal? "xyzhello world" (list-ref (both-ways "line start" (at-point plain 1) 0 "xyz" void) 6))
  (check-equal? "hello worldxyz" (list-ref (both-ways "line end" (at-point plain 12) 0 "xyz" void) 6))
  (check-equal? "xyz" (list-ref (both-ways "empty line" (at-point plain 13) 1 "xyz" void) 6))
  (check-equal? "hello earth" (list-ref (both-ways "selected word" (at-point plain 12 7) 0 "earth" void) 6)))

(test "text written after a key that showed nothing goes where the user saw the caret, and after the key's text once it runs"
  (let ([page (both-ways "after a held key" (at-point plain 6) 0 "xyz" (lambda () (press-held! "q")))])
    (check-equal? "helloxyz world" (list-ref page 1))
    (check-equal? "helloqxyz world" (list-ref page 6))))

(test "beside an escape the caret stands in text, never in the escape, and text goes where the user saw it"
  (let ([before (both-ways "before an escape" (at-point plain 16) 2 "xyz" void)])
    (check-equal? "abxyz" (substring (list-ref before 6) 0 5))
    (check-equal? '(#t) (list (string=? "abxyz\x1;cd" (substring (list-ref before 7) 13 21)))))
  (let ([after (both-ways "after an escape" (at-point plain 17) 2 "xyz" void)])
    (check-equal? "ab\x1;xyzcd" (substring (list-ref after 7) 13 21))))

(define code "(define (f x)\n  \"a string\" (car x))\n")

(define (highlighted p)
  (lambda ()
    (set-text! code p)
    (buffers:remove-span! (buffers:layer b faces-here) '((face . keyword)))
    (buffers:remove-span! (buffers:layer b faces-here) '((face . string)))
    (buffers:add-span! (buffers:layer b faces-here) 2 8 '((face . keyword)))
    (buffers:add-span! (buffers:layer b faces-here) 17 27 '((face . string)))
    (settle!)))

(test "text the browser writes in, at the end of and at the start of a highlighted span is read as the page writes it"
  (check-equal? "  \"a xyzstring\" (car x))" (list-ref (both-ways "in a span" (highlighted 20) 1 "xyz" void) 6))
  (check-equal? "(definexyz (f x)" (list-ref (both-ways "at a span's end" (highlighted 8) 0 "xyz" void) 6))
  (check-equal? "(xyzdefine (f x)" (list-ref (both-ways "at a span's start" (highlighted 2) 0 "xyz" void) 6))
  (buffers:remove-span! (buffers:layer b faces-here) '((face . keyword)))
  (buffers:remove-span! (buffers:layer b faces-here) '((face . string))))

;; Each recorded session of an iPhone's dictation in an empty line, as
;; it reached the page: each event's type (insert or delete), its text,
;; and its target range in the line's text. A range the next event
;; names again is where the text no longer is once the page wrote the
;; first, so a browser names the selection then.
(define sessions "[[\"\",[[\"i\",\"thi\",0,0],[\"i\",\"this\",3,3],[\"i\",\" \",3,3],[\"i\",\"is\",3,3],[\"i\",\" \",3,3],[\"i\",\"a\",3,3],[\"i\",\" \",3,3],[\"i\",\"test\",3,3],[\"i\",\" \",3,3],[\"i\",\"to\",3,3],[\"i\",\" \",3,3],[\"i\",\"see\",3,3],[\"i\",\" \",3,3],[\"i\",\"if\",3,3],[\"i\",\" \",3,3],[\"i\",\"the\",3,3],[\"i\",\" \",3,3],[\"i\",\"dictation\",3,3],[\"i\",\" \",3,3],[\"i\",\"is\",3,3],[\"i\",\" \",3,3],[\"i\",\"working\",3,3],[\"i\",\" \",3,3],[\"i\",\"well\",3,3],[\"i\",\" \",3,3],[\"i\",\"on\",3,3],[\"i\",\" \",3,3],[\"i\",\"my\",3,3],[\"i\",\" \",3,3],[\"i\",\"iPhone\",3,3]]],[\"\",[[\"i\",\"Apple\",0,0]]],[\"\",[[\"i\",\"thi\",0,0],[\"i\",\"this\",0,3],[\"i\",\"this is\",0,4],[\"i\",\"this is a\",0,7],[\"i\",\"this is a test to\",0,9],[\"i\",\"this is a test to see\",0,17],[\"i\",\"this is a test to see if the\",0,21],[\"i\",\"this is a test test to see if the\",0,28],[\"i\",\"this is a test to see if the dictation\",0,33],[\"i\",\"this is a test to see if the dictation is working\",0,38],[\"i\",\"this is a test to see if the dictation is working well on\",0,49],[\"i\",\"this is a test to see if the dictation is working well on my\",0,57],[\"i\",\"this is a test to see if the dictation is working well on my iPhone\",0,60],[\"i\",\"this\",0,67],[\"i\",\" \",0,67],[\"i\",\"is\",0,67],[\"i\",\" \",0,67],[\"i\",\"a\",0,67],[\"i\",\" \",0,67],[\"i\",\"test\",0,67],[\"i\",\" \",0,67],[\"i\",\"to\",0,67],[\"i\",\" \",0,67],[\"i\",\"see\",0,67],[\"i\",\" \",0,67],[\"i\",\"if\",0,67],[\"i\",\" \",0,67],[\"i\",\"the\",0,67],[\"i\",\" \",0,67],[\"i\",\"dictation\",0,67],[\"i\",\" \",0,67],[\"i\",\"is\",0,67],[\"i\",\" \",0,67],[\"i\",\"working\",0,67],[\"i\",\" \",0,67],[\"i\",\"well\",0,67],[\"i\",\" \",0,67],[\"i\",\"on\",0,67],[\"i\",\" \",0,67],[\"i\",\"my\",0,67],[\"i\",\" \",0,67],[\"i\",\"iPhone\",0,67]]],[\"\",[[\"i\",\"T\",0,0],[\"i\",\"The\",0,1],[\"i\",\"The dictation\",0,3],[\"i\",\"The dictation seems\",0,13],[\"i\",\"The dictation seems not\",0,19],[\"i\",\"The dictation seems not to\",0,23],[\"i\",\"The dictation seems not to be\",0,26],[\"i\",\"The dictation seems not to be working\",0,29],[\"i\",\"The dictation seems not to be working quite\",0,37],[\"i\",\"The dictation seems not to be working quite right\",0,43],[\"i\",\"The\",0,49],[\"i\",\" \",0,49],[\"i\",\"dictation\",0,49],[\"i\",\" \",0,49],[\"i\",\"seems\",0,49],[\"i\",\" \",0,49],[\"i\",\"not\",0,49],[\"i\",\" \",0,49],[\"i\",\"to\",0,49],[\"i\",\" \",0,49],[\"i\",\"be\",0,49],[\"i\",\" \",0,49],[\"i\",\"working\",0,49],[\"i\",\" \",0,49],[\"i\",\"quite\",0,49],[\"i\",\" \",0,49],[\"i\",\"right\",0,49]]],[\"The \",[[\"i\",\"The\",4,4],[\"i\",\"The dictation\",4,7],[\"i\",\"The dictation is bug\",4,17],[\"i\",\"The\",4,24],[\"i\",\" \",4,24],[\"i\",\"dictation\",4,24],[\"i\",\" \",4,24],[\"i\",\"is\",4,24],[\"i\",\" \",4,24],[\"i\",\"buggy\",4,24]]],[\"\",[[\"i\",\"ma\",0,0],[\"i\",\"mayb\",0,2],[\"d\",null,3,4],[\"i\",\"maybe\",3,3],[\"i\",\" \",3,3],[\"i\",\"it'll\",3,3],[\"i\",\" \",3,3],[\"i\",\"work\",3,3],[\"i\",\" \",3,3],[\"i\",\"better\",3,3],[\"i\",\" \",3,3],[\"i\",\"if\",3,3],[\"i\",\" \",3,3],[\"i\",\"I\",3,3],[\"i\",\" \",3,3],[\"i\",\"only\",3,3],[\"i\",\" \",3,3],[\"i\",\"have\",3,3],[\"i\",\" \",3,3],[\"i\",\"one\",3,3],[\"i\",\" \",3,3],[\"i\",\"connected\",3,3],[\"i\",\" \",3,3],[\"i\",\"device\",3,3]]],[\"\",[[\"i\",\"Th\",0,0],[\"i\",\"The\",0,2],[\"i\",\"The dictation is\",0,3],[\"i\",\"The dictation is buggy\",0,16],[\"i\",\"The\",0,22],[\"i\",\" \",0,22],[\"i\",\"dictation\",0,22],[\"i\",\" \",0,22],[\"i\",\"is\",0,22],[\"i\",\" \",0,22],[\"i\",\"buggy\",0,22]]]]")

(define replay-js
  (string-append
    "((init, events) => {"
    " let text = init; let previous = null; let caret = init.length;"
    " for (const [type, data, s0, e0] of events) {"
    "   let [s, e] = [s0, e0];"
    "   if (previous !== null && previous[0] === s0 && previous[1] === e0 && previous[2] === 'i') { s = caret; e = caret; }"
    "   previous = [s0, e0, type];"
    "   const insert = type === 'i';"
    "   window.__dispatch(insert ? 'insertText' : 'deleteContentBackward', insert ? data : null, [0, s], [0, e]);"
    "   text = text.slice(0, s) + (insert ? data : '') + text.slice(e); caret = s + (insert ? data.length : 0);"
    " }"
    " return text; })"))

(test "each recorded dictation of the first trial shows at once as a browser's own text field would, and ends so"
  (for-each
    (lambda (session)
      (let ([init (vector-ref session 0)])
        (set-text! (string-append init "\nnext\n") (+ 1 (string-length init)))
        (hold!)
        (let ([expected (evaluate (string-append replay-js "(" (json->string init) ", " (json->string (vector-ref session 1)) ")"))])
          (check-equal? expected (line 0))
          (release!)
          (wait-for-text (string-append expected "\nnext\n"))
          (quiet!)
          (check-equal? expected (line 0)))))
    (vector->list (string->json sessions))))

;; The three bursts of the second trial: each revision over the one
;; before it, the selection of the whole, then a token at a time, the
;; first over the selection and the rest at the caret, as a browser
;; whose text follows the page's names them. A word the browser writes
;; as text the page cannot read is a U.
(define bursts
  '(("dictation test this is another dictation test"
     (i "d" 0 0) (i "dict" 0 1) (i "dictati" 0 4) (i "dictation" 0 7) (i "dictation test this" 0 9)
     (i "dictation test this is" 0 19) (i "dictation test this is another" 0 22)
     (i "dictation test this is another dictation" 0 30) (i "dictation test this is another dictation test" 0 40)
     (s 0 45) (i "dictation" 0 45) (i " ") (i "test") (i " ") (i "this") (i " ") (i "is") (i " ") (i "another")
     (i " ") (i "dictation") (i " ") (i "test"))
    ("Apple banana orange"
     (i "A" 0 0) (i "Appl" 0 1) (i "Apple" 0 4) (i "Apple banana" 0 5) (i "Apple banana orange" 0 12)
     (i "Apple" 0 19) (i " ") (u "banana") (i " ") (i "orange"))
    ("Apple apple banana banana orange orange"
     (i "Appl" 0 0) (i "Apple" 0 4) (i "Apple Apple" 0 5) (i "Apple apple banana banana" 0 11)
     (i "Apple apple banana banana orange orange" 0 25) (s 0 39) (u "Apple" 0 39)
     (i " ") (i "apple") (i " ") (i "banana") (i " ") (i "banana") (i " ") (i "orange") (i " ") (i "orange"))))

(define (burst! events)
  (for-each
    (lambda (e)
      (let ([range (and (not (eq? (car e) 's)) (pair? (cddr e)) (cons (cons 0 (caddr e)) (cons 0 (cadddr e))))])
        (case (car e)
          [(i) (if range (dispatch! "insertText" (cadr e) (car range) (cdr range)) (dispatch! "insertText" (cadr e) #f))]
          [(s) (select! (cons 0 (cadr e)) (cons 0 (caddr e)))]
          [(u) (when range (select! (car range) (cdr range))) (browser-writes! (cadr e))])))
    events))

(test "each dictation burst of the second trial shows at once, a word the page cannot read included, and ends as the last revision"
  (for-each
    (lambda (burst)
      (set-text! "\nnext\n" 1)
      (hold!)
      (burst! (cdr burst))
      (check-equal? (car burst) (line 0))
      (release!)
      (wait-for-text (string-append (car burst) "\nnext\n"))
      (quiet!)
      (check-equal? (car burst) (line 0)))
    bursts))

(test "eighty dictated words pending are all shown at once and all run"
  (set-text! "\n" 1)
  (hold!)
  (let ([words (map (lambda (i) (format "w~a " i)) (iota 80))])
    (for-each (lambda (w) (dispatch! "insertText" w #f)) words)
    (let ([all (apply string-append words)])
      (check-equal? all (line 0))
      (release!)
      (wait-for-text (string-append all "\n")))))
