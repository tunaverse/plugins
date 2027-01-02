#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (json) (hooks) (web) (views) (layout) (buffers) (document)
        (editing) (keys) (commands) (ask) (options) (tables) (haml) (isearch) (modes) (indentation) (web-test relay) (views-test box) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700]) web-test/relay:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(define (cdp! method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method params))))

(define b (buffers:make (buffers:free-name "layer") "hello world\n"))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(commands:define-command (empty-line) "Empties the first line." (buffers:replace! b 1 (- (document:length (buffers:document b)) 2) ""))
(keys:bind! keys:global "<f5>" empty-line)

(define (text) (document:text (buffers:document b)))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (settle!) (test-browser:wait-for-applied page))

;; An iPhone's dictation sends some words with no text the page can read,
;; which the browser then writes: __unreadable makes a beforeinput so.
(define helpers-js
  (string-append
    "(() => { if (window.__layer) return true; window.__layer = true;"
    " window.__host = () => document.querySelector('.view-lines[contenteditable=\"true\"]');"
    " window.__lines = () => [...window.__host().querySelectorAll('.line')];"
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

(define (dispatch! type data a . b)
  (evaluate (format "window.__dispatch(~s, ~a, ~a, ~a)" type (if data (json->string data) "null") (js-end a)
                    (if (null? b) "undefined" (js-end (car b))))))

(define (select! a . b)
  (evaluate (format "window.__select(~a, ~a)" (js-end a) (if (null? b) "undefined" (js-end (car b))))))

(define (browser-writes! s)
  (evaluate "(window.__unreadable = true)")
  (cdp! "Input.insertText" (cons "text" s))
  (evaluate "(window.__unreadable = false)"))

(define (hold!) (relay "hold('\"event\"')"))

(define (press-held! name . control)
  (test-browser:call (lambda () (page-press! page name (if (null? control) (modifiers) (modifiers control))))))

(define (release!)
  (relay "hold(null)")
  (let loop ()
    (when (> (vector-length (relay "bodies()")) 0)
      (relay "send(0)")
      (loop))))

(define (outcomes) (string->json (evaluate "document.querySelector('main#screen').dataset.inputs")))

(define (posted-count) (evaluate "window.__relay.log.length"))

;; A receipt names an input by its number, counted here from the first
;; input of those posted.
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
                        [(key) (let ([mods (field "modifiers")])
                                 (if (and (vector? mods) (> (vector-length mods) 0)) (list 'key (field "key") mods) (list 'key (field "key"))))]
                        [(edit) (list 'edit (field "text") (let ([r (field "range")]) (and r (vector-map end r))))]
                        [(select) (list 'select (end (field "anchor")) (end (field "head")))]
                        [(pointer) (list 'pointer (field "action") (end (field "caret")))]
                        [else (list (string->symbol (field "type")))])))))
           bodies))))

;; Text starts at 1: 0 is before the document's own opening. Inputs a
;; failed test left held are sent first.
(define (set-text! s . point)
  (release!)
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) s)
  (views:set-cursor! (car (views:cursors v)) (if (null? point) 1 (car point)) #f)
  (settle!)
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (settle!)
  (posted!))

(define (wait-for-text s)
  (test-runner:wait-until (lambda () (equal? s (text))) text)
  (settle!))

(define (quiet!)
  (test-runner:wait-until
    (lambda () (evaluate "(() => { const told = JSON.parse(document.querySelector('main#screen').dataset.inputs); return told[0] >= window.__posted && window.__dimmed() === '' })()")))
  (settle!))

;; Hiding a view's carets brings a screen that changes no text.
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
    (evaluate "(() => { window.__morphed = null; document.addEventListener('datastar-fetch', (e) => { if (e.detail?.type === 'datastar-patch-elements' && window.__morphed === null) window.__morphed = window.__host().innerHTML; }, { capture: true }); return true; })()")
    (another-screen!)
    (check-equal? drawn (evaluate "window.__morphed"))
    (check-equal? shown (lines))
    (check-equal? caret (caret-line))
    (check-equal? "abc" (dimmed)))
  (release!)
  (wait-for-text "helloabc world\n"))

(test "Datastar tells of each patch, as datastar-patch-elements, before it applies it, and by then the page's own text is out of the rows"
  (set-text! "hello world\n")
  (hold!)
  (dispatch! "insertText" "abc" '(0 . 0))
  (evaluate
    (string-append
      "(() => { window.__told = []; window.__gone = [];"
      " document.addEventListener('datastar-fetch', (e) => { if (e.detail?.type === 'datastar-patch-elements') window.__told.push([window.__count(), window.__text(0)]); }, { capture: true });"
      " new MutationObserver((records) => { for (const r of records) window.__gone.push(r.oldValue); })"
      "   .observe(document.querySelector('main#screen'), { attributes: true, attributeFilter: ['data-count'], attributeOldValue: true });"
      " return true; })()"))
  (another-screen!)
  (check-equal? "abchello world" (line 0))
  (let ([gone (vector->list (evaluate "window.__gone"))] [told (vector->list (evaluate "window.__told"))])
    (check (pair? gone))
    (check-equal? '() (remp (lambda (count) (member (vector count "hello world") told)) gone)))
  (release!)
  (wait-for-text "abchello world\n"))

(buffers:define-layer faces-here (priority 0))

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

;; Recorded from an iPhone's dictation: each event's type (insert or
;; delete), its text, and its target range in the line's text. A range the
;; next event names again is where the text no longer is once the page
;; wrote the first, so a browser names the selection then.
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

(test "each recorded dictation shows at once as a browser's own text field would, and ends so"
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

;; Dictations that end in a burst of words, the first over the selected
;; whole and the rest at the caret, as a browser whose text follows the
;; page's names them. A word the browser writes as text the page cannot
;; read is a U.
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

(test "each dictation that ends in a burst of words shows at once, a word the page cannot read included, and ends as the last revision"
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

(define (refusals thunk)
  (map (lambda (c) (list (and (who-condition? c) (condition-who c)) (condition-message c))) (test-runner:reports-during thunk)))

(define (post-raw-edit! text from to)
  (evaluate (format "import('tuna').then((m) => { m.event({ type: 'edit', text: ~s, range: [[~s, 0], [~s, 0]], view: window.__host().parentElement.getAttribute('data-tuna-at') }); return true; })" text from to)))

(define (dictated-after-return! shown after)
  (hold!)
  (press-held! "Enter")
  (dispatch! "insertText" "x" #f)
  (dispatch! "insertText" " " #f)
  (dispatch! "insertText" "y" #f)
  (check-equal? shown (lines))
  (relay "send(0)")
  (test-runner:wait-until (lambda () (equal? after (lines))) lines)
  (release!)
  (quiet!)
  (check-equal? after (lines)))

(tables:define-table three-keymap)
(hooks:define-hook three-hook)
(modes:define-major-mode three (keymap three-keymap) (hook three-hook))
(tables:set! indentation:indenters three (lambda (buffer position) (list 3)))

(test "dictation right after a Return goes after the indentation Tuna puts in, whether the page showed that one or another"
  (set-text! "    abc\n" 8)
  (dictated-after-return! '("    abc" "    x y" "") '("    abc" "    x y" ""))
  (let ([was (modes:major-mode b)])
    (modes:set-major-mode three b)
    (set-text! "abc\n" 4)
    (dictated-after-return! '("abc" "x y" "") '("   abc" "   x y" ""))
    (modes:set-major-mode was b)))

(test "an edit that reaches a view taking keys is refused with its reason, and the inputs after it are not run"
  (set-text! "hello\n" 6)
  (hold!)
  (press-held! "x" 'control)
  (dispatch! "insertText" "word" #f)
  (dispatch! "insertText" "s" #f)
  (let ([told (refusals (lambda () (release!) (quiet!) (test-browser:press! page "C-g") (settle!)))])
    (check-equal? '(editing:edit-input "an edit came where keys are taken: a prefix key was pending") (car told)))
  (check-equal? "hello\n" (text))
  (check-equal? '("hello" "") (lines)))

(test "a range named by one name at both ends after a pending insertion there goes after it; a range whose ends cross is refused"
  (set-text! "hello world\n" 6)
  (hold!)
  (dispatch! "insertText" "abc" #f)
  (post-raw-edit! "X" "t6" "t6")
  (check-equal? "helloabcX world" (line 0))
  (release!)
  (wait-for-text "helloabcX world\n")
  (hold!)
  (post-raw-edit! "Y" "t9" "t3")
  (check-equal? "helloabcX world" (line 0))
  (check-equal? '((editing:edit-input "the text it names has changed: its ends crossed"))
    (refusals (lambda () (release!) (quiet!))))
  (check-equal? "helloabcX world\n" (text)))

(test "a caret where a pending deletion took text out is named once, on the far side, and goes where the user saw it"
  (set-text! "hello world\n" 6)
  (hold!)
  (dispatch! "deleteContentBackward" #f '(0 . 3) '(0 . 5))
  (dispatch! "insertText" "X" #f)
  (check-equal? "helX world" (line 0))
  (check-equal? '((edit "" #(#("t4" 0) #("t6" 0))) (edit "X" #(#("t6" 0) #("t6" 0)))) (posted!))
  (release!)
  (wait-for-text "helX world\n"))

(test "a pending edit is hidden once a screen no longer says how the text moved since the last, and runs where Tuna puts it"
  (set-text! "hello world\n" 6)
  (hold!)
  (dispatch! "insertText" "abc" #f)
  (check-equal? "helloabc world" (line 0))
  (do ([i 0 (+ i 1)]) ((= i 65)) (buffers:replace! b 12 12 "!"))
  (settle!)
  (check-equal? (string-append "hello world" (make-string 65 #\!)) (line 0))
  (check-equal? "" (dimmed))
  (release!)
  (wait-for-text (string-append "helloabc world" (make-string 65 #\!) "\n"))
  (quiet!)
  (check-equal? (string-append "helloabc world" (make-string 65 #\!)) (line 0)))

(test "with a join pending, a caret at its seam is named on the far side, the end of a range there on the near side, and a range over it is refused"
  (set-text! "ab\ncd\n" 3)
  (hold!)
  (dispatch! "deleteContentForward" #f '(0 . 2) '(1 . 0))
  (check-equal? '("abcd" "") (lines))
  (dispatch! "insertText" "X" #f)
  (check-equal? '("abXcd" "") (lines))
  (check-equal? '((edit "" #(#("t3" 0) #("t4" 0))) (edit "X" #(#("t4" 0) #("t4" 0)))) (posted!))
  (release!)
  (wait-for-text "abXcd\n")
  (set-text! "ab\ncd\n" 3)
  (hold!)
  (dispatch! "deleteContentForward" #f '(0 . 2) '(1 . 0))
  (dispatch! "insertReplacementText" "Y" '(0 . 1) '(0 . 2))
  (check-equal? '("aYcd" "") (lines))
  (check-equal? '((edit "" #(#("t3" 0) #("t4" 0))) (edit "Y" #(#("t2" 0) #("t3" 0)))) (posted!))
  (release!)
  (wait-for-text "aYcd\n")
  (set-text! "ab\ncd\n" 3)
  (hold!)
  (dispatch! "deleteContentForward" #f '(0 . 2) '(1 . 0))
  (dispatch! "insertReplacementText" "Z" '(0 . 1) '(0 . 3))
  (check-equal? '("abcd" "") (lines))
  (check-equal? '((edit "" #(#("t3" 0) #("t4" 0))) (edit "Z" #(null null))) (posted!))
  (check-equal? '((views:typed-position "the page could not name the place in the text it showed"))
    (refusals (lambda () (release!) (quiet!))))
  (check-equal? "abcd\n" (text)))

(test "a selection moved in text a pending edit wrote is named by that edit's input"
  (set-text! "hello\n" 1)
  (hold!)
  (dispatch! "insertText" "abc" #f)
  (select! '(0 . 1) '(0 . 2))
  (test-runner:wait-until (lambda () (= 2 (posted-count))))
  (check-equal? '((edit "abc" #(#("t1" 0) #("t1" 0))) (select #(1 1 "abc") #(1 2 "abc"))) (posted!))
  (release!)
  (wait-for-text "abchello\n")
  (quiet!)
  (check-equal? '(3 2) (list (views:point v) (views:mark v))))

(define (shown-state)
  (let ([c (evaluate (string-append
                       "import('views-layer').then((m) => { const s = window.__host().parentElement; const c = m.displayed(s)?.cursor;"
                       " if (c !== undefined) return [c.point, c.mark]; const [mark, point] = JSON.parse(s.getAttribute('selection')); return [point, mark]; })"))])
    (list (line 0) (vector-ref c 0) (let ([m (vector-ref c 1)]) (and (fixnum? m) (not (= m (vector-ref c 0))) m)))))

(define (tuna-state)
  (let ([s (text)] [p (views:point v)] [m (views:mark v)])
    (list (substring s 0 (- (string-length s) 1)) p (and m (not (= m p)) m))))

(define others-edits
  '(((9 9 "+++")) ((5 5 "+++")) ((7 7 "+++")) ((2 2 "+++")) ((12 12 "+++"))
    ((7 9 "")) ((3 5 "")) ((9 11 "")) ((5 7 "")) ((6 7 "")) ((8 10 "")) ((4 6 "")) ((3 12 "")) ((5 9 ""))
    ((9 9 "+") (9 10 "")) ((5 5 "+") (4 5 "")) ((7 9 "") (7 7 "++"))))

(test "a pending selection and a pending edit stand where Tuna puts them, whatever another writer does beside, in and over them"
  (for-each
    (lambda (pending)
      (for-each
        (lambda (edits)
          (set-text! "hello brave world\n" 1)
          (hold!)
          (pending)
          (test-runner:wait-until (lambda () (= 1 (posted-count))))
          (for-each (lambda (e) (buffers:replace! b (car e) (cadr e) (caddr e))) edits)
          (settle!)
          (let ([shown (shown-state)])
            (test-runner:reports-during (lambda () (release!) (quiet!)))
            (check-equal? (cons edits (tuna-state)) (cons edits shown))))
        others-edits))
    (list (lambda () (select! '(0 . 4) '(0 . 8)))
          (lambda () (select! '(0 . 8) '(0 . 4)))
          (lambda () (dispatch! "insertReplacementText" "Z" '(0 . 4) '(0 . 8)))
          (lambda () (dispatch! "insertText" "Z" '(0 . 4))))))

(test "words typed behind a key that empties the line stay in sight at point once its screen comes, before Tuna has them, and go there"
  (set-text! "hello world\n" 12)
  (hold!)
  (press-held! "F5")
  (dispatch! "insertText" "some" #f)
  (dispatch! "insertText" " words" #f)
  (check-equal? "hello worldsome words" (line 0))
  (relay "send(0)")
  (test-runner:wait-until (lambda () (equal? "\n" (text))))
  (settle!)
  (check-equal? '("some words" #(0 10)) (list (line 0) (caret-line)))
  (check-equal? '() (refusals (lambda () (release!) (quiet!))))
  (check-equal? '("some words\n" 11) (list (text) (views:point v))))

(define (edits-twice buffer e)
  (when (equal? "twice" (buffers:piece-text (buffers:edit-inserted e)))
    (buffers:replace! buffer 1 1 "!")))

(test "an input that edited its buffer twice names no place in its text: an edit that names one is refused, and the page writes it nowhere"
  (hooks:add! buffers:after-edit edits-twice)
  (set-text! "hello\n" 1)
  (hold!)
  (dispatch! "insertText" "twice" #f)
  (dispatch! "insertReplacementText" "X" '(0 . 2) '(0 . 3))
  (check-equal? "twXcehello" (line 0))
  (check-equal? '((edit "twice" #(#("t1" 0) #("t1" 0))) (edit "X" #(#(1 2 "twice") #(1 3 "twice")))) (posted!))
  (relay "send(0)")
  (test-runner:wait-until (lambda () (equal? "!twicehello\n" (text))))
  (settle!)
  (check-equal? "!twicehello" (line 0))
  (check-equal? "" (dimmed))
  (check-equal? '((views:input-position "it names text that was not typed as the page showed it"))
    (refusals (lambda () (release!) (quiet!))))
  (check-equal? "!twicehello\n" (text))
  (hooks:remove! buffers:after-edit edits-twice))

(define (mouse! type x y)
  (cdp! "Input.dispatchMouseEvent" (cons "type" type) (cons "x" x) (cons "y" y) (cons "button" "left")
        (cons "buttons" (if (equal? type "mousePressed") 1 0)) (cons "clickCount" 1)))

(define (left-of l k)
  (evaluate (format "(() => { const [t, o] = window.__at([~a, ~a]); const r = document.createRange(); r.setStart(t, o); r.setEnd(t, o + 1); const b = r.getBoundingClientRect(); return [b.left + 1, b.top + b.height / 2]; })()" l k)))

(test "a press on text a pending edit pushed names the place the user saw, and moves point there"
  (set-text! "hello\n" 6)
  (hold!)
  (dispatch! "insertText" "abc" '(0 . 0))
  (posted!)
  (let ([at (left-of 0 3)])
    (mouse! "mousePressed" (vector-ref at 0) (vector-ref at 1))
    (mouse! "mouseReleased" (vector-ref at 0) (vector-ref at 1)))
  (test-runner:wait-until (lambda () (>= (posted-count) 2)))
  (check-equal? '(pointer "down" #("t1" 0)) (car (posted!)))
  (release!)
  (wait-for-text "abchello\n")
  (quiet!)
  (check-equal? 4 (views:point v)))

(tables:define-table layer-name-keys "Clicks on a name.")
(define named '())
(commands:define-command (layer-note-name) "Notes a click on a name." (set! named (cons 'name named)))
(keys:bind! layer-name-keys "<mouse-1>" layer-note-name)
(buffers:define-layer clickable-here (priority 1) (keymap layer-name-keys))

(test "a press on a name that pending text pushed runs the name's binding, where the user saw the name"
  (set-text! "see name\n" 5)
  (buffers:add-span! (buffers:layer b clickable-here) 5 9 '((face . link)))
  (settle!)
  (set! named '())
  (hold!)
  (dispatch! "insertText" "big " #f)
  (check-equal? "see big name" (line 0))
  (let ([at (left-of 0 9)])
    (mouse! "mousePressed" (vector-ref at 0) (vector-ref at 1))
    (mouse! "mouseReleased" (vector-ref at 0) (vector-ref at 1)))
  (release!)
  (quiet!)
  (check-equal? '(name) named)
  (check-equal? "see big name\n" (text))
  (buffers:remove-span! (buffers:layer b clickable-here) '((face . link))))

(define pairing-js
  (string-append
    "(() => { const h = window.__host();"
    " const kd = (key, code, shift) => h.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, cancelable: true, key, code, shiftKey: !!shift }));"
    " const ku = (key, code) => h.dispatchEvent(new KeyboardEvent('keyup', { bubbles: true, cancelable: true, key, code }));"
    " const bi = (data) => h.dispatchEvent(new InputEvent('beforeinput', { bubbles: true, cancelable: true, inputType: 'insertText', data }));"
    " kd('a', 'KeyA'); kd('Shift', 'ShiftLeft', true); ku('Shift', 'ShiftLeft'); bi('a'); ku('a', 'KeyA');"
    " kd('b', 'KeyB'); ku('b', 'KeyB'); bi('b');"
    " kd('c', 'KeyC'); bi('x'); ku('c', 'KeyC');"
    " kd('d', 'KeyD'); bi('d'); bi('d'); ku('d', 'KeyD');"
    " kd('Shift', 'ShiftLeft', true); kd('E', 'KeyE', true); bi('E'); ku('E', 'KeyE'); ku('Shift', 'ShiftLeft');"
    " return true; })()"))

(test "a key press is the character its own keydown typed, until its own keyup, whatever Shift does; any other text is an edit"
  (set-text! "\n" 1)
  (evaluate pairing-js)
  (wait-for-text "abxddE\n")
  (check-equal? '((key "a") (edit "b") (edit "x") (key "d") (edit "d") (key "E" #("shift")))
    (map (lambda (i) (if (eq? (car i) 'edit) (list-head i 2) i)) (filter (lambda (i) (memq (car i) '(key edit))) (posted!)))))

(define view-js (format "document.getElementById('view-~a')" (views:id v)))

(define (numbered n) (apply string-append (map (lambda (i) (format "line ~a\n" (+ 1000 i))) (iota n))))

(define (caret-in-view?)
  (evaluate (format "(() => { const c = caretOf(~a); if (c === null) return false; const r = c.getBoundingClientRect(); const s = scrollBox(~a).getBoundingClientRect(); return r.top >= s.top - 1 && r.bottom <= s.bottom + 1; })()" view-js view-js)))

(test "a pending join that takes the caret above the view's top brings it into view"
  (set-text! (numbered 200) (+ 1 (* 10 100)))
  (evaluate (format "(() => { const box = scrollBox(~a); const line = window.__lines()[window.__caretLine()[0]]; box.scrollTop += line.getBoundingClientRect().top - box.getBoundingClientRect().top; return true; })()" view-js))
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (settle!)
  (check-equal? 0 (vector-ref (caret-line) 1))
  (hold!)
  (let ([l (vector-ref (caret-line) 0)])
    (dispatch! "deleteContentBackward" #f (cons (- l 1) 9) (cons l 0)))
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (check-equal? #t (caret-in-view?))
  (release!)
  (quiet!))

(define (facts-at-rest edit?)
  (set-text! (string-append (make-string 70 #\x) "\n" (numbered 100)) 71)
  (evaluate (format "(() => { scrollBox(~a).scrollTop = 0; return true; })()" view-js))
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (settle!)
  (relay "log.splice(0)")
  (hold!)
  (when edit? (dispatch! "insertText" (make-string 60 #\y) #f))
  (evaluate (format "(() => { scrollBox(~a).scrollBy(0, 37); return true; })()" view-js))
  (let ([rest (lambda ()
                (exists (lambda (body)
                          (let ([report (assoc "report" (string->json body))])
                            (and report (assoc "rest" (cdr report))
                                 (map (lambda (name) (cdr (or (assoc name (cdr report)) '(#f . #f)))) '("top" "bottom" "x")))))
                        (vector->list (relay "log"))))])
    (test-runner:wait-until rest)
    (let ([told (rest)])
      (release!)
      (quiet!)
      told)))

(test "what the page tells at rest is of the rows Tuna drew, as with no text of its own"
  (let ([with (facts-at-rest #t)] [without (facts-at-rest #f)])
    (check-equal? without with)))

(test "a frame that owes no fact leaves the page's own text in the rows"
  (set-text! "hello world\n" 6)
  (hold!)
  (dispatch! "insertText" "abc" #f)
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (check-equal? 0
    (evaluate (string-append "(async () => { let n = 0; const o = new MutationObserver((r) => { n += r.length; }); o.observe(window.__host(), { subtree: true, childList: true, characterData: true });"
              " for (let i = 0; i < 10; i++) await new Promise((done) => requestAnimationFrame(done)); o.disconnect(); return n; })()")))
  (release!)
  (quiet!))

(define (compose! . texts)
  (for-each (lambda (t) (cdp! "Input.imeSetComposition" (cons "text" t) (cons "selectionStart" (string-length t)) (cons "selectionEnd" (string-length t))))
            texts))

(test "a composition over a selection and in an empty line is the edit of the range it started from, shown at once"
  (set-text! "hello world\n" 12)
  (views:set-cursor! (car (views:cursors v)) 12 7)
  (settle!)
  (hold!)
  (compose! "ear")
  (cdp! "Input.insertText" '("text" . "earth"))
  (check-equal? "hello earth" (line 0))
  (check-equal? '((edit "earth" #(#("t7" 0) #("t12" 0)))) (posted!))
  (release!)
  (wait-for-text "hello earth\n")
  (set-text! "\nnext\n" 1)
  (hold!)
  (compose! "App")
  (cdp! "Input.insertText" '("text" . "Apple"))
  (check-equal? '("Apple" "next" "") (lines))
  (check-equal? '((edit "Apple" #(#("t1" 0) #("t1" 0)))) (posted!))
  (release!)
  (wait-for-text "Apple\nnext\n"))

(test "a composition of one code point is its key, shown at once as the browser wrote it"
  (set-text! "x\n" 1)
  (hold!)
  (compose! "´")
  (cdp! "Input.insertText" '("text" . "é"))
  (check-equal? "éx" (line 0))
  (check-equal? '((key "é")) (posted!))
  (release!)
  (wait-for-text "éx\n"))

(test "a composition in a view taking keys posts its text as keys, and the browser's text goes"
  (set-text! "café\n" 1)
  (test-browser:press! page "C-s")
  (settle!)
  (check-equal? "keys" (evaluate "window.__host().dataset.input"))
  (posted!)
  (compose! "´")
  (cdp! "Input.insertText" '("text" . "é"))
  (check-equal? "café" (line 0))
  (quiet!)
  (check-equal? '((key "é")) (posted!))
  (check-equal? 5 (views:point v))
  (refusals (lambda () (test-browser:press! page "C-g") (settle!)))
  (check-equal? "café\n" (text)))

(test "a screen that comes while an input method composes changes nothing in the view composed in"
  (set-text! "say \nother\n" 5)
  (compose! "App")
  (let ([composed (html)])
    (buffers:replace! b 6 6 "an")
    (settle!)
    (check-equal? composed (html)))
  (compose! "Apple")
  (cdp! "Input.insertText" '("text" . "Apple"))
  (wait-for-text "say Apple\nanother\n")
  (quiet!)
  (check-equal? '("say Apple" "another" "") (lines)))

(test "a word an input method composes where a tap put the caret, in text that had changed, is refused with the tap, and not put where point was"
  (set-text! "hello world\nlast\n" 18)
  (hold!)
  (relay "holdStream()")
  (buffers:replace! b 1 12 "HELLO")
  (views:set-point! v 7)
  (test-user:settle)
  (select! '(0 . 4))
  (test-runner:wait-until (lambda () (= 1 (posted-count))))
  (compose! "wor")
  (let ([told (refusals
                (lambda ()
                  (relay "send(0)")
                  (relay "sendStream()")
                  (settle!)
                  (compose! "word")
                  (cdp! "Input.insertText" '("text" . "word"))
                  (release!)
                  (quiet!)))])
    (check-equal? '((views:selected-position "the text it names has changed") (editing:edit-input "the text the cursor was put in has changed")) told))
  (check-equal? "HELLO\nlast\n" (text)))

(test "a screen puts the caret beside an escape in text, never in the escape"
  (for-each
    (lambda (p)
      (set-text! plain p)
      (check-equal? (list p #t)
        (list p (evaluate "(() => { const s = document.getSelection(); const out = (n) => (n.nodeType === Node.TEXT_NODE ? n.parentElement : n).closest('[contenteditable=\"false\"]') === null; return s.rangeCount === 1 && out(s.anchorNode) && out(s.focusNode); })()"))))
    '(16 17)))

(test "after a composition, a key and a click before any screen, the key shows where the composed text ends and the click shows at once and lands where the user saw it"
  (set-text! "the end\n" 5)
  (hold!)
  (compose! "App" "Apple")
  (cdp! "Input.insertText" '("text" . "Apple"))
  (press-held! "x")
  (check-equal? "the Applexend" (line 0))
  (let ([at (left-of 0 10)])
    (mouse! "mousePressed" (vector-ref at 0) (vector-ref at 1))
    (mouse! "mouseReleased" (vector-ref at 0) (vector-ref at 1)))
  (test-runner:wait-until (lambda () (>= (posted-count) 4)))
  (check-equal? '((edit "Apple" #(#("t5" 0) #("t5" 0))) (key "x") (pointer "down" #("t5" 0)) (pointer "up" #("t5" 0))) (posted!))
  (check-equal? '#(0 10) (caret-line))
  (release!)
  (wait-for-text "the Applexend\n")
  (quiet!)
  (check-equal? 11 (views:point v)))

(test "text put in beside a datum and a join of the line that holds one show as Tuna draws them"
  (define (with-datum p)
    (lambda ()
      (set-text! "abc def\nghi\n" p)
      (buffers:remove-span! (buffers:layer b faces-here) '((before . "→ ")))
      (buffers:add-span! (buffers:layer b faces-here) 5 5 '((before . "→ ")))
      (settle!)))
  (check-equal? "abc xyzdef\n" (substring (list-ref (both-ways "before a datum" (with-datum 5) 0 "xyz" void) 7) 0 11))
  ((with-datum 9))
  (let ([drawn (html)])
    (hold!)
    (dispatch! "deleteContentBackward" #f '(0 . 7) '(1 . 0))
    (check-equal? drawn (confirmed-html))
    (release!)
    (wait-for-text "abc defghi\n"))
  (buffers:remove-span! (buffers:layer b faces-here) '((before . "→ "))))

(buffers:define-kind layer-page (content nodes))
(buffers:define-kind layer-para)
(buffers:define-kind layer-word (inline))

(test "text put in at the end of a node drawn in a line goes in the node, and what follows the node moves on"
  (let ([nb (buffers:make (buffers:free-name "nodes") (layer-page '() (layer-para '() "see " (layer-word '() "word") " end\n")))])
    (layout:switch-to-buffer nb)
    (settle!)
    ;; The node's text is 7 to 11, and 11 is where a cursor stands at its end.
    (let ([nv (layout:selected-view)] [end 11])
      (views:set-cursor! (car (views:cursors nv)) end #f)
      (settle!)
      (posted!)
      (let ([drawn (html)])
        (hold!)
        (cdp! "Input.insertText" '("text" . "xyz"))
        (check-equal? "see wordxyz end" (line 0))
        (check-equal? "wordxyz" (evaluate "window.__host().querySelector('span.node').textContent"))
        (check-equal? drawn (confirmed-html))
        (release!)
        (quiet!)
        (check-equal? "see wordxyz end" (line 0))
        (check-equal? (+ end 3) (views:point nv))))
    (layout:switch-to-buffer b)
    (settle!)))

(define (bars view c start end)
  (and (eq? (views:buffer view) b)
       (let ([doc (buffers:document b)])
         (let loop ([line (document:line doc start)] [acc '()])
           (if (or (> line (document:line doc end)) (> line (document:line doc (document:length doc))))
               (reverse acc)
               (loop (+ line 1) (cons (list (document:line-start doc line) "|") acc)))))))

(test "with a gutter whose cells hold text, a join takes the second line's cell with it and is undone whole"
  (tables:set! views:gutter-sources bars (views:gutter-column 10 "bars" 0.5))
  (check-equal? "hello xyzworld" (list-ref (both-ways "beside a gutter" (at-point "hello world\nsecond\n" 7) 0 "xyz" void) 6))
  (set-text! "hello world\nsecond\n" 12)
  (let ([drawn (html)])
    (hold!)
    (dispatch! "deleteContentForward" #f '(0 . 11) '(1 . 0))
    (check-equal? '("hello worldsecond" "") (lines))
    (check-equal? drawn (confirmed-html))
    (release!)
    (wait-for-text "hello worldsecond\n"))
  (tables:remove! views:gutter-sources bars))

(test "in a line cut into pieces with a gutter in its first piece, text put in and a join show as Tuna draws them"
  (tables:set! views:gutter-sources bars (views:gutter-column 10 "bars" 0.5))
  (let ([long (string-append (make-string 4500 #\x) " end")])
    (check-equal? (string-append "xxyz" (make-string 4498 #\x) " end")
      (list-ref (both-ways "in a cut line" (at-point (string-append "short\n" long "\n") 9) 1 "yz" void) 6))
    (set-text! (string-append "short\n" long "\n") 7)
    (let ([drawn (html)])
      (hold!)
      (dispatch! "deleteContentBackward" #f '(0 . 5) '(1 . 0))
      (check-equal? (string-append "short" long) (line 0))
      (check-equal? drawn (confirmed-html))
      (release!)
      (wait-for-text (string-append "short" long "\n"))))
  (tables:remove! views:gutter-sources bars))
