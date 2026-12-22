(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (hooks) (web) (views) (layout) (buffers) (document)
        (editing) (keys) (commands) (ask) (options) (tables) (haml) (isearch) (web-test relay) (views-test box) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700]) web-test/relay:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(define (cdp! method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method params))))

(define b (buffers:make (buffers:free-name "previews") "hello world\n"))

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

(define (refusals thunk)
  (map (lambda (c) (list (and (who-condition? c) (condition-who c)) (condition-message c))) (test-runner:reports-during thunk)))

(define (press-with! name mods)
  (test-browser:call (lambda () (page-press! page name mods))))

;; Each key a name, or a pair of a name and its modifiers.
(define (press! . keys)
  (for-each (lambda (k) (if (pair? k) (press-with! (car k) (cdr k)) (press-held! k))) keys))

(define (alt k) (cons k (modifiers alt)))
(define (shift k) (cons k (modifiers shift)))

;; The position of the line whose text starts with WORD, K code points in.
(define (split-lines s)
  (let loop ([i 0] [start 0] [acc '()])
    (cond
      [(= i (string-length s)) (reverse (cons (substring s start i) acc))]
      [(char=? (string-ref s i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring s start i) acc))]
      [else (loop (+ i 1) start acc)])))

(define (at word k)
  (let loop ([p 1] [lines (split-lines (text))])
    (cond
      [(null? lines) (error 'at "no such line" word)]
      [(let ([l (car lines)]) (and (>= (string-length l) (string-length word)) (string=? word (substring l 0 (string-length word))))) (+ p k)]
      [else (loop (+ p 1 (string-length (car lines))) (cdr lines))])))

(define (place! p)
  (views:set-cursor! (car (views:cursors v)) p #f)
  (settle!)
  (posted!))

(define (plain-newlines!) (buffers:with-buffer b (options:set-local! editing:electric-indent #f)))
(define (electric-newlines!) (buffers:with-buffer b (options:set-local! editing:electric-indent #t)))

(define (posted-number) (evaluate "window.__posted"))

;; The text shown, lines joined by line breaks, wherever a line break
;; is drawn; and the caret's place in it.
(define (shown-text)
  (let loop ([ls (lines)] [acc ""])
    (if (null? ls) acc (loop (cdr ls) (if (equal? acc "") (car ls) (string-append acc "\n" (car ls)))))))

(define (caret-at)
  (let ([c (caret-line)])
    (and c (+ (vector-ref c 1) (apply + (map (lambda (l) (+ 1 (string-length l))) (list-head (lines) (vector-ref c 0))))))))

;; Keys pressed while their posts are held show at once, the screen's
;; rows under the page's text; a screen that ends the first shows the
;; same text and caret; once all run, Tuna drew what the page showed,
;; with the cursor where it showed it, and the page told no selection
;; of its own. Gives what was shown, or #f where nothing was.
(define (held-keys name keys . options)
  (let ([drawn (html)] [before (cons (caret-at) (shown-text))] [first (+ 1 (posted-number))] [same? (memq 'same options)])
    (hold!)
    (apply press! keys)
    (let ([shown (shown-text)] [caret (caret-at)] [undone (confirmed-html)])
      (check-equal? (list name #t) (list name (or (and same? #t) (not (equal? before (cons caret shown))))))
      (check-equal? (list name drawn) (list name undone))
      (when (> (length keys) 1)
        (relay "send(0)")
        (test-runner:wait-until (lambda () (>= (vector-ref (outcomes) 0) first)))
        (settle!)
        (check-equal? (list name shown caret) (list name (shown-text) (caret-at))))
      (release!)
      (quiet!)
      (check-equal? (list name shown caret) (list name (shown-text) (caret-at)))
      (check-equal? (list name '()) (list name (filter (lambda (i) (eq? (car i) 'select)) (posted!))))
      shown)))

(define lines-of-each-length
  (string-append
    "At dawn the fleet turned north. A low swell carried the little boats past the old light and into the channel. The first mate opened the log and wrote down the time. Far across the water, a line of gulls marked the edge of a shoal. By midday the wind would change again.\n"
    "second line\nthird line here\nfourth line\nalpha\n\nsixth line\nseventh line\neighth line\nninth line here\n"
    "tenth line\neleventh\ntwelfth\nthirteenth\nfourteenth\nfifteenth\n"))

(test "typed keys show at once, dimmed, before Tuna has them, and plain once a screen confirms them"
  (set-text! "hello\n")
  (hold!)
  (press! "a" "b" "c")
  (check-equal? "abchello" (line 0))
  (check-equal? "a|b|c" (dimmed))
  (check-equal? '#(0 3) (caret-line))
  (check-equal? "hello\n" (text))
  (release!)
  (wait-for-text "abchello\n")
  (quiet!)
  (check-equal? "abchello" (line 0)))

(test "a screen that confirms the first of three typed keys shows the other two still dimmed after it"
  (set-text! "hello\n")
  (hold!)
  (press! "a" "b" "c")
  (relay "send(0)")
  (test-runner:wait-until (lambda () (equal? "ahello\n" (text))))
  (test-runner:wait-until (lambda () (equal? "b|c" (dimmed))) dimmed)
  (check-equal? "abchello" (line 0))
  (release!)
  (wait-for-text "abchello\n"))

(test "DEL and Delete take their character out at once, and typing on an empty line shows"
  (set-text! "hello\n" 3)
  (hold!)
  (press! "Backspace")
  (check-equal? "hllo" (line 0))
  (press! "Delete")
  (check-equal? "hlo" (line 0))
  (check-equal? "hello\n" (text))
  (release!)
  (wait-for-text "hlo\n")
  (set-text! "\nnext\n")
  (hold!)
  (press! "o" "k")
  (check-equal? '("ok" "next" "") (lines))
  (release!)
  (wait-for-text "ok\nnext\n"))

(test "over a region, typing and DEL show nothing until Tuna says what becomes of the region"
  (options:set! editing:delete-selection #t)
  (for-each
    (lambda (key after)
      (set-text! "hello world\n")
      (views:set-cursor! (car (views:cursors v)) 6 1)
      (settle!)
      (hold!)
      (press! key)
      (check-equal? "hello world" (line 0))
      (release!)
      (wait-for-text after))
    '("x" "Backspace") '("x world\n" " world\n"))
  (options:set! editing:delete-selection #f))

(test "where DEL dedents, it shows at once but where only blanks stand before it in its line"
  (buffers:with-buffer b (options:set-local! editing:delete-backward-dedents? #t))
  (set-text! "  one two\nthree\n" 7)
  (held-keys "DEL after text" '("Backspace" "Backspace"))
  (place! (at "three" 0))
  (held-keys "DEL at a line's start" '("Backspace"))
  (set-text! "one\n  two\n" 7)
  (hold!)
  (press! "Backspace" "x")
  (check-equal? '("one" "  two" "") (lines))
  (release!)
  (wait-for-text "one\nxtwo\n")
  (buffers:with-buffer b (options:set-local! editing:delete-backward-dedents? #f)))

(test "Return, joins, and Return then Backspace show at once as Tuna draws them, and a screen mid-run shows the same"
  (plain-newlines!)
  (set-text! lines-of-each-length)
  (place! (at "At dawn" 152))
  (held-keys "return mid wrapped line then xy" '("Enter" "x" "y"))
  (place! (at "second" 11))
  (held-keys "return at line end" '("Enter" "Enter"))
  (place! (at "sixth" 0))
  (held-keys "return at line start" '("Enter" "x"))
  (place! (+ 1 (at "alpha" 5)))
  (held-keys "return in empty line" '("Enter" "x"))
  (place! (at "ninth" 3))
  (held-keys "three returns" '("Enter" "Enter" "Enter"))
  (place! (at "thirteenth" 0))
  (held-keys "backspace at line start" '("Backspace" "x"))
  (place! (at "fourteenth" 10))
  (held-keys "delete at line end" '("Delete" "y"))
  (place! (at "second" 0))
  (held-keys "backspace at the start of line 2" '("Backspace" "z"))
  (place! (at "fourth" 4))
  (held-keys "return then backspace" '("Enter" "Backspace") 'same)
  (electric-newlines!))

(test "a screen that is not what the page showed runs the pending keys again from what it drew"
  (set-text! "hello\n" 3)
  (hold!)
  (press! "a" "b")
  (check-equal? "heabllo" (line 0))
  (buffers:replace! b 1 1 "X")
  (test-runner:wait-until (lambda () (equal? "Xheabllo" (line 0))) (lambda () (line 0)))
  (check-equal? "a|b" (dimmed))
  (press! "c")
  (check-equal? "Xheabcllo" (line 0))
  (release!)
  (wait-for-text "Xheabcllo\n")
  (quiet!)
  (check-equal? "Xheabcllo" (line 0)))

(test "word motions and word kills show at once where Tuna puts them, across a line's end and back"
  (define words "hello brave_new world\nnext line\n")
  (set-text! words 9)
  (held-keys "words forward" (list (alt "f") (alt "f") (alt "f") (alt "f")))
  (set-text! words 9)
  (held-keys "words back" (list (alt "b") (alt "ArrowLeft")))
  (set-text! words (at "next" 0))
  (held-keys "a word back across a line's end" (list (alt "b")))
  (set-text! words 9)
  (held-keys "a word killed back, and one forward" (list (alt "Backspace") (alt "d")))
  (set-text! words (at "next" 0))
  (held-keys "a word killed back across a line's end" (list (alt "Backspace")))
  (set-text! words 9)
  (held-keys "a region by words with Shift" (list (cons "ArrowRight" (modifiers alt shift))))
  (check-equal? '(12 9) (list (views:point v) (views:mark v))))

(test "Return shows where newline puts a line break alone: not before blanks, nor in a line that starts with them, nor where a mode indents"
  (electric-newlines!)
  (set-text! "one\nhello world\n  indented\n" 16)
  (held-keys "at a line's end" '("Enter"))
  (set-text! "one\nhello world\n  indented\n" 10)
  (hold!)
  (press! "Enter")
  (check-equal? '("one" "hello world" "  indented" "") (lines))
  (release!)
  (wait-for-text "one\nhello\nworld\n  indented\n")
  (set-text! "one\nhello world\n  indented\n" 27)
  (hold!)
  (press! "Enter")
  (check-equal? '("one" "hello world" "  indented" "") (lines))
  (release!)
  (wait-for-text "one\nhello world\n  indented\n  \n")
  (set-text! "one\n" 4)
  (hold!)
  (press! "Enter")
  (check-equal? '("one" "") (lines))
  (release!)
  (wait-for-text "one\n\n"))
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

(define code "(define (f x)\n  \"a string\" (car x))\n")

(define (highlighted p)
  (lambda ()
    (set-text! code p)
    (buffers:remove-span! (buffers:layer b faces-here) '((face . keyword)))
    (buffers:remove-span! (buffers:layer b faces-here) '((face . string)))
    (buffers:add-span! (buffers:layer b faces-here) 2 8 '((face . keyword)))
    (buffers:add-span! (buffers:layer b faces-here) 17 27 '((face . string)))
    (settle!)))

(define (mouse! type x y)
  (cdp! "Input.dispatchMouseEvent" (cons "type" type) (cons "x" x) (cons "y" y) (cons "button" "left")
        (cons "buttons" (if (equal? type "mousePressed") 1 0)) (cons "clickCount" 1)))

;; Where the code unit K of line L stands, as shown: a point inside its
;; left edge.
(define (left-of l k)
  (evaluate (format "(() => { const [t, o] = window.__at([~a, ~a]); const r = document.createRange(); r.setStart(t, o); r.setEnd(t, o + 1); const b = r.getBoundingClientRect(); return [b.left + 1, b.top + b.height / 2]; })()" l k)))

(define (compose! . texts)
  (for-each (lambda (t) (cdp! "Input.imeSetComposition" (cons "text" t) (cons "selectionStart" (string-length t)) (cons "selectionEnd" (string-length t))))
            texts))

(buffers:define-kind previews-page (content nodes))
(buffers:define-kind previews-para)
(buffers:define-kind previews-word (inline))

(define (bars view c start end)
  (and (eq? (views:buffer view) b)
       (let ([doc (buffers:document b)])
         (let loop ([line (document:line doc start)] [acc '()])
           (if (or (> line (document:line doc end)) (> line (document:line doc (document:length doc))))
               (reverse acc)
               (loop (+ line 1) (cons (list (document:line-start doc line) "|") acc)))))))

(define view-js (format "document.getElementById('view-~a')" (views:id v)))

(define (numbered n) (apply string-append (map (lambda (i) (format "line ~a\n" (+ 1000 i))) (iota n))))

;; The primary caret, painted inside the view's box.
(define (caret-in-view?)
  (evaluate (format "(() => { const c = caretOf(~a); if (c === null) return false; const r = c.getBoundingClientRect(); const s = scrollBox(~a).getBoundingClientRect(); return r.top >= s.top - 1 && r.bottom <= s.bottom + 1; })()" view-js view-js)))

(test "a word swiped after a key, with another writer taking out the text between, is shown after the key, where Tuna puts it"
  (set-text! "hello world\n" 1)
  (hold!)
  (press! "x")
  (check-equal? "xhello world" (line 0))
  (dispatch! "insertText" "big " '(0 . 7))
  (check-equal? "xhello big world" (line 0))
  (buffers:replace! b 1 7 "")
  (test-runner:wait-until (lambda () (equal? "xbig world" (line 0))) (lambda () (line 0)))
  (release!)
  (wait-for-text "xbig world\n")
  (quiet!)
  (check-equal? "xbig world" (line 0)))

(test "keys pending beside an edit another writer moved run again from the screen's cursors, the edit where its names now stand"
  (set-text! "hello world\n" 12)
  (hold!)
  (press! "a")
  (dispatch! "insertText" "big " '(0 . 6))
  (press! "b")
  (check-equal? "hello big bworlda" (line 0))
  (buffers:replace! b 1 1 "XYZ")
  (test-runner:wait-until (lambda () (equal? "XYZhello big bworlda" (line 0))) (lambda () (line 0)))
  (release!)
  (wait-for-text "XYZhello big bworlda\n")
  (quiet!)
  (check-equal? "XYZhello big bworlda" (line 0)))

(test "a key after an edit the page cannot write shows nothing until that edit ends, then shows where Tuna puts it"
  (set-text! "hello world\n" 6)
  (hold!)
  (dispatch! "insertText" "abc" #f)
  (do ([i 0 (+ i 1)]) ((= i 65)) (buffers:replace! b 12 12 "!"))
  (settle!)
  (let ([bangs (make-string 65 #\!)])
    (check-equal? (string-append "hello world" bangs) (line 0))
    (press! "q")
    (check-equal? (string-append "hello world" bangs) (line 0))
    (relay "send(0)")
    (test-runner:wait-until (lambda () (equal? (string-append "helloabcq world" bangs) (line 0))) (lambda () (line 0)))
    (release!)
    (wait-for-text (string-append "helloabcq world" bangs "\n"))))

(test "text written after a key goes after the key's text, as the user saw it, whether the page or the browser writes it"
  (let ([page (both-ways "after a key" (at-point plain 6) 0 "xyz" (lambda () (press! "q")))])
    (check-equal? "helloqxyz world" (list-ref page 1))
    (check-equal? "helloqxyz world" (list-ref page 6))))

(test "after a composition, a key before any screen shows at once where the composed text ends"
  (set-text! "the end\n" 5)
  (hold!)
  (compose! "App" "Apple")
  (cdp! "Input.insertText" '("text" . "Apple"))
  (press! "x")
  (check-equal? "the Applexend" (line 0))
  (check-equal? "Apple|x" (dimmed))
  (release!)
  (wait-for-text "the Applexend\n")
  (quiet!)
  (check-equal? 11 (views:point v)))

(test "Return in a line cut into pieces shows at once as Tuna draws it"
  (plain-newlines!)
  (let ([long (string-append (make-string 4500 #\x) " end")])
    (set-text! (string-append "short\n" long "\n") 107)
    (held-keys "in a cut line" '("Enter" "y"))
    (electric-newlines!)
    (set-text! (string-append "short\n" long "\n") 107)
    (held-keys "in a cut line, read back to its start" '("Enter"))))

(test "Return splits a line across faces, in nested marks and after an atom as Tuna draws it"
  (plain-newlines!)
  ((highlighted 20))
  (held-keys "in a face" '("Enter" "q"))
  ((highlighted 8))
  (held-keys "at a face's end" '("Enter" "q"))
  (set-text! plain 17)
  (held-keys "after an escape" '("Enter" "q"))
  (set-text! plain 16)
  (held-keys "before an escape" '("Enter"))
  (buffers:remove-span! (buffers:layer b faces-here) '((face . keyword)))
  (buffers:remove-span! (buffers:layer b faces-here) '((face . string)))
  (let ([nb (buffers:make (buffers:free-name "nodes") (previews-page '() (previews-para '() "see " (previews-word '() "word") " end\n")))])
    (layout:switch-to-buffer nb)
    (buffers:with-buffer nb (options:set-local! editing:electric-indent #f))
    (settle!)
    (views:set-cursor! (car (views:cursors (layout:selected-view))) 12 #f)
    (settle!)
    (posted!)
    (held-keys "after a node in a line" '("Enter" "q"))
    (layout:switch-to-buffer b)
    (settle!))
  (electric-newlines!))

(test "a place in a pending line break is named by its key, and a caret at a pending join's seam on its far side"
  (plain-newlines!)
  (set-text! "hello world\n" 6)
  (hold!)
  (press! "Enter")
  (dispatch! "insertReplacementText" "X" '(0 . 3) '(1 . 0))
  (check-equal? '("helX world" "") (lines))
  (check-equal? '((key "Enter") (edit "X" #(#("t4" 0) #(1 1 "\n")))) (posted!))
  (release!)
  (wait-for-text "helX world\n")
  (set-text! "ab\ncd\n" 4)
  (hold!)
  (press! "Backspace")
  (check-equal? '("abcd" "") (lines))
  (posted!)
  (dispatch! "insertText" "Y" #f)
  (check-equal? '("abYcd" "") (lines))
  (check-equal? '((edit "Y" #(#("t4" 0) #("t4" 0)))) (posted!))
  (release!)
  (wait-for-text "abYcd\n")
  (electric-newlines!))

(test "Return far down a long buffer, with the lines above it not held, shows at once as Tuna draws it"
  (plain-newlines!)
  (set-text! (numbered 400) (+ 1 (* 10 390) 4))
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (settle!)
  (check-equal? #t (evaluate (format "Number(~a.querySelector('.view-spacer').dataset.tunaCount) > 0" view-js)))
  (held-keys "below lines not held" '("Enter" "z"))
  (electric-newlines!))

;; What the reader finds at each position from FROM to TO: the caret's
;; row and left edge, and where a word ends each way. Read as the page
;; shows positions, with its text in, where it has any.
(define (read-at from to)
  (evaluate
    (format "Promise.all([import('views-layer'), import('views-rows')]).then(([L, R]) => { const h = window.__host(); const shown = L.displayed(h.parentElement); const r = R.read([h], h.getBoundingClientRect().left, (el) => el.localName === 'tuna-scroller', shown?.shift); const out = []; for (let p = ~a; p <= ~a; p++) { const c = r.caret(p, 1); out.push([p, c && Math.round(c.top - h.getBoundingClientRect().top), c && Math.round(c.x), r.word(p, 1, ''), r.word(p, -1, '')]); } return out; })"
            from to)))

(test "with a line split or joined at once, the reader finds outside it what it finds in the rows Tuna draws with that text"
  (plain-newlines!)
  (let ([s "first line\nsecond line here\nthird\nfourth line\n"])
    (set-text! s 18)
    (hold!)
    (press! "Enter")
    (let ([shown (read-at 1 (+ 2 (string-length s)))])
      (release!)
      (quiet!)
      (check-equal? shown (read-at 1 (+ 2 (string-length s)))))
    (set-text! s 29)
    (hold!)
    (press! "Backspace")
    (let ([shown (read-at 1 (string-length s))])
      (release!)
      (quiet!)
      (check-equal? shown (read-at 1 (string-length s)))))
  (electric-newlines!))

(define (click! l k)
  (let ([at (left-of l k)])
    (mouse! "mousePressed" (vector-ref at 0) (vector-ref at 1))
    (mouse! "mouseReleased" (vector-ref at 0) (vector-ref at 1))))

(test "a press in text a pending key wrote shows the caret there at once, named as an edit that starts there is"
  (set-text! "hello\n" 1)
  (hold!)
  (press! "a" "b" "c")
  (posted!)
  (click! 0 2)
  (check-equal? '#(0 2) (caret-line))
  (dispatch! "insertText" "Z" #f)
  (check-equal? "abZchello" (line 0))
  (let ([posted (posted!)])
    (check-equal? '(pointer pointer edit) (map car posted))
    (check-equal? 3 (vector-length (caddr (car posted))))
    (check-equal? (caddr (car posted)) (vector-ref (caddr (caddr posted)) 0)))
  (release!)
  (wait-for-text "abZchello\n")
  (quiet!)
  (check-equal? 4 (views:point v)))

(test "a press after a Return and a Backspace shows at once, and moves with the text another writer puts in before it, to where Tuna puts it"
  (plain-newlines!)
  (set-text! "hello world\nnext\n" 6)
  (hold!)
  (press! "Enter" "Backspace")
  (check-equal? '("hello world" "next" "") (lines))
  (click! 0 8)
  (check-equal? '#(0 8) (caret-line))
  (buffers:replace! b 1 1 "XY")
  (test-runner:wait-until (lambda () (equal? "XYhello world" (line 0))) (lambda () (line 0)))
  (check-equal? '#(0 10) (caret-line))
  (release!)
  (wait-for-text "XYhello world\nnext\n")
  (quiet!)
  (check-equal? '(11 #(0 10)) (list (views:point v) (caret-line)))
  (electric-newlines!))

(define (landings-posted)
  (vector->list (evaluate "window.__relay.log.map((b) => JSON.parse(b).event).filter((e) => e?.type === 'key').map((e) => e.landing !== undefined)")))

(test "with previews off a Down says where it landed, from where a press before it did, and neither shows; an edit shows, with the caret after it, through a Down behind it"
  (options:set! views:show-previews? #f)
  (set-text! "hello world\nnext line\nlast line\n" 3)
  (relay "log.splice(0)")
  (hold!)
  (press! "ArrowDown")
  (click! 0 6)
  (press! "ArrowDown")
  (check-equal? '(#(0 2) (#t #t)) (list (caret-line) (landings-posted)))
  (dispatch! "insertText" "word" #f)
  (press! "ArrowDown")
  (check-equal? '("heword" #(0 6) (#t #t #f)) (list (substring (line 0) 0 6) (caret-line) (landings-posted)))
  (release!)
  (quiet!)
  (check-equal? '("heword" 1) (list (substring (line 0) 0 6) (vector-ref (caret-line) 0)))
  (options:set! views:show-previews? #t)
  (settle!))

;; Every caret painted in the view: where each stands from the rows'
;; corner.
(define (carets-painted)
  (vector->list
    (evaluate (format "(() => { const v = ~a; const h = v.children[1].getBoundingClientRect(); return [...v.shadowRoot.querySelectorAll('#carets > [part~~=\"caret\"]:not([hidden])')].map((c) => { const r = c.getBoundingClientRect(); return [Math.round(r.left - h.left), Math.round(r.top - h.top)]; }); })()"
                      view-js))))

;; The cursors the page shows, each its point, side and mark; and the
;; cursors and buffer version the screen drew.
(define (shown-cursors)
  (evaluate (format "import('views-layer').then((m) => m.displayed(~a).cursors.map((c) => [c.point, c.side, c.mark]))" view-js)))

(define (drawn-cursors)
  (evaluate (format "JSON.parse(~a.getAttribute('preview')).cursors.map((c) => [c.point, c.side, c.mark])" view-js)))

(define (drawn-version) (evaluate (format "Number(~a.getAttribute('data-version'))" view-js)))

(define (one-cursor!)
  (for-each (lambda (c) (views:remove-cursor! v c)) (cdr (views:cursors v)))
  (settle!))

;; KEYS show at both cursors at once, with a caret painted at each; the
;; screen that runs them draws the cursors and the version the page
;; predicted, EDITS more, so nothing is run again; and the page then
;; shows what it showed.
(define (at-both name keys edits)
  (let ([before (carets-painted)] [version (drawn-version)])
    (check-equal? (list name 2) (list name (length before)))
    (hold!)
    (apply press! keys)
    (let ([shown (shown-text)] [carets (carets-painted)] [predicted (shown-cursors)])
      (check-equal? (list name 2 #f) (list name (length carets) (equal? before carets)))
      (release!)
      (quiet!)
      (check-equal? (list name predicted (+ version edits)) (list name (drawn-cursors) (drawn-version)))
      (check-equal? (list name shown carets) (list name (shown-text) (carets-painted))))))

(define (every-cursor next view) (views:cursors view))

(test "with every cursor previewed, a typed character, an erase, a Down and a Return show at both at once, as Tuna then draws them; the Down carries one landing that moves both"
  (advice-add! views:preview-cursors every-cursor)
  (plain-newlines!)
  (set-text! "first line\nsecond line\nthird line\nfourth line\n" 4)
  (views:add-cursor! v 16)
  (settle!)
  (at-both "a typed character" '("x") 2)
  (at-both "an erase" '("Backspace") 2)
  (relay "log.splice(0)")
  (at-both "a Down" '("ArrowDown") 0)
  (check-equal? '#(#(2 0))
    (evaluate "(() => { const posts = window.__relay.log.map((b) => JSON.parse(b)); return posts.filter((p) => p.event?.type === 'key').map((p) => [p.event.landing?.moves.length, posts.filter((q) => q.report?.q !== undefined).length]); })()"))
  (at-both "a Return and a character" '("Enter" "q") 4)
  (one-cursor!)
  ((highlighted 20))
  (views:add-cursor! v 4)
  (settle!)
  (at-both "in highlighted lines" '("Enter" "q") 4)
  (at-both "a join in highlighted lines" '("Backspace" "Backspace") 4)
  (one-cursor!)
  (advice-remove! views:preview-cursors every-cursor)
  (electric-newlines!))

(tables:define-table changed-mark-keys "Keys on a line's change mark.")
(buffers:define-kind previews-changed-mark (content atom)
  (draw (lambda (node view) (haml (:span ([data-tuna-at (views:keymap-mark changed-mark-keys)]))))))

;; A change mark in the gutter of each empty line, as a diff's gutter
;; marks a line it changed.
(define (changed view c start end)
  (and (eq? (views:buffer view) b)
       (let ([doc (buffers:document b)] [s (text)])
         (let loop ([line (document:line doc start)] [acc '()])
           (if (or (> line (document:line doc end)) (> line (document:line doc (document:length doc))))
               (reverse acc)
               (let ([at (document:line-start doc line)])
                 (loop (+ line 1)
                       (if (and (<= 1 at (string-length s)) (char=? #\newline (string-ref s (- at 1))))
                           (cons (list at (previews-changed-mark '())) acc)
                           acc))))))))

(test "End, Down, Home and Up beside an empty line whose gutter holds a change mark show at once where Tuna puts them"
  (tables:set! views:gutter-sources changed (views:gutter-column 10 "changed" 0.5))
  (set-text! "abc\n\ndef\n" 1)
  (check-equal? 1 (evaluate (format "~a.querySelectorAll('.view-gutter-cell [data-tuna-at]').length" view-js)))
  (held-keys "beside a changed empty line" '("End" "ArrowDown" "ArrowDown" "Home" "End" "ArrowUp" "ArrowUp"))
  (tables:remove! views:gutter-sources changed))
