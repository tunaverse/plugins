#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (keys) (commands) (undo) (ask) (options) (layout-split) (isearch) (haml) (web-test relay) (views-test box) (views-test own) (views-test settled))

(define page (test-browser:open (page-options [width 1000] [height 700]) web-test/relay:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(define (cdp! method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method params))))

(define b (buffers:make (buffers:free-name "input") "hello world\nApp\nrecieve it\n"))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define c (test-browser:client page))

(define (text) (document:text (buffers:document b)))

(define said '())
(options:set! ask:message-writer (lambda (message) (set! said (cons message said))))
(define (said!) (let ([s (reverse said)]) (set! said '()) s))

;; Text starts at 1: 0 is before the document's own opening.
(define (set-text! s)
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) s)
  (views:set-cursor! (car (views:cursors v)) 1 #f)
  (test-browser:wait-for-applied page)
  (posted!))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (posted!)
  (let ([bodies (vector->list (relay "log.splice(0)"))])
    (filter values
      (map (lambda (body)
             (let ([event (assoc "event" (string->json body))])
               (and event
                    (let ([item (cdr event)])
                      (define (field name) (cdr (or (assoc name item) '(#f . #f))))
                      (let ([type (string->symbol (field "type"))])
                        (case type
                          [(key) (list 'key (field "key") (field "code"))]
                          [(edit) (list 'edit (field "text") (field "range"))]
                          [(select) (list 'select (field "anchor") (field "head"))]
                          [else (list type)]))))))
           bodies))))

(define (inputs-of types) (filter (lambda (i) (memq (car i) types)) (posted!)))

(define seen '())
(define (inputs-of* types)
  (set! seen (append seen (posted!)))
  (filter (lambda (i) (memq (car i) types)) seen))

(define (settle!)
  (test-browser:wait-for-applied page))

(define (wait-for-text s)
  (test-runner:wait-until (lambda () (equal? s (text))) text)
  (settle!))

(define (point) (views:point v))

(define (outcomes) (string->json (evaluate "document.querySelector('main#screen').dataset.inputs")))

(evaluate views-test/settled:install-js)

(settle!)
(posted!)

(test "the selected view's rows are edited natively, and those of no other view are"
  (check-equal? '#("true" "text")
    (evaluate (format "(() => { const h = document.querySelector('#view-~a .view-lines'); return [h.contentEditable, h.dataset.input]; })()"
                (views:id v))))
  (check-equal? 1 (evaluate "document.querySelectorAll('[contenteditable=\"true\"]').length"))
  (check-equal? #t (evaluate (format "document.activeElement === document.querySelector('#view-~a .view-lines')" (views:id v)))))

(test "a character typed reaches Tuna once, as a key, from the browser's beforeinput; Backspace and Return stay keys of their own"
  (set-text! "hello\n")
  (test-browser:type! page "ab A")
  (check-equal? "ab Ahello\n" (text))
  (check-equal? '((key "a" "KeyA") (key "b" "KeyB") (key " " "Space") (key "A" "KeyA")) (inputs-of '(key edit select)))
  (test-browser:press! page "DEL")
  (test-browser:press! page "RET")
  (check-equal? "ab\nhello\n" (text))
  (check-equal? '((key "Backspace" "Backspace") (key "Enter" "Enter")) (inputs-of '(key edit select))))

(test "a dictated token of one code point, with no key press, is an edit"
  (set-text! "hello\n")
  (cdp! "Input.insertText" '("text" . "x"))
  (wait-for-text "xhello\n")
  (cdp! "Input.insertText" '("text" . " "))
  (wait-for-text "x hello\n")
  (check-equal? '((edit "x" #(#("t1" 0) #("t1" 0))) (edit " " #(#("t2" 0) #("t2" 0)))) (inputs-of '(key edit select))))

(test "the selection a screen sets is the primary cursor and its region, and the page tells none of it back"
  (set-text! "hello world\n")
  (views:set-cursor! (car (views:cursors v)) 7 3)
  (settle!)
  (check-equal? "llo " (evaluate "document.getSelection().toString()"))
  (check-equal? '() (inputs-of '(key edit select))))

;; The page marks a range once it has heard of it, which a frame has let
;; it.
(define (caret-coloured?)
  (evaluate (string-append
              "(async () => { await new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done)));"
              " return getComputedStyle(document.querySelector('.view-lines[contenteditable=\"true\"]')).caretColor !== 'rgba(0, 0, 0, 0)'; })()")))

(test "the browser's caret has a colour only while its selection is a range, and a screen leaves it"
  (set-text! "hello world\n")
  (check-equal? #f (caret-coloured?))
  (evaluate "(() => { const t = document.querySelector('.view-lines[contenteditable=\"true\"] .line').firstChild; document.getSelection().setBaseAndExtent(t, 1, t, 4); return true; })()")
  (test-runner:wait-until (lambda () (equal? '(5 2) (list (point) (views:mark v)))))
  (settle!)
  (check-equal? #t (caret-coloured?))
  (buffers:replace! b 12 12 "!")
  (settle!)
  (check-equal? #t (caret-coloured?))
  (evaluate "(document.getSelection().collapseToEnd(), true)")
  (test-runner:wait-until (lambda () (not (views:mark v))))
  (settle!)
  (check-equal? #f (caret-coloured?))
  (posted!))

(test "a selection moved with no key is told as a select of its two ends, and moves point and mark"
  (set-text! "hello world\n")
  (evaluate
    (string-append
      "(() => { const t = document.querySelector('.view-lines[contenteditable=\"true\"] .line').firstChild;"
      " document.getSelection().setBaseAndExtent(t, 1, t, 4); return true; })()"))
  (test-runner:wait-until (lambda () (eqv? 5 (point))))
  (settle!)
  (check-equal? '(5 2) (list (point) (views:mark v)))
  (check-equal? '((select #("t2" 0) #("t5" 0))) (inputs-of '(key edit select))))

(test "a key pressed before the page has heard that the selection moved is told after the selection, and acts where it went"
  (set-text! "hello world\n")
  (evaluate
    (string-append
      "(() => { const t = document.querySelector('.view-lines[contenteditable=\"true\"] .line').firstChild;"
      " document.getSelection().setBaseAndExtent(t, 4, t, 4);"
      " t.parentElement.closest('.view-lines').dispatchEvent(new KeyboardEvent('keydown', { key: 'Backspace', code: 'Backspace', bubbles: true, cancelable: true })); return true; })()"))
  (wait-for-text "helo world\n")
  (check-equal? '((select #("t5" 0) #("t5" 0)) (key "Backspace" "Backspace")) (inputs-of '(key edit select))))

(test "a dictated word that replaces the selection the input method made replaces it, once"
  (set-text! "say App\n")
  (evaluate
    (string-append
      "(() => { const t = document.querySelector('.view-lines[contenteditable=\"true\"] .line').firstChild;"
      " document.getSelection().setBaseAndExtent(t, 4, t, 7);"
      " const target = new StaticRange({ startContainer: t, startOffset: 4, endContainer: t, endOffset: 7 });"
      " t.parentElement.dispatchEvent(new InputEvent('beforeinput', { bubbles: true, cancelable: true, inputType: 'insertText',"
      "   data: 'Apple', targetRanges: [target] }));"
      " return true; })()"))
  (wait-for-text "say Apple\n")
  (check-equal? '((edit "Apple" #(#("t5" 0) #("t8" 0)))) (inputs-of '(key edit select))))

(test "autocorrect replaces its range in one edit, undone in one step"
  (set-text! "recieve it\n")
  (evaluate
    (string-append
      "(() => { const t = document.querySelector('.view-lines[contenteditable=\"true\"] .line').firstChild;"
      " const target = new StaticRange({ startContainer: t, startOffset: 0, endContainer: t, endOffset: 7 });"
      " t.parentElement.dispatchEvent(new InputEvent('beforeinput', { bubbles: true, cancelable: true, inputType: 'insertReplacementText',"
      "   data: 'receive', targetRanges: [target] }));"
      " return true; })()"))
  (wait-for-text "receive it\n")
  (check-equal? 8 (point))
  (check-equal? '((edit "receive" #(#("t1" 0) #("t8" 0)))) (inputs-of '(key edit select)))
  (test-browser:press! page "C-/")
  (check-equal? "recieve it\n" (text))
  (check-equal? '("Undo") (said!)))

(test "a composition writes its text once, after screens that came while it went on"
  (set-text! "say \nother\n")
  (views:set-cursor! (car (views:cursors v)) 5 #f)
  (settle!)
  (cdp! "Input.imeSetComposition" '("text" . "App") '("selectionStart" . 3) '("selectionEnd" . 3))
  (buffers:replace! b 6 6 "an")
  (settle!)
  (check-equal? "say App" (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"] .line').textContent"))
  (cdp! "Input.imeSetComposition" '("text" . "Apple") '("selectionStart" . 5) '("selectionEnd" . 5))
  (cdp! "Input.insertText" '("text" . "Apple"))
  (wait-for-text "say Apple\nanother\n")
  (check-equal? '((edit "Apple" #(#("t5" 0) #("t5" 0)))) (inputs-of '(key edit select)))
  (check-equal? "say Apple" (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"] .line').textContent")))

(test "a character composed with a dead key is one key"
  (set-text! "x\n")
  (cdp! "Input.imeSetComposition" '("text" . "´") '("selectionStart" . 1) '("selectionEnd" . 1))
  (cdp! "Input.insertText" '("text" . "é"))
  (wait-for-text "éx\n")
  (check-equal? '((key "é" "")) (inputs-of '(key edit select))))

(test "text a composition wrote before its screen is named by its input: a range over it replaces it, and a key after it runs"
  (set-text! "say \n")
  (views:set-cursor! (car (views:cursors v)) 5 #f)
  (settle!)
  (relay "hold('\"text\":\"App\"')")
  (cdp! "Input.imeSetComposition" '("text" . "App") '("selectionStart" . 3) '("selectionEnd" . 3))
  (cdp! "Input.insertText" '("text" . "App"))
  (test-runner:wait-until (lambda () (= 1 (length (vector->list (relay "bodies()"))))))
  (evaluate
    (string-append
      "(() => { const t = document.querySelector('.view-lines[contenteditable=\"true\"] .line').firstChild;"
      " const replace = (from, to, data) => t.parentElement.dispatchEvent(new InputEvent('beforeinput', { bubbles: true, cancelable: true,"
      "   inputType: 'insertReplacementText', data, targetRanges: [new StaticRange({ startContainer: t, startOffset: from, endContainer: t, endOffset: to })] }));"
      " replace(0, 3, 'Say'); replace(4, 7, 'Apple');"
      " document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: 'x', code: 'KeyX' }));"
      " return true; })()"))
  (check-equal? "Say Applex" (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"] .line').textContent"))
  (relay "hold(null)")
  (check-equal? '() (test-runner:reports-during (lambda () (relay "send(0)") (wait-for-text "Say Applex\n"))))
  (let ([inputs (inputs-of '(key edit select))])
    (check-equal? '((edit "App" #(#("t5" 0) #("t5" 0))) (edit "Say" #(#("t1" 0) #("t4" 0)))) (list-head inputs 2))
    (check-equal? '("Apple" #(0 "App") #(3 "App"))
      (let ([e (list-ref inputs 2)])
        (cons (cadr e) (map (lambda (end) (vector (vector-ref end 1) (vector-ref end 2))) (vector->list (caddr e))))))
    (check-equal? '(key "x" "KeyX") (list-ref inputs 3))))

(test "a mouse press moves point through the keymap, and the page tells no selection"
  (set-text! "hello world\n")
  (test-browser:click! page (test-browser:call (lambda () (car (page-query page ".view-lines[contenteditable=\"true\"] .line")))))
  (settle!)
  (check-equal? '() (inputs-of '(key edit select)))
  (check-equal? #t (fx> (point) 1)))

(test "keys typed fast at the end of a line each bring at most one screen, and the page tells no selection back"
  (set-text! "ab\ncd\nef\n")
  (evaluate "(() => { window.__screens = 0; new MutationObserver(() => window.__screens++).observe(document.querySelector('main#screen'), { attributes: true, attributeFilter: ['data-count'] }); return true; })()")
  (views:set-cursor! (car (views:cursors v)) 3 #f)
  (settle!)
  (evaluate "(() => { window.__screens = 0; return true; })()")
  (test-browser:press! page "<right>")
  (test-browser:press! page "<right>")
  (test-browser:press! page "<right>")
  (check-equal? 6 (point))
  (check-equal? #t (<= (evaluate "window.__screens") 3))
  (check-equal? '((key "ArrowRight" "ArrowRight") (key "ArrowRight" "ArrowRight") (key "ArrowRight" "ArrowRight"))
    (inputs-of '(key edit select))))

(test "text a phone writes before the page has the screen of another buffer is refused, told, and in neither buffer, and keys behind it do not run; keys alone go to the buffer shown"
  (define (before-its-screen! type!)
    (let ([other (buffers:make (buffers:free-name "other") "other\n")])
      (set-text! "hello\n")
      (said!)
      (relay "holdStream()")
      (layout:switch-to-buffer other)
      (type!)
      (test-runner:wait-until (lambda () (evaluate "window.__relay.log.some((body) => body.startsWith('{\"event\"'))")))
      (relay "sendStream()")
      (test-runner:wait-until (lambda () (equal? "other" (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"]').textContent.slice(-5)"))))
      (settle!)
      (let ([found (list (text) (document:text (buffers:document other)))])
        (layout:switch-to-buffer b)
        (settle!)
        (posted!)
        found)))
  (define (phone!) (cdp! "Input.insertText" '("text" . "swiped ")))
  (define (keys!) (test-browser:call (lambda () (page-type! page "xy"))))
  (let ([reports (test-runner:reports-during
                   (lambda ()
                     (check-equal? '("hello\n" "other\n") (before-its-screen! phone!))
                     (check-equal? '("hello\n" "other\n") (before-its-screen! (lambda () (phone!) (keys!))))
                     ;; Inputs left out are told once a later one runs.
                     (check-equal? '("hello\n" "xyother\n") (before-its-screen! keys!)))
                   3)])
    (check-equal? '("it names a view that no longer shows that text" "it names a view that no longer shows that text"
                    "~a more ~a typed before that showed ~a not run")
      (map condition-message reports))))

(define (draw-labelled node view) (haml (:span (:b "/") (views:draw-children view node))))
(buffers:define-kind labelled (inline) (draw draw-labelled))

(test "a caret the browser puts in text no position names, as a drawn icon's, is told as no selection, and the next key runs at point"
  (layout:switch-to-buffer
    (buffers:make (buffers:free-name "labelled")
      (views-test/own:page '() (views-test/own:plain '() "one " (labelled '() "two") " three\n"))))
  (settle!)
  (let ([page-buffer (views:buffer v)])
    (test-browser:press! page "C-a C-f C-f")
    (settle!)
    (posted!)
    (evaluate "(() => { const t = document.querySelector('.view-lines[contenteditable=\"true\"] b').firstChild; document.getSelection().setBaseAndExtent(t, 0, t, 0); return new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() => done(true)))); })()")
    (test-browser:press! page "DEL")
    (settle!)
    (check-equal? '((key "Backspace" "Backspace")) (inputs-of '(key edit select)))
    (check-equal? "oe two three\n" (document:text (buffers:document page-buffer))))
  (layout:switch-to-buffer b)
  (settle!))

(test "a split leaves one view edited natively, the selected one"
  (set-text! "hello\n")
  (test-browser:press! page "C-x 2")
  (settle!)
  (check-equal? 1 (evaluate "document.querySelectorAll('[contenteditable=\"true\"]').length"))
  (check-equal? (number->string (views:id (layout:selected-view)))
    (evaluate "document.querySelector('[contenteditable=\"true\"]').closest('tuna-scroller').dataset.view"))
  (test-browser:press! page "C-x o")
  (settle!)
  (check-equal? (number->string (views:id (layout:selected-view)))
    (evaluate "document.querySelector('[contenteditable=\"true\"]').closest('tuna-scroller').dataset.view"))
  (test-browser:press! page "C-x o")
  (test-browser:press! page "C-x 1")
  (settle!))

(test "a view reading keys for a search takes them as keys alone"
  (set-text! "hello world\n")
  (test-browser:press! page "C-s")
  (settle!)
  (check-equal? "keys" (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"]')?.dataset.input ?? null"))
  (check-equal? "off" (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"]')?.getAttribute('autocorrect') ?? null"))
  (test-browser:press! page "C-g")
  (settle!)
  (posted!))

;; Chromium's synthesized taps bring no click to a page headless, so the
;; press is dispatched as a touch brings it: a pointer down, then the
;; mouse down that follows for a page that takes no touch itself.
(define (press-as! pointer-type)
  (evaluate
    (format
      (string-append
        "(() => { const line = document.querySelector('.view-lines[contenteditable=\"true\"] .line');"
        " const r = line.getBoundingClientRect(); const at = { bubbles: true, cancelable: true, composed: true, clientX: r.left + 12, clientY: (r.top + r.bottom) / 2, button: 0, buttons: 1 };"
        " line.dispatchEvent(new PointerEvent('pointerdown', { ...at, pointerType: '~a' }));"
        " const taken = !line.dispatchEvent(new MouseEvent('mousedown', at));"
        " line.dispatchEvent(new PointerEvent('pointerup', { ...at, buttons: 0, pointerType: '~a' }));"
        " line.dispatchEvent(new MouseEvent('mouseup', { ...at, buttons: 0 }));"
        " return taken; })()")
      pointer-type pointer-type)))

(test "a touch on text is the browser's to place the caret, and the page takes no press of it; a mouse press stays a press"
  (set-text! "hello world\n")
  (check-equal? #f (press-as! "touch"))
  (settle!)
  (check-equal? '() (inputs-of '(key edit select pointer)))
  (check-equal? #t (press-as! "mouse"))
  (settle!)
  (check-equal? '((pointer) (pointer)) (inputs-of '(key edit select pointer))))

;; Whether the text had the focus before a touch beside it, with none
;; left to it, and at once after.
(define (touch-beside!)
  (evaluate
    (string-append
      "(() => { const lines = document.querySelector('.view-lines[contenteditable=\"true\"]'); lines.blur();"
      " const was = document.activeElement === lines; const box = lines.parentElement, r = box.getBoundingClientRect();"
      " const at = { bubbles: true, cancelable: true, clientX: r.left + 12, clientY: r.bottom - 12, button: 0, buttons: 1 };"
      " box.dispatchEvent(new PointerEvent('pointerdown', { ...at, pointerType: 'touch' })); box.dispatchEvent(new MouseEvent('mousedown', at));"
      " const now = document.activeElement === lines; box.dispatchEvent(new MouseEvent('mouseup', { ...at, buttons: 0 })); return [was, now]; })()")))

(test "a touch beside the text gives the text the focus at once, which a phone needs to open its keyboard"
  (set-text! "hello world\n")
  (check-equal? '#(#f #t) (touch-beside!))
  (settle!)
  (posted!))

(define (lines n) (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota n))))

(define view-js (format "document.getElementById('view-~a')" (views:id v)))

(define (first-line-held?) (evaluate (format "~a.querySelector('[data-tuna-at=\"t1\"]') !== null" view-js)))

(test "where point is in no row the page holds, the page shows no selection, and a character typed goes from its key press"
  (options:set! views:hand-scroll-moves-point #f)
  (set-text! (lines 3000))
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (evaluate (format "(() => { const box = scrollBox(~a); box.scrollTop = box.scrollHeight; return true; })()" view-js))
  (test-runner:wait-until (lambda () (not (first-line-held?))))
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (settle!)
  (check-equal? 0 (evaluate "document.getSelection().rangeCount"))
  (posted!)
  (test-browser:type! page "q")
  (check-equal? '((key "q" "KeyQ")) (inputs-of '(key edit select)))
  (check-equal? "qline 1" (substring (text) 0 7))
  (options:set! views:hand-scroll-moves-point #t))

(test "a region whose mark is in no row the page holds shows from the edge of the rows held, and the end not moved is told as the mark"
  (set-text! (lines 3000))
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (let ([far (document:line-start (buffers:document b) 2900)])
    (views:set-cursor! (car (views:cursors v)) far 1)
    (settle!)
    (evaluate (format "window.__settled(~a)" (views:id v)))
    (settle!)
    (check-equal? #f (first-line-held?))
    (check-equal? #t (evaluate "!document.getSelection().isCollapsed"))
    (posted!)
    (evaluate
      (string-append
        "(() => { const s = document.getSelection(); const t = s.focusNode.nodeType === Node.TEXT_NODE ? s.focusNode : s.focusNode.firstChild;"
        " s.setBaseAndExtent(s.anchorNode, s.anchorOffset, t, 2); return true; })()"))
    (test-runner:wait-until (lambda () (eqv? (+ far 2) (point))))
    (settle!)
    (check-equal? (list (+ far 2) 1) (list (point) (views:mark v)))
    (check-equal? '(#("t1" 0)) (map cadr (inputs-of '(select))))))

;; Point far above the rows held, so the page has no selection to show.
(define (scroll-from-point!)
  (options:set! views:hand-scroll-moves-point #f)
  (set-text! (lines 3000))
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (evaluate (format "(() => { const box = scrollBox(~a); box.scrollTop = box.scrollHeight; return true; })()" view-js))
  (test-runner:wait-until (lambda () (not (first-line-held?))))
  (evaluate (format "window.__settled(~a)" (views:id v)))
  (settle!)
  (check-equal? 0 (evaluate "document.getSelection().rangeCount"))
  (posted!))

(test "a focus the page gives the text itself, with point out of the rows held, is told as no move of the cursor"
  (scroll-from-point!)
  (check-equal? '#(#f #t) (touch-beside!))
  (evaluate "new Promise((done) => setTimeout(done, 200, true))")
  (settle!)
  (check-equal? '() (inputs-of '(edit select)))
  (options:set! views:hand-scroll-moves-point #t))
