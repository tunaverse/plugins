#!tuna
(import (tuna) (hooks) (tables) (options) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (native) (buffers) (document) (layout) (views) (editing) (keys) (commands)
        (views-test box) (views-test settled))

(define app
  "window.tunaApp = Object.assign(new EventTarget(), {
     heard: [],
     postMessage(text) { this.heard.push(JSON.parse(text)); },
     say(message) { this.dispatchEvent(new MessageEvent('message', { data: JSON.stringify(message) })); },
   });")

(define page (test-browser:open (page-options) app))

(define (cdp! method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method params))))

(define (evaluate expression)
  (define (field alist name) (cdr (assoc name alist)))
  (field (field (cdp! "Runtime.evaluate" (cons "expression" expression) (cons "returnByValue" #t)) "result") "value"))

(define (say! message) (evaluate (format "window.tunaApp.say(~a), 0" message)))

(define (press! key . modifiers)
  (say! (format "{ type: 'key', key: '~a', modifiers: [~{'~a'~^, ~}] }" key modifiers)))

;; What an app says of a modifier it has not heard is used.
(define presses 0)
(define (hold! . modifiers)
  (say! (format "{ type: 'modifiers', held: [~{~a~^, ~}] }"
          (map (lambda (m)
                 (set! presses (+ presses 1))
                 (format "{ name: '~a', press: ~a, locked: false }" m presses))
               modifiers))))
(define (lock! modifier)
  (set! presses (+ presses 1))
  (say! (format "{ type: 'modifiers', held: [{ name: '~a', press: ~a, locked: true }] }" modifier presses)))

(define (used!) (evaluate "JSON.stringify(window.tunaApp.heard.splice(0).filter((m) => m.type === 'modifiers-used').map((m) => m.press))"))

(define b (buffers:make (buffers:free-name "app-keys") ""))
(layout:switch-to-buffer b)
(define v (layout:selected-view))

(define (text) (document:text (buffers:document b)))

(tables:define-table noted "Keys that note they were typed.")
(hooks:add! keys:find-keymaps (lambda (client posn) (list noted)) -200)

(define ran '())
;; The text each of them found.
(define found '())
(commands:define-command (note-keys)
  "Keeps the keys that ran it, and the text there was."
  (set! ran (cons (keys:command-keys) ran))
  (set! found (cons (text) found)))
(for-each (lambda (k) (keys:bind! noted k note-keys))
  '("C-w" "C-SPC" "C-RET" "C-DEL" "C-<delete>" "M-<" "M-x" "s-e" "C-M-e" "C-é" "ESC" "<left>" "C-<left>" "C-x C-s" "C-x s" "TAB"))

(define (reset!)
  (say! "{ type: 'modifiers', held: [] }")
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) "")
  (test-browser:wait-for-applied page)
  (used!)
  (set! ran '())
  (set! found '()))

;; Text a browser inserts may reach Tuna after the call that inserted it
;; has answered.
(define (check-after keys s used)
  (test-runner:wait-until (lambda () (and (equal? s (text)) (= (length keys) (length ran)))) (lambda () (list (reverse ran) (text))))
  (test-browser:wait-for-applied page)
  (check-equal? keys (reverse ran))
  (check-equal? s (text))
  (check-equal? (format "[~{~a~^,~}]" used) (used!)))

(define (type! s) (test-browser:type! page s))
(define (insert! s) (cdp! "Input.insertText" (cons "text" s)))
(define (compose! s)
  (cdp! "Input.imeSetComposition" (cons "text" s) (cons "selectionStart" (string-length s)) (cons "selectionEnd" (string-length s)))
  (insert! s))
(define (replace! s)
  (evaluate (format "document.activeElement.dispatchEvent(new InputEvent('beforeinput', { inputType: 'insertReplacementText', data: '~a', bubbles: true, cancelable: true })), 0" s)))

(test "a key of the app's is the key a keyboard would send"
  (reset!)
  (press! "Escape")
  (press! "ArrowLeft")
  (press! "x" "alt")
  (press! "Tab")
  (press! "(")
  (check-after '("ESC" "<left>" "M-x" "TAB") "(" '()))

(test "a held modifier takes the next key however the character arrives, once, and the character is not typed"
  (for-each
    (lambda (arrive)
      (reset!)
      (hold! "control")
      (arrive "w")
      (check-after '("C-w") "" (list presses))
      (arrive "w")
      (check-after '("C-w") "w" '()))
    (list type! insert! compose! replace!)))

(test "a word after a held modifier goes in as text and lets it go"
  (for-each
    (lambda (arrive)
      (reset!)
      (hold! "control")
      (arrive "word")
      (check-after '() "word" (list presses)))
    (list insert! compose! replace!)))

(test "the space an iPhone puts before a swiped word is no key"
  (reset!)
  (hold! "control")
  (insert! " ")
  (insert! "word")
  (check-after '() " word" (list presses)))

;; As Safari on an iPhone sends a character: its text only after the
;; keydown has been answered.
(define (send-event! constructor type fields)
  (evaluate (format "document.activeElement.dispatchEvent(new ~a('~a', { bubbles: true, cancelable: true, ~a })), 0" constructor type fields)))

(test "an app's key or modifier pressed between a character's keydown and its text comes after the character"
  (reset!)
  (send-event! "KeyboardEvent" "keydown" "key: 'a', code: 'KeyA'")
  (hold! "control")
  (press! "ArrowLeft")
  (send-event! "InputEvent" "beforeinput" "inputType: 'insertText', data: 'a'")
  (send-event! "KeyboardEvent" "keyup" "key: 'a', code: 'KeyA'")
  (check-after '("C-<left>") "a" (list presses))
  (check-equal? '("a") found))

(test "a key pressed after a keydown whose text never comes waits for no more than its keyup"
  (reset!)
  (send-event! "KeyboardEvent" "keydown" "key: 'a', code: 'KeyA'")
  (press! "ArrowLeft")
  (send-event! "KeyboardEvent" "keyup" "key: 'a', code: 'KeyA'")
  (check-after '("<left>") "" '()))

;; As a terminal's view, or any after C-x, where text comes as keys.
(define (take-keys!)
  (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"]').setAttribute('data-input', 'keys'), 0"))

(test "in a view that takes keys, a word is plain keys whatever is held, and a lock stays"
  (for-each
    (lambda (arrive)
      (reset!)
      (take-keys!)
      (lock! "control")
      (arrive "wxs")
      (check-after '() "wxs" (list presses))
      (press! "ArrowLeft")
      (check-after '("C-<left>") "wxs" (list presses)))
    (list insert! compose! replace!)))

(test "in a view that takes keys, a swiped word with the iPhone's space before it is plain keys"
  (reset!)
  (take-keys!)
  (hold! "control")
  (insert! " ")
  (take-keys!)
  (insert! "wxs")
  (check-after '() " wxs" (list presses)))

(define (type-emoji! s)
  (send-event! "KeyboardEvent" "keydown" (format "key: '~a', code: ''" s))
  (send-event! "InputEvent" "beforeinput" (format "inputType: 'insertText', data: '~a'" s))
  (send-event! "KeyboardEvent" "keyup" (format "key: '~a', code: ''" s)))

(test "an emoji is text, whatever is held, and a lock stays"
  (for-each
    (lambda (arrive)
      (reset!)
      (hold! "control")
      (arrive "👍")
      (check-after '() "👍" (list presses))
      (lock! "control")
      (arrive "👍")
      (type! "w")
      (check-after '("C-w") "👍👍" (list presses presses)))
    (list insert! compose! type-emoji!)))

(test "keys that are no characters take a held modifier"
  (reset!)
  (hold! "control")
  (test-browser:press! page "DEL")
  (hold! "control")
  (test-browser:press! page "RET")
  (hold! "control")
  (press! "ArrowLeft")
  (check-after '("C-DEL" "C-RET" "C-<left>") "" (list (- presses 2) (- presses 1) presses)))

(test "a space, a letter with an accent and a shifted sign take one"
  (reset!)
  (hold! "control")
  (type! " ")
  (hold! "control")
  (insert! "é")
  (hold! "alt")
  (test-browser:press! page "<")
  (check-after '("C-SPC" "C-é" "M-<") "" (list (- presses 2) (- presses 1) presses)))

(test "a key that repeats keeps the modifiers it took"
  (reset!)
  (hold! "control")
  (press! "ArrowLeft")
  (say! "{ type: 'key', key: 'ArrowLeft', modifiers: [], repeat: true }")
  (press! "ArrowLeft")
  (check-after '("C-<left>" "C-<left>" "<left>") "" (list presses)))

(test "more than one may be held, and Command is super"
  (reset!)
  (hold! "control" "alt")
  (type! "e")
  (hold! "super")
  (type! "e")
  (check-after '("C-M-e" "s-e") "" (list (- presses 1) presses)))

(test "each key of a sequence takes its own modifier"
  (reset!)
  (hold! "control")
  (type! "x")
  (hold! "control")
  (type! "s")
  (hold! "control")
  (type! "xs")
  (check-after '("C-x C-s" "C-x s") "" (list (- presses 2) (- presses 1) presses)))

(test "a locked modifier stays, through a word too, until the app lets it go"
  (reset!)
  (lock! "control")
  (type! "ww")
  (insert! "word")
  (type! "w")
  (check-after '("C-w" "C-w" "C-w") "word" (list presses presses presses presses))
  (say! "{ type: 'modifiers', held: [] }")
  (type! "w")
  (check-after '("C-w" "C-w" "C-w") "wordw" '()))

(test "a press already used is not held again by what the app said before it heard so"
  (reset!)
  (hold! "control")
  (type! "w")
  (say! (format "{ type: 'modifiers', held: [{ name: 'control', press: ~a, locked: false }, { name: 'alt', press: ~a, locked: false }] }" presses (+ presses 1)))
  (set! presses (+ presses 1))
  (type! "x")
  (check-after '("C-w" "M-x") "" (list (- presses 1) presses)))

(test "asked for the keyboard, the page focuses its text anew before the app's message is done, and the caret stays"
  (reset!)
  (type! "ab")
  (evaluate "window.focused = []; for (const t of ['focusout', 'focusin']) window.addEventListener(t, (e) => focused.push(t)), 0")
  (check-equal? "focusout focusin" (evaluate "window.tunaApp.say({ type: 'open-keyboard' }), focused.join(' ')"))
  (type! "c")
  (check-after '() "abc" '()))

(test "asked for the keyboard with point out of the rows held, the page tells no move of the cursor"
  (views-test/box:install! page)
  (views-test/settled:evaluate page views-test/settled:install-js)
  (options:set! views:hand-scroll-moves-point #f)
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 3000))))
  (views:set-cursor! (car (views:cursors v)) 1 #f)
  (test-browser:wait-for-applied page)
  (let ([element (format "document.getElementById('view-~a')" (views:id v))])
    (views-test/settled:evaluate page (format "window.__settled(~a)" (views:id v)))
    (evaluate (format "(() => { const box = scrollBox(~a); box.scrollTop = box.scrollHeight; return true; })()" element))
    (test-runner:wait-until (lambda () (evaluate (format "~a.querySelector('[data-tuna-at=\"t1\"]') === null && getSelection().rangeCount === 0" element)))))
  (views-test/settled:evaluate page (format "window.__settled(~a)" (views:id v)))
  (say! "{ type: 'open-keyboard' }")
  (check (evaluate "document.activeElement.isContentEditable"))
  ;; The browser tells of the caret it gave only later.
  (views-test/settled:evaluate page "new Promise((done) => setTimeout(done, 200, true))")
  (test-browser:wait-for-applied page)
  (check-equal? 1 (views:point v)))
