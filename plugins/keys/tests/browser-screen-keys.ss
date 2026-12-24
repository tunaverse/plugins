#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (haml) (tables) (hooks) (ui) (buffers) (document) (layout) (views) (editing) (keys) (commands))

(define page (test-browser:open (page-options)))
(test-browser:emulate-touch! page)

(define (cdp! method . params)
  (test-browser:call (lambda () (cdp-call (page-session page) method params))))

(define (evaluate expression)
  (define (field alist name) (cdr (assoc name alist)))
  (field (field (cdp! "Runtime.evaluate" (cons "expression" expression) (cons "returnByValue" #t) (cons "awaitPromise" #t)) "result") "value"))

(define drawn '("C-" "M-" "s-" "ESC" "TAB" "<left>" "(" "C-x C-s"))
(tables:set! layout:below-screen 'test-keys (lambda (client) (haml (:div (map ui:key drawn)))))
(define (draw! names)
  (set! drawn names)
  (test-browser:wait-for-applied page))
(define all-drawn drawn)
(draw! all-drawn)

(define b (buffers:make (buffers:free-name "screen-keys") ""))
(layout:switch-to-buffer b)
(define (text) (document:text (buffers:document b)))

(define (selector name) (format "[data-key=\"~a\"]" name))
(define (centre selector)
  (define (coordinate axis size)
    (evaluate (format "(() => { const r = document.querySelector('~a').getBoundingClientRect(); return r.~a + r.~a / 2 })()" selector axis size)))
  (make-point (coordinate "x" "width") (coordinate "y" "height")))
(define (on name) (centre (selector name)))
(define (tap! . names)
  (for-each (lambda (name)
              (test-browser:touch-down! page 1 (on name))
              (test-browser:touch-up! page 1))
            names))
(define (looks name)
  (evaluate (format "(() => { const el = document.querySelector('~a'); return el.getAttribute('aria-pressed') + (el.hasAttribute('data-key-locked') ? ' locked' : '') })()" (selector name))))
(define (wait! ms) (evaluate (format "new Promise((done) => setTimeout(done, ~a, 0))" ms)))

(tables:define-table noted "Keys that note they were typed.")
(hooks:add! keys:find-keymaps (lambda (client posn) (list noted)) -200)

(define ran '())
(define found '())
(commands:define-command (note-keys)
  "Keeps the keys that ran it, and the text there was."
  (set! ran (cons (keys:command-keys) ran))
  (set! found (cons (text) found)))
(for-each (lambda (k) (keys:bind! noted k note-keys))
  '("C-w" "C-SPC" "C-RET" "C-DEL" "M-<" "M-x" "s-e" "C-M-e" "C-é" "ESC" "<left>" "C-<left>" "C-(" "C-x C-s" "C-x s" "TAB"))

(define (reset!)
  (draw! '())
  (draw! all-drawn)
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) "")
  (test-browser:wait-for-applied page)
  (set! ran '())
  (set! found '()))

;; Text a browser inserts may reach Tuna after the call that inserted it
;; has answered.
(define (check-after keys s)
  (test-runner:wait-until (lambda () (and (equal? s (text)) (= (length keys) (length ran)))) (lambda () (list (reverse ran) (text))))
  (test-browser:wait-for-applied page)
  (check-equal? keys (reverse ran))
  (check-equal? s (text)))

(define (type! s) (test-browser:type! page s))
(define (insert! s) (cdp! "Input.insertText" (cons "text" s)))
(define (compose! s)
  (cdp! "Input.imeSetComposition" (cons "text" s) (cons "selectionStart" (string-length s)) (cons "selectionEnd" (string-length s)))
  (insert! s))
(define (replace! s)
  (evaluate (format "document.activeElement.dispatchEvent(new InputEvent('beforeinput', { inputType: 'insertReplacementText', data: '~a', bubbles: true, cancelable: true })), 0" s)))
(define (send-event! constructor type fields)
  (evaluate (format "document.activeElement.dispatchEvent(new ~a('~a', { bubbles: true, cancelable: true, ~a })), 0" constructor type fields)))
(define (type-emoji! s)
  (send-event! "KeyboardEvent" "keydown" (format "key: '~a', code: ''" s))
  (send-event! "InputEvent" "beforeinput" (format "inputType: 'insertText', data: '~a'" s))
  (send-event! "KeyboardEvent" "keyup" (format "key: '~a', code: ''" s)))

;; As a terminal's view, or any after C-x, where text comes as keys.
(define (take-keys!)
  (evaluate "document.querySelector('.view-lines[contenteditable=\"true\"]').setAttribute('data-input', 'keys'), 0"))

(test "a tap types the key, and each key of a sequence, and the text keeps the focus"
  (reset!)
  (tap! "ESC" "<left>" "TAB" "(" "C-x C-s")
  (check-after '("ESC" "<left>" "TAB" "C-x C-s") "(")
  (check (evaluate "document.activeElement.isContentEditable")))

(test "a modifier tapped goes on the next key however its character arrives, once, and the character is not typed"
  (for-each
    (lambda (arrive)
      (reset!)
      (tap! "C-")
      (check-equal? "true" (looks "C-"))
      (arrive "w")
      (check-after '("C-w") "")
      (check-equal? "false" (looks "C-"))
      (arrive "w")
      (check-after '("C-w") "w"))
    (list type! insert! compose! replace!)))

(test "it goes on another key of the screen's, on keys that are no characters, on a space and on a letter with an accent"
  (reset!)
  (tap! "C-" "<left>" "<left>" "C-" "(" "C-")
  (test-browser:press! page "DEL")
  (tap! "C-")
  (test-browser:press! page "RET")
  (tap! "C-")
  (type! " ")
  (tap! "C-")
  (insert! "é")
  (tap! "M-")
  (test-browser:press! page "<")
  (check-after '("C-<left>" "<left>" "C-(" "C-DEL" "C-RET" "C-SPC" "C-é" "M-<") ""))

(test "modifiers add up, and each key of a sequence takes its own"
  (reset!)
  (tap! "C-" "M-")
  (type! "e")
  (tap! "s-")
  (type! "e")
  (tap! "C-")
  (type! "x")
  (tap! "C-")
  (type! "s")
  (tap! "C-")
  (type! "xs")
  (check-after '("C-M-e" "s-e" "C-x C-s" "C-x s") ""))

(test "a second tap lets it go, a quick one locks it, and the next tap lets that go"
  (reset!)
  (tap! "C-")
  (wait! 400)
  (tap! "C-")
  (check-equal? "false" (looks "C-"))
  (type! "w")
  (check-after '() "w")
  (tap! "C-")
  (wait! 400)
  (tap! "M-" "C-")
  (check-equal? '("false" "true") (list (looks "C-") (looks "M-")))
  (wait! 400)
  (tap! "M-" "C-" "C-")
  (check-equal? "true locked" (looks "C-"))
  (type! "ww")
  (tap! "C-")
  (type! "w")
  (check-after '("C-w" "C-w") "ww"))

(test "held by a finger it goes on every key until the finger is up, on a second finger's too"
  (reset!)
  (test-browser:touch-down! page 1 (on "C-"))
  (check-equal? "true" (looks "C-"))
  (type! "w")
  (test-browser:touch-down! page 2 (on "<left>"))
  (test-browser:touch-up! page 2)
  (type! "w")
  (test-browser:touch-up! page 1)
  (type! "w")
  (check-after '("C-w" "C-<left>" "C-w") "w")
  (check-equal? "false" (looks "C-")))

(test "two keys pressed by fingers that overlap are both typed, and once each"
  (reset!)
  (test-browser:touch-down! page 1 (on "ESC"))
  (test-browser:touch-down! page 2 (on "<left>"))
  (test-browser:touch-up! page 1)
  (test-browser:touch-up! page 2)
  (wait! 100)
  (check-after '("ESC" "<left>") ""))

(test "a finger that leaves its key, or whose key a screen draws as another, types nothing"
  (reset!)
  (test-browser:touch-down! page 1 (on "ESC"))
  (test-browser:touch-move! page 1 (make-point 5 5))
  (test-browser:touch-up! page 1)
  (test-browser:touch-down! page 1 (on "C-"))
  (test-browser:touch-move! page 1 (make-point 5 5))
  (test-browser:touch-up! page 1)
  (check-equal? "false" (looks "C-"))
  (let ([at (on "ESC")])
    (test-browser:touch-down! page 1 at)
    (draw! '("C-" "M-" "s-" "TAB" "ESC"))
    (test-browser:touch-up! page 1))
  (wait! 100)
  (check-after '() ""))

(test "a mouse presses a key once however long it is held on one that does not repeat"
  (reset!)
  (let ([at (on "C-x C-s")])
    (define (mouse! type)
      (cdp! "Input.dispatchMouseEvent" (cons "type" type) (cons "x" (inexact (point-x at))) (cons "y" (inexact (point-y at)))
        (cons "button" "left") (cons "clickCount" 1)))
    (mouse! "mousePressed")
    (wait! 600)
    (mouse! "mouseReleased"))
  (wait! 100)
  (check-after '("C-x C-s") ""))

(test "a word, a space no key typed and an emoji go in as text and let it go, a lock staying"
  (for-each
    (lambda (arrive)
      (reset!)
      (tap! "C-")
      (arrive "word")
      (check-after '() "word")
      (type! "w")
      (check-after '() "wordw"))
    (list insert! compose! replace!))
  (reset!)
  (tap! "C-")
  (insert! " ")
  (insert! "word")
  (check-after '() " word")
  (for-each
    (lambda (arrive)
      (reset!)
      (tap! "C-" "C-")
      (arrive "👍")
      (type! "w")
      (check-after '("C-w") "👍"))
    (list insert! compose! type-emoji!)))

(test "in a view that takes keys a word is plain keys, and a lock stays"
  (for-each
    (lambda (arrive)
      (reset!)
      (take-keys!)
      (tap! "C-" "C-")
      (take-keys!)
      (arrive "wxs")
      (check-after '() "wxs")
      (tap! "<left>")
      (check-after '("C-<left>") "wxs"))
    (list insert! compose! replace!)))

(test "a key or a modifier pressed between a character's keydown and its text comes after the character"
  (reset!)
  (send-event! "KeyboardEvent" "keydown" "key: 'a', code: 'KeyA'")
  (tap! "C-" "<left>")
  (send-event! "InputEvent" "beforeinput" "inputType: 'insertText', data: 'a'")
  (send-event! "KeyboardEvent" "keyup" "key: 'a', code: 'KeyA'")
  (check-after '("C-<left>") "a")
  (check-equal? '("a") found))

(test "a key pressed after a keydown whose text never comes waits for no more than its keyup"
  (reset!)
  (send-event! "KeyboardEvent" "keydown" "key: 'a', code: 'KeyA'")
  (tap! "<left>")
  (send-event! "KeyboardEvent" "keyup" "key: 'a', code: 'KeyA'")
  (check-after '("<left>") ""))

(test "a tap while a character's text is awaited types one key, however long that takes"
  (reset!)
  (send-event! "KeyboardEvent" "keydown" "key: 'a', code: 'KeyA'")
  (tap! "<left>")
  (wait! 900)
  (send-event! "KeyboardEvent" "keyup" "key: 'a', code: 'KeyA'")
  (check-after '("<left>") ""))

(test "a key held repeats with the modifiers it took until the finger is up"
  (reset!)
  (tap! "C-")
  (test-browser:touch-down! page 1 (on "<left>"))
  (test-runner:wait-until (lambda () (>= (length ran) 3)) (lambda () ran))
  (test-browser:touch-up! page 1)
  (test-browser:wait-for-applied page)
  (let ([n (length ran)])
    (wait! 300)
    (test-browser:wait-for-applied page)
    (check-equal? n (length ran)))
  (check (for-all (lambda (k) (equal? k "C-<left>")) ran)))

(test "a sequence held is typed once, and a key drawn away while held stops"
  (reset!)
  (test-browser:touch-down! page 1 (on "C-x C-s"))
  (wait! 700)
  (test-browser:touch-up! page 1)
  (check-after '("C-x C-s") "")
  (test-browser:touch-down! page 1 (on "<left>"))
  (test-runner:wait-until (lambda () (>= (length ran) 3)) (lambda () ran))
  (draw! '("C-" "TAB"))
  (let ([n (length ran)])
    (wait! 300)
    (test-browser:wait-for-applied page)
    (check (<= (length ran) (+ n 1))))
  (test-browser:touch-up! page 1))

(test "an element with a key that ui:key did not draw types it once however long it is pressed"
  (reset!)
  (tables:set! layout:below-screen 'test-plain (lambda (client) (haml (:button ([type "button"] [data-key "<left>"] [title "plain"]) "left"))))
  (test-browser:wait-for-applied page)
  (test-browser:touch-down! page 1 (centre "[title=plain]"))
  (wait! 700)
  (test-browser:touch-up! page 1)
  (check-after '("<left>") "")
  (tables:remove! layout:below-screen 'test-plain))

(test "a held modifier shows on its own key when the keys move, and goes with its key"
  (reset!)
  (tap! "C-" "C-")
  (draw! '("TAB" "M-" "C-"))
  (check-equal? '("false" "true locked") (list (looks "M-") (looks "C-")))
  (type! "w")
  (check-after '("C-w") "")
  (draw! '("TAB" "M-"))
  (type! "w")
  (check-after '("C-w") "w")
  (draw! all-drawn)
  (check-equal? "false" (looks "C-")))

(test "a click no finger made, as a screen reader's, presses and holds too"
  (reset!)
  (evaluate (format "document.querySelector('~a').click(), 0" (selector "C-")))
  (check-equal? "true" (looks "C-"))
  (evaluate (format "document.querySelector('~a').click(), 0" (selector "<left>")))
  (check-after '("C-<left>") ""))

(define stopped? #f)
(commands:define-command (busy) "Runs until it is stopped."
  (guard (c [(cancelled? c) (set! stopped? #t) (raise c)])
    (let loop () (loop))))
(keys:bind! noted "<f5>" busy)

;; The page acts by itself, since the test waits on the busy main thread.
(define (stops? act)
  (set! stopped? #f)
  (evaluate
    (string-append
      "globalThis.keydown = (key) => document.activeElement.dispatchEvent(new KeyboardEvent('keydown', { key, code: '', bubbles: true, cancelable: true }));"
      "setTimeout(() => {" act "}, 500); keydown('F5'); 0"))
  (test-runner:wait-until (lambda () stopped?))
  #t)

(test "esc, and ctrl then g, stop a command that is running"
  (reset!)
  (check (stops? (format "document.querySelector('~a').click()" (selector "ESC"))))
  (check (stops? (format "document.querySelector('~a').click(); keydown('g')" (selector "C-")))))
