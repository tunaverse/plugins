(import (tuna) (hooks) (tables) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (native) (buffers) (document) (layout) (views) (editing) (keys) (commands))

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

(define b (buffers:make (buffers:free-name "app-keys") "\n"))
(layout:switch-to-buffer b)
(define v (layout:selected-view))

(define (text) (document:text (buffers:document b)))

(tables:define-table noted "Keys that note they were typed.")
(hooks:add! keys:find-keymaps (lambda (client posn) (list noted)) -200)

(define ran '())
(commands:define-command (note-keys) "Keeps the keys that ran it." (set! ran (cons (keys:command-keys) ran)))
(for-each (lambda (k) (keys:bind! noted k note-keys))
  '("C-w" "C-SPC" "C-RET" "C-DEL" "C-<delete>" "M-<" "M-x" "s-e" "C-M-e" "C-é" "ESC" "<left>" "C-<left>" "C-x C-s" "C-x s" "TAB"))

(define (reset!)
  (say! "{ type: 'modifiers', held: [] }")
  (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) "")
  (test-browser:wait-for-applied page)
  (used!)
  (set! ran '()))

;; The keys that ran, the text, and which presses the app was told are used.
(define (after! . did)
  (test-browser:wait-for-applied page)
  (list (reverse ran) (text) (used!)))

(define (used-press) (format "[~a]" presses))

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
  (check-equal? '(("ESC" "<left>" "M-x" "TAB") "(\n" "[]") (after!)))

(test "a held modifier takes the next key however the character arrives, once, and the character is not typed"
  (for-each
    (lambda (arrive)
      (reset!)
      (hold! "control")
      (arrive "w")
      (check-equal? (list '("C-w") "\n" (used-press)) (after!))
      (arrive "w")
      (check-equal? '(("C-w") "w\n" "[]") (after!)))
    (list type! insert! compose! replace!)))

(test "a word after a held modifier goes in as text and lets it go"
  (for-each
    (lambda (arrive)
      (reset!)
      (hold! "control")
      (arrive "word")
      (check-equal? (list '() "word\n" (used-press)) (after!)))
    (list insert! compose! replace!)))

(test "keys that are no characters take a held modifier"
  (reset!)
  (hold! "control")
  (test-browser:press! page "DEL")
  (hold! "control")
  (test-browser:press! page "RET")
  (hold! "control")
  (press! "ArrowLeft")
  (check-equal? '("C-DEL" "C-RET" "C-<left>") (car (after!))))

(test "a space, a letter with an accent and a shifted sign take one"
  (reset!)
  (hold! "control")
  (type! " ")
  (hold! "control")
  (insert! "é")
  (hold! "alt")
  (test-browser:press! page "<")
  (check-equal? (list '("C-SPC" "C-é" "M-<") "\n") (list-head (after!) 2)))

(test "more than one may be held, and Command is super"
  (reset!)
  (hold! "control" "alt")
  (type! "e")
  (hold! "super")
  (type! "e")
  (check-equal? '("C-M-e" "s-e") (car (after!))))

(test "each key of a sequence takes its own modifier"
  (reset!)
  (hold! "control")
  (type! "x")
  (hold! "control")
  (type! "s")
  (hold! "control")
  (type! "xs")
  (check-equal? '(("C-x C-s" "C-x s") "\n") (list-head (after!) 2)))

(test "a locked modifier stays, through a word too, until the app lets it go"
  (reset!)
  (lock! "control")
  (type! "ww")
  (insert! "word")
  (type! "w")
  (check-equal? '(("C-w" "C-w" "C-w") "word\n" "[]") (after!))
  (say! "{ type: 'modifiers', held: [] }")
  (type! "w")
  (check-equal? "wordw\n" (cadr (after!))))

(test "a press already used is not held again by what the app said before it heard so"
  (reset!)
  (hold! "control")
  (type! "w")
  (say! (format "{ type: 'modifiers', held: [{ name: 'control', press: ~a, locked: false }, { name: 'alt', press: ~a, locked: false }] }" presses (+ presses 1)))
  (set! presses (+ presses 1))
  (type! "x")
  (check-equal? '(("C-w" "M-x") "\n") (list-head (after!) 2)))
