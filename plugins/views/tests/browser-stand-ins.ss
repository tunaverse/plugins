#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (options) (commands) (keys) (tables) (views) (layout) (buffers) (document) (editing)
        (web-test relay) (views-test previews) (views-test settled))

(define page (test-browser:open (page-options [width 900] [height 600]) views-test/previews:script))

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (buffers:make "*pairs*" ""))
(layout:switch-to-buffer b)
(define v (layout:selected-view))

(define (put! text point)
  (let ([p (views:point v)])
    (buffers:insert! b p text)
    (views:set-point! v (+ p point))))

;; Each does what the command it stands in for does, but at a bracket or
;; a digit, or a line's end, where it does something of its own.
(commands:define-command (pair-insert)
  "Types a character, and closes a bracket it opens."
  (let ([c (string (keys:typed-char))])
    (cond
      [(string=? c "(") (put! "()" 1)]
      [(string=? c "9") (put! "nine" 4)]
      [else (put! c 1)])))
(commands:define-command (pair-erase)
  "Deletes the character before point, or moves over a bracket."
  (let* ([p (views:point v)] [c (and (> p 1) (buffers:text-between (buffers:document b) (- p 1) p))])
    (cond
      [(not c) (void)]
      [(member c '("(" ")")) (views:set-point! v (- p 1))]
      [else (buffers:replace! b (- p 1) p "")])))
(commands:define-command (pair-newline) "Breaks the line with a mark." (put! "\n> " 3))
(commands:define-command (pair-down) "Moves a line down." (editing:next-line 1))

(for-each (lambda (from to) (keys:remap! keys:global from to))
  (list editing:self-insert editing:delete-backward-char editing:newline editing:next-line)
  (list pair-insert pair-erase pair-newline pair-down))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/previews:wait-for-inputs! page v)
  (test-browser:wait-for-applied page))

(define (with-cursor text point) (string-append (substring text 0 (- point 1)) "|" (substring text (- point 1) (string-length text))))

(define (in-tuna)
  (let ([doc (buffers:document b)])
    (with-cursor (document:text doc 1 (- (document:length doc) 1)) (views:point v))))

(define (on-page)
  (let ([seen (evaluate
                (string-append
                  "import('views-layer').then((m) => { const host = document.querySelector('.view-lines[contenteditable=\"true\"]');"
                  " return [[...host.querySelectorAll('.line')].map((l) => l.textContent).join('\\n'), m.displayed(host.parentElement)?.cursor?.point ?? null]; })"))])
    (with-cursor (vector-ref seen 0) (let ([p (vector-ref seen 1)]) (if (number? p) p (views:point v))))))

(define (show! marked)
  (let ([at (let loop ([i 0]) (if (char=? (string-ref marked i) #\|) i (loop (+ i 1))))])
    (buffers:replace! b 1 (- (document:length (buffers:document b)) 1)
      (string-append (substring marked 0 at) (substring marked (+ at 1) (string-length marked))))
    (views:set-cursor! (car (views:cursors v)) (+ at 1) #f)
    (settle!)))

(define (release!)
  (evaluate "window.__relay.hold(null)")
  (let loop ()
    (when (> (evaluate "window.__relay.held.length") 0)
      (evaluate "window.__relay.send(0)")
      (loop)))
  (settle!))

(define (check! marked keys early after)
  (show! marked)
  (evaluate "window.__relay.hold('^.\"event\"')")
  (for-each (lambda (k) (test-browser:call (lambda () (page-press! page k)))) keys)
  (let ([shown (on-page)])
    (release!)
    (check-equal? (list marked keys early after after) (list marked keys shown (in-tuna) (on-page)))))

(test "what a command put in the place of typing, DEL or RET does shows at once as what they do, and as it is once Tuna has run it"
  (check! "a|b" '("x" " " ".") "ax .|b" "ax .|b")
  (check! "a|" '("(") "a(|" "a(|)")
  (check! "a|" '("9") "a9|" "anine|")
  (check! "ab 1|" '("Backspace" "Backspace" "Backspace") "a|" "a|")
  (check! "(a)|" '("Backspace") "(a|" "(a|)")
  (check! "ab|" '("Enter") "ab\n|" "ab\n> |")
  (check! "a|b\ncd" '("ArrowDown") "ab\nc|d" "ab\nc|d"))

(test "keys typed after a wrong guess go where Tuna puts them, with the page's text and cursor its own at the end"
  (check! "|" '("(" "a" "9" "b" "Enter" "c") "(a9b\nc|" "(anineb\n> c|)")
  (check! "(x)|" '("Backspace" "Backspace" "y") "(y|" "(y|)"))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
