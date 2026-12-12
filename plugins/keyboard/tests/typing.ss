(import (tuna) (test) (test-runner) (test-user) (web) (keys) (commands) (options) (tables) (keyboard) (keyboard-us) (keyboard-test))

(define phone (test-user:client))

(keyboard-test:device! phone #t #f 'null)
(keyboard-test:typed!)

;; Text on both sides of point, so the motions and deletions typed have
;; something to act on.
(define (fresh-text!) (test-user:show! (string-append (make-string 40 #\a) " |" (make-string 40 #\b))) (test-user:settle))

(fresh-text!)

(define (tap name t) (keyboard-test:tap! phone name t))

(define (modifier-state name) (keyboard-test:attribute phone name "data-keyboard-modifier"))

(test "a tap types its key at the finger's up, not at its down"
  (keyboard-test:down! phone 1 "q" 0)
  (check-equal? '() (keyboard-test:typed!))
  (keyboard-test:up! phone 1 "q" 60)
  (check-equal? '("q") (keyboard-test:typed!)))

(test "a second finger's down types the first finger's key, so rolled-over keys keep the order pressed"
  (keyboard-test:down! phone 1 "t" 0)
  (keyboard-test:down! phone 2 "h" 40)
  (check-equal? '("t") (keyboard-test:typed!))
  (keyboard-test:up! phone 1 "t" 60)
  (keyboard-test:up! phone 2 "h" 90)
  (check-equal? '("h") (keyboard-test:typed!)))

(test "a finger that slides to a neighbour types the key it lifts from"
  (keyboard-test:down! phone 1 "q" 0)
  (keyboard-test:move! phone 1 "w" 30)
  (keyboard-test:up! phone 1 "w" 60)
  (check-equal? '("w") (keyboard-test:typed!)))

(test "a tap on Ctrl latches it for the next key only, and draws it latched"
  (tap "Control" 0)
  (check-equal? '("latched" "true") (list (modifier-state "Control") (keyboard-test:attribute phone "Control" "aria-pressed")))
  (tap "f" 100)
  (tap "b" 200)
  (check-equal? '("C-f" "b") (keyboard-test:typed!))
  (check-equal? '(#f "false") (list (modifier-state "Control") (keyboard-test:attribute phone "Control" "aria-pressed"))))

(test "a held Ctrl is drawn held before any letter, applies to each key tapped meanwhile, and its up releases it"
  (keyboard-test:down! phone 1 "Control" 0)
  (check-equal? "held" (modifier-state "Control"))
  (keyboard-test:down! phone 2 "f" 100)
  (keyboard-test:up! phone 2 "f" 150)
  (keyboard-test:down! phone 3 "b" 200)
  (keyboard-test:up! phone 3 "b" 250)
  (keyboard-test:up! phone 1 "Control" 900)
  (tap "a" 1000)
  (check-equal? '("C-f" "C-b" "a") (keyboard-test:typed!))
  (check-equal? #f (modifier-state "Control")))

(test "holding a modifier for keyboard:long-press-delay with no other key locks it until its next tap"
  (keyboard-test:down! phone 1 "Meta" 0)
  (keyboard-test:up! phone 1 "Meta" 700)
  (check-equal? "locked" (modifier-state "Meta"))
  (tap "f" 800)
  (tap "b" 900)
  (tap "Meta" 1000)
  (tap "f" 1100)
  (check-equal? '("M-f" "M-b" "f") (keyboard-test:typed!)))

(test "a single tap on Shift gives one capital, drawn as capitals; a double tap locks it"
  (tap "Shift" 0)
  (check-equal? "A" (test-user:element-text (keyboard-test:key-element phone "A")))
  (tap "A" 500)
  (tap "a" 600)
  (tap "Shift" 1000)
  (tap "Shift" 1200)
  (check-equal? "locked" (modifier-state "Shift"))
  (tap "A" 1300)
  (tap "B" 1400)
  (tap "Shift" 1600)
  (tap "c" 1700)
  (check-equal? '("A" "a" "A" "B" "c") (keyboard-test:typed!)))

(test "a latched modifier survives a layer switch, so Meta, ?123, 5 types M-5"
  (tap "Meta" 0)
  (tap "Symbols" 100)
  (tap "5" 200)
  (tap "Letters" 300)
  (tap "x" 400)
  (check-equal? '("M-5" "x") (keyboard-test:typed!)))

(test "a key of a layer Tuna has left is the key at its place in the layer shown, so ?123 then 5 faster than a screen types 5"
  (let ([t-key (keyboard-test:key-id phone "t")])
    (tap "Symbols" 0)
    (keyboard-test:tap! phone t-key 100)
    (check-equal? '("5") (keyboard-test:typed!))
    (tap "Letters" 200)))

(fresh-text!)

(test "a held repeating key repeats from the finger's own times: after the delay, then every interval, and its up adds none"
  (keyboard-test:down! phone 1 "Delete" 0)
  (keyboard-test:hold! phone 1 300)
  (check-equal? '() (keyboard-test:typed!))
  (keyboard-test:hold! phone 1 600)
  (check-equal? '("DEL") (keyboard-test:typed!))
  (keyboard-test:hold! phone 1 730)
  (check-equal? '("DEL" "DEL") (keyboard-test:typed!))
  (keyboard-test:up! phone 1 "Delete" 800)
  (check-equal? '("DEL") (keyboard-test:typed!)))

(test "reports that arrive late repeat late but never past the lift: the count follows the finger's hold time"
  (keyboard-test:down! phone 1 "Delete" 0)
  (keyboard-test:up! phone 1 "Delete" 1000)
  (check-equal? 7 (length (keyboard-test:typed!)))
  (tap "Delete" 2000)
  (check-equal? '("DEL") (keyboard-test:typed!)))

(test "a cancelled touch types nothing"
  (keyboard-test:down! phone 1 "q" 0)
  (keyboard-test:post! phone (cons "action" "cancel") (cons "finger" 1) (cons "t" 50.0))
  (keyboard-test:up! phone 1 "q" 60)
  (check-equal? '() (keyboard-test:typed!)))

(test "a click with no touch before it, as assistive technology makes, types its key"
  (keyboard-test:post! phone (cons "action" "press") (cons "key" (keyboard-test:key-id phone "q")))
  (check-equal? '("q") (keyboard-test:typed!)))

(test "a tap on a key whose tap would now give a quit key quits as it arrives: ESC always, g while Ctrl is latched"
  (check-equal? '(#t #f) (list (keyboard-test:tap-quits? phone "Escape" 0)
                               (keyboard-test:tap-quits? phone "g" 100)))
  (tap "Control" 200)
  (check (keyboard-test:tap-quits? phone "g" 300))
  (keyboard-test:typed!))

(define paused #f)

(commands:define-command (wait-for-ever) "Pauses until cancelled."
  (guard (c [(cancelled? c) (set! paused 'cancelled)])
    (set! paused 'waiting)
    (suspend (lambda (resume) (void)))))

(keys:bind! keys:global "<f9>" wait-for-ever)

(keyboard:define-row f9-row (keys "<f9>"))

(test "ESC on the keyboard quits a command that waits, since its tap quits as it arrives"
  (tables:set! keyboard:rows f9-row (keyboard:below 10))
  (test-user:settle)
  (tap "<f9>" 0)
  (check-equal? 'waiting paused)
  (keyboard-test:down! phone 1 "Escape" 100)
  (keyboard-test:up! phone 1 "Escape" 150)
  (test-runner:wait-until (lambda () (eq? paused 'cancelled)))
  (tables:remove! keyboard:rows f9-row)
  (keyboard-test:typed!))

(define spin-ended #f)
(define spinner #f)

(commands:define-command (spin) "Runs until cancelled."
  (guard (c [(cancelled? c) (set! spin-ended (cancelled-reason c))])
    (set! spinner (current-task))
    (set! spin-ended 'spinning)
    (let loop () (loop))))

(keys:bind! keys:global "<f8>" spin)

(keyboard:define-row f8-row (keys "<f8>"))

;; The spinning command holds the main thread, so the taps come from a
;; thread of their own, as a page's would. A tap admitted with no quit
;; leaves no cancel waiting in the command.
(test "a tap on ESC stops a command that runs without pausing, as it arrives, and a tap on another key does not"
  (tables:set! keyboard:rows f8-row (keyboard:below 10))
  (test-user:settle)
  (set! spin-ended #f)
  (let* ([q (keyboard-test:key-id phone "q")] [escape (keyboard-test:key-id phone "Escape")] [after-q #f]
         [tap-items (lambda (id t)
                      (list (keyboard-test:down-item phone 1 id t 1/2) (keyboard-test:up-item phone 1 id (+ t 50))))]
         [q-tap (tap-items q 100)] [escape-tap (tap-items escape 300)])
    (fork-task
      (lambda (restore)
        (let wait () (unless (eq? spin-ended 'spinning) (sleep (make-time 'time-duration 1000000 0)) (wait)))
        (for-each (lambda (item) (web:post-input! phone item)) q-tap)
        (set! after-q (list (eq? spin-ended 'spinning) (task-request spinner)))
        (for-each (lambda (item) (web:post-input! phone item)) escape-tap)))
    (keyboard-test:tap! phone "<f8>" 0)
    (check-equal? '(#t #f) after-q)
    (check-equal? 'quit spin-ended))
  (tables:remove! keyboard:rows f8-row)
  (keyboard-test:typed!))

(test "a device with a fine pointer draws no keyboard, and its keyboard items do nothing"
  (let ([laptop (test-user:open-client)])
    (keyboard-test:device! laptop #f #t 'null)
    (check-equal? #f (keyboard-test:board laptop))
    (keyboard-test:device! laptop #t #t 'null)
    (check-equal? #f (keyboard-test:board laptop))
    (keyboard-test:device! laptop #f #t #t)
    (check (keyboard-test:board laptop))))
