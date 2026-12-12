#!tuna
(import (web) (keys) (tables) (test-user))

(define %typed '())

;; Only what the keyboard typed is kept, so a test's own keys do not count.
(define (%note-typed press client key)
  (when (eq? (keys:input-device) 'on-screen-keyboard)
    (set! %typed (cons key %typed)))
  (press client key))

(define (typed!)
  (let ([keys (reverse %typed)])
    (set! %typed '())
    keys))

(define (post! client . fields)
  (web:post-input! client (cons (cons "type" "keyboard") fields))
  (test-user:settle))

(define (device! client coarse? fine? chosen)
  (post! client (cons "action" "device") (cons "coarse" coarse?) (cons "fine" fine?)
         (cons "chosen" (if (boolean? chosen) chosen 'null))))

(define (board client)
  (let ([found (test-user:elements (test-user:screen client) "keyboard")])
    (and (pair? found) (car found))))

(define (keys-drawn client)
  (let ([b (board client)])
    (if b (test-user:elements b "keyboard-key") '())))

(define (key-name element)
  (or (test-user:element-attribute element "aria-label") (test-user:element-text element)))

(define (key-element client name)
  (or (find (lambda (e)
              (let ([aria (test-user:element-attribute e "aria-label")])
                (or (equal? name aria)
                    (and aria (fx>= (string-length aria) (fx+ (string-length name) 2))
                         (string=? (string-append name ", ") (substring aria 0 (fx+ (string-length name) 2))))
                    (equal? name (test-user:element-text e)))))
            (keys-drawn client))
      (errorf 'keyboard-test:key-element "no key ~s is drawn" name)))

(define (key-id client name)
  (test-user:element-attribute (key-element client name) "id"))

(define (attribute client name attribute)
  (test-user:element-attribute (key-element client name) attribute))

(define (shown? client)
  (let ([b (board client)]) (and b (test-user:element-attribute b "data-shown") #t)))

(define (%id client name) (if (%string-prefix? "keyboard-" name) name (key-id client name)))

;; The key each finger went down on, as the page keeps it, so an up says
;; whether it lifts on that key.
(define %downs '())

(define (down-item client finger name t x)
  (let ([id (%id client name)])
    (set! %downs (cons (cons finger id) (remp (lambda (d) (eqv? (car d) finger)) %downs)))
    (list (cons "type" "keyboard") (cons "action" "down") (cons "finger" finger) (cons "key" id)
          (cons "x" (inexact x)) (cons "y" 0.5) (cons "t" (inexact t)))))

(define (up-item client finger name t)
  (let ([id (%id client name)] [down (assv finger %downs)])
    (set! %downs (remp (lambda (d) (eqv? (car d) finger)) %downs))
    (list (cons "type" "keyboard") (cons "action" "up") (cons "finger" finger) (cons "key" id)
          (cons "x" 0.5) (cons "y" 0.5) (cons "t" (inexact t)) (cons "tap" (and down (equal? (cdr down) id))))))

(define down!
  (case-lambda
    [(client finger name t) (down! client finger name t 1/2)]
    [(client finger name t x)
     (web:post-input! client (down-item client finger name t x))
     (test-user:settle)]))

(define (up! client finger name t)
  (web:post-input! client (up-item client finger name t))
  (test-user:settle))

(define (move! client finger name t)
  (post! client (cons "action" "move") (cons "finger" finger)
         (cons "points" (vector (vector (if (%string-prefix? "keyboard-" name) name (key-id client name)) 0.5 0.5 (inexact t))))))

(define (hold! client finger t)
  (post! client (cons "action" "hold") (cons "finger" finger) (cons "t" (inexact t))))

(define (tap! client name t)
  (down! client 1 name t)
  (up! client 1 name (+ t 50)))

(define %paused #f)

(define (%pause client item)
  (set! %paused (current-task))
  (suspend (lambda (resume) (void))))

;; A tap that quits as it arrives cancels its client's newest task with
;; the reason quit. No binding's cancel has that reason, and no binding
;; cancels this task, which no key started.
(define (tap-quits? client name t)
  (web:post-input! client '(("type" . "keyboard-test-pause")))
  (test-user:settle)
  (let ([paused %paused])
    (tap! client name t)
    (cancel-task paused 'left-paused)
    (let-values ([(how reason) (join-task paused)])
      (and (eq? how 'cancelled) (eq? reason 'quit)))))

(define (%string-prefix? prefix s)
  (and (fx>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define (press-hardware! client key code)
  (web:post-input! client (list (cons "type" "key") (cons "key" key) (cons "code" code) (cons "modifiers" '#())))
  (test-user:settle))

(advice-add! keys:press! %note-typed)
(tables:set! web:input-handlers "keyboard-test-pause" %pause)
