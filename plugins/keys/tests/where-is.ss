#!tuna
(import (tuna) (test) (hooks) (options) (tables) (commands) (keys))

(commands:define-command (first-command) "Does nothing." (void))
(commands:define-command (second-command) "Does nothing." (void))
(commands:define-command (third-command) "Does nothing." (void))
(commands:define-command (fourth-command) "Does nothing." (void))

(tables:define-table outer-keymap)
(tables:define-table inner-keymap)
(tables:define-table prefix-keymap)

(define commands (vector first-command second-command third-command fourth-command))
(define keymaps (vector outer-keymap inner-keymap prefix-keymap))
(define sequences (vector "C-a" "C-b" "M-x" "C-c f" "C-c p" "C-c p f" "f" "g" "ESC b" "<right>"))

(define client 'client)

(hooks:add! keys:find-keymaps (lambda (c posn) (if (eq? c client) (list inner-keymap outer-keymap) '())) -50)

(define (in-order sequences)
  (list-sort (lambda (a b)
               (or (< (string-length a) (string-length b))
                   (and (= (string-length a) (string-length b)) (string<? a b))))
             sequences))

;; keys:bindings-in walks the keymaps afresh at every call.
(define (walked command)
  (in-order
    (apply append
      (map (lambda (keymap+bindings)
             (map car (filter (lambda (b) (eq? (cdr b) command)) (cdr keymap+bindings))))
           (keys:bindings-in (keys:active-keymaps client))))))

(define (answers)
  (map (lambda (command) (in-order (keys:where-is client command))) (vector->list commands)))

(define (fresh-answers)
  (map walked (vector->list commands)))

(test "where-is equals a fresh walk of the keymaps after every way a keymap changes, a prefix keymap's included"
  (keys:bind! outer-keymap "C-c p" prefix-keymap)
  (random-seed 11)
  (let ()
    (define (any v) (vector-ref v (random (vector-length v))))
    (do ([i 0 (fx+ i 1)]) ((fx= i 400))
      (answers)
      (let ([keymap (any keymaps)] [keys (any sequences)])
        (case (random 8)
          [(0 1) (keys:bind! keymap keys (any commands))]
          [(2) (keys:unbind! keymap keys)]
          [(3) (keys:remap! keymap (any commands) (any commands))]
          [(4) (tables:set! keymap keys (any commands))]
          [(5) (tables:remove! keymap keys)]
          [(6) (if (fx= (random 2) 0)
                   (eval '(tables:define-table prefix-keymap) (interaction-environment))
                   (keys:bind! outer-keymap "C-c p" prefix-keymap))]
          [(7) (options:set! keys:quit-keys (if (fx= (random 2) 0) '("C-g") '("C-g" "ESC")))]))
      (check-equal? (fresh-answers) (answers)))))

(define (check-each-change keymap)
  (for-each
    (lambda (change!)
      (answers)
      (change!)
      (check-equal? (fresh-answers) (answers)))
    (list (lambda () (keys:bind! keymap "g" second-command))
          (lambda () (keys:remap! keymap second-command third-command))
          (lambda () (keys:remap! keymap second-command second-command))
          (lambda () (keys:unbind! keymap "g"))
          (lambda () (tables:set! keymap "g" fourth-command))
          (lambda () (tables:remove! keymap "g")))))

(test "where-is follows each change to a keymap, and to a prefix keymap reached through it"
  (for-each (lambda (keymap) (for-each (lambda (keys) (tables:remove! keymap keys)) (map car (tables:entries keymap))))
            (vector->list keymaps))
  (keys:bind! outer-keymap "C-c p" prefix-keymap)
  (keys:bind! prefix-keymap "f" first-command)
  (check-equal? '("C-c p f") (keys:where-is client first-command))
  (check-each-change prefix-keymap)
  (check-each-change inner-keymap)
  (answers)
  (eval '(tables:define-table prefix-keymap) (interaction-environment))
  (check-equal? (fresh-answers) (answers)))

(test "where-is follows whether ESC makes the next key Meta, which decides whether ESC then a key is a sequence of keys"
  (tables:remove! keys:global "ESC")
  (tables:set! inner-keymap "ESC b" third-command)
  (options:set! keys:quit-keys '("C-g" "ESC"))
  (check-equal? '() (keys:where-is client third-command))
  (options:set! keys:quit-keys '("C-g"))
  (check-equal? '("ESC b") (keys:where-is client third-command))
  (options:set! keys:quit-keys '("C-g" "ESC"))
  (check-equal? '() (keys:where-is client third-command)))

(test "where-is returns a list of its own at each call, so changing one changes no later answer"
  (keys:bind! outer-keymap "C-a" first-command)
  (let ([first (keys:where-is client first-command)])
    (set-car! first "C-z")
    (check (member "C-a" (keys:where-is client first-command)))))

(commands:define-command (fifth-command) "Does nothing." (void))
(tables:define-table one-keymap)
(tables:define-table two-keymap)
(define one 'one)
(define two 'two)

(hooks:add! keys:find-keymaps
  (lambda (c posn) (cond [(eq? c one) (list one-keymap)] [(eq? c two) (list two-keymap one-keymap)] [else '()])) -50)

(test "where-is follows a change of the keymaps list between calls, client to client"
  (keys:bind! one-keymap "C-c 1" fifth-command)
  (keys:bind! two-keymap "C-c 2" fifth-command)
  (check-equal? '("C-c 1") (keys:where-is one fifth-command))
  (check-equal? '("C-c 2" "C-c 1") (keys:where-is two fifth-command))
  (check-equal? '("C-c 1") (keys:where-is one fifth-command))
  (keys:bind! two-keymap "C-c 1" first-command)
  (check-equal? '("C-c 2") (keys:where-is two fifth-command))
  (check-equal? '("C-c 1") (keys:where-is two first-command))
  (check-equal? '("C-c 1") (keys:where-is one fifth-command)))
