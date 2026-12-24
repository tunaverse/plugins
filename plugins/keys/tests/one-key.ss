#!tuna
(import (tuna) (test) (hooks) (options) (tables) (commands) (keys))

(commands:define-command (first-command) "Does nothing." (void))
(commands:define-command (second-command) "Does nothing." (void))
(commands:define-command (third-command) "Does nothing." (void))

(tables:define-table outer-keymap)
(tables:define-table inner-keymap)
(tables:define-table prefix-keymap)

(define commands (vector first-command second-command third-command))
(define keymaps (vector outer-keymap inner-keymap prefix-keymap))
(define sequences (vector "C-a" "M-x" "C-c f" "C-c p" "f" "g" "G" "ESC b" "<right>" "<printing-char>" "SPC"))

(define client 'client)

(hooks:add! keys:find-keymaps (lambda (c posn) (if (eq? c client) (list inner-keymap outer-keymap) '())) -50)

(define (first-key seq)
  (let loop ([i 0])
    (cond
      [(= i (string-length seq)) seq]
      [(char=? (string-ref seq i) #\space) (substring seq 0 i)]
      [else (loop (+ i 1))])))

(define (sorted alist) (list-sort (lambda (a b) (string<? (car a) (car b))) alist))

(define (fresh)
  (let* ([active (keys:active-keymaps client)]
         [keys (fold-left (lambda (acc keymap)
                            (fold-left (lambda (acc entry)
                                         (let ([k (car entry)])
                                           (if (and (string? k) (not (member (first-key k) acc))) (cons (first-key k) acc) acc)))
                                       acc (tables:entries keymap)))
                          '() active)])
    (sorted
      (filter values
        (map (lambda (key)
               (let ([v (keys:lookup-in active key)])
                 (cond
                   [(commands:command? v) (cons key v)]
                   [(tables:table? v) (cons key #t)]
                   [else #f])))
             keys)))))

(test "the one-key bindings are each key that starts an entry, looked up alone, after every way a keymap changes"
  (keys:bind! outer-keymap "C-c p" prefix-keymap)
  (random-seed 7)
  (let ()
    (define (any v) (vector-ref v (random (vector-length v))))
    (do ([i 0 (fx+ i 1)]) ((fx= i 300))
      (keys:one-key-bindings client)
      (let ([keymap (any keymaps)] [keys (any sequences)])
        (case (random 7)
          [(0 1) (keys:bind! keymap keys (any commands))]
          [(2) (keys:unbind! keymap keys)]
          [(3) (keys:remap! keymap (any commands) (any commands))]
          [(4) (tables:set! keymap keys (any commands))]
          [(5) (tables:remove! keymap keys)]
          [(6) (options:set! keys:quit-keys (if (fx= (random 2) 0) '("C-g") '("C-g" "ESC")))]))
      (check-equal? (fresh) (map (lambda (b) (cons (car b) (cadr b))) (sorted (keys:one-key-bindings client)))))))

(test "a prefix key is bound as #t, and a key whose entries another keymap shadows takes that keymap's binding"
  (for-each (lambda (keymap) (for-each (lambda (keys) (tables:remove! keymap keys)) (map car (tables:entries keymap))))
            (vector->list keymaps))
  (keys:bind! outer-keymap "C-c f" first-command)
  (keys:bind! outer-keymap "q" first-command)
  (keys:bind! inner-keymap "q" second-command)
  (let ([found (keys:one-key-bindings client)])
    (check-equal? #t (cadr (assoc "C-c" found)))
    (check-equal? second-command (cadr (assoc "q" found)))))

(test "a binding tells the command its own took the place of, or #f"
  (keys:remap! outer-keymap second-command third-command)
  (let ([found (keys:one-key-bindings client)])
    (check-equal? (list third-command second-command) (list (cadr (assoc "q" found)) (cadddr (assoc "q" found))))
    (check-equal? #f (cadddr (assoc "C-c" found))))
  (tables:remove! outer-keymap second-command)
  (check-equal? #f (cadddr (assoc "q" (keys:one-key-bindings client)))))

(test "the bindings come from one walk until a keymap changes, and each call has a list of its own"
  (let ([a (keys:one-key-bindings client)] [b (keys:one-key-bindings client)])
    (check-equal? #f (eq? a b))
    (check-equal? #t (for-all eq? a b))
    (keys:bind! inner-keymap "z" third-command)
    (check-equal? #f (eq? (assoc "q" a) (assoc "q" (keys:one-key-bindings client))))))

(define (page-item name)
  (let loop ([s name] [mods '()])
    (if (and (> (string-length s) 2) (char=? (string-ref s 1) #\-) (assv (string-ref s 0) '((#\C) (#\M) (#\S) (#\s))))
        (loop (substring s 2 (string-length s))
              (cons (cdr (assv (string-ref s 0) '((#\C . "control") (#\M . "alt") (#\S . "shift") (#\s . "super")))) mods))
        `(("type" . "key") ("key" . ,s) ("code" . "") ("modifiers" . ,(list->vector (reverse mods)))))))

(define (page-name key)
  (keys:bind! inner-keymap key first-command)
  (caddr (assoc key (keys:one-key-bindings client))))

(test "a key's page name is the browser's name after Tuna's modifiers, which the key's item names again"
  (for-each
    (lambda (key name)
      (check-equal? name (page-name key))
      (check-equal? key (keys:item-key (page-item name))))
    '("a" "A" "C-f" "M-<left>" "C-M-a" "<down>" "S-<down>" "DEL" "<delete>" "SPC" "RET" "TAB" "<home>" "<next>")
    '("a" "A" "C-f" "M-ArrowLeft" "C-M-a" "ArrowDown" "S-ArrowDown" "Backspace" "Delete" " " "Enter" "Tab" "Home" "PageDown")))

(test "a mouse key and the printing-character key keep their own names, and a key the browser names otherwise has none"
  (check-equal? "<down-mouse-1>" (page-name "<down-mouse-1>"))
  (check-equal? "<printing-char>" (page-name "<printing-char>"))
  (check-equal? #f (page-name "<f5>")))
