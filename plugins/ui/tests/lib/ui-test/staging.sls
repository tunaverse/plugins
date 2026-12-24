#!tuna
(plugin (ui-test staging))
(import (commands) (hooks) (modes) (tables) (views) (ui) (haml) (test-user) (ui-test))

(tables:define-table keymap "Keys in the tree.")

(hooks:define-hook mode-hook "Called in each such tree.")

(modes:define-major-mode mode (parent ui:tree-mode) (lighter "Staging") (keymap keymap) (hook mode-hook) (plugin-only #t))

(define %ran '())

(define (ran) (let ([ran (reverse %ran)]) (set! %ran '()) ran))

(define (%run! name) (set! %ran (cons (cons name (map ui:tree-row-key (ui:tree-operation-rows (views:current)))) %ran)))

(commands:define-command (stage) "Stages." (%run! 'stage))

(commands:define-command (discard) "Discards." (%run! 'discard))

(ui:define-action stage-action (title "Stage") (icon 'add "+") (command stage))

(ui:define-action discard-action (command discard) (icon 'discard "-") (title "Discard"))

(define (tree name . keys)
  (let ([b (ui:make-tree name
             (lambda (row) (if row '() (map (lambda (key) (ui:tree-leaf key key #f)) keys)))
             (lambda (row view text open?)
               (list text (ui:draw-actions view (list discard-action stage-action)) (haml (:span.letter "M")))))])
    (modes:set-major-mode mode b)
    b))

(define (action view key title)
  (let ([row (find (lambda (e) (equal? key (test-user:element-text (car (test-user:elements e "ui-tree-label")))))
                   (ui-test:elements view "ui-tree-row"))])
    (find (lambda (e) (equal? title (test-user:element-attribute e "aria-label"))) (test-user:elements row "ui-action"))))
