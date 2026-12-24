#!tuna
(import (tuna) (test) (test-user) (modes) (text) (buffers) (layout) (keys) (hooks) (options) (tables) (files) (editing)
        (views) (echo-area))

(define (home-file name) (string-append (getenv "HOME") "/" name))

(define (file-text name) (call-with-input-file (home-file name) get-string-all))

(tables:define-table prose-keymap "Keys in prose buffers.")
(hooks:define-hook prose-hook "Called in prose buffers.")
(modes:define-major-mode prose (parent text:mode) (keymap prose-keymap) (hook prose-hook))

(test "text:mode has no parent, the keymap text:keymap, the hook text:mode-hook and the lighter Text"
  (check-equal? '(text:mode) (modes:ancestry text:mode))
  (check (eq? text:keymap (tables:ref modes:keymaps text:mode #f)))
  (check (eq? text:mode-hook (tables:ref modes:hooks text:mode #f)))
  (check-equal? "Text" (modes:lighter text:mode)))

(test "saving a text buffer adds the final line break its text lacks, as Emacs's text-mode requires one; a Fundamental buffer gets none"
  (for-each (lambda (name) (call-with-output-file (home-file name) (lambda (p) (put-string p "words")) 'replace))
            '("final.text" "final.plain"))
  (let ([prose (files:visit (home-file "final.text"))] [plain (files:visit (home-file "final.plain"))])
    (modes:set-major-mode text:mode prose)
    (check-equal? '(#t #f) (map (lambda (b) (buffers:with-buffer b (files:require-final-newline))) (list prose plain)))
    (for-each (lambda (b) (buffers:replace! b 1 1 "+") (files:save-buffer b)) (list prose plain))
    (check-equal? '("+words\n" "+words") (map file-text '("final.text" "final.plain")))))

(test "text:mode-hook runs before the hook of a mode derived from it"
  (let* ([calls '()] [text-entry (lambda () (set! calls (cons 'text calls)))] [prose-entry (lambda () (set! calls (cons 'prose calls)))])
    (hooks:add! text:mode-hook text-entry)
    (hooks:add! prose-hook prose-entry)
    (modes:set-major-mode prose (buffers:make (buffers:free-name "order") "x\n"))
    (check-equal? '(text prose) (reverse calls))
    (hooks:remove! text:mode-hook text-entry)
    (hooks:remove! prose-hook prose-entry)))

(test "text:keymap starts empty, and its keys apply in every buffer derived from text:mode, after the mode's own"
  (check-equal? '() (keys:bindings text:keymap))
  (keys:bind! text:keymap "C-c C-u" editing:upcase-region)
  (test-user:show! "|some words\n")
  (modes:set-major-mode prose (views:buffer (layout:selected-view)))
  (let ([found (views:call-with-view (layout:selected-view) (lambda () (keys:active-keymaps (test-user:client))))])
    (check (memq text:keymap found))
    (check (< (length (memq text:keymap found)) (length (memq prose-keymap found)))))
  (test-user:press! "C-SPC C-e C-c C-u")
  (check-equal? "SOME WORDS|\n" (test-user:text))
  (keys:unbind! text:keymap "C-c C-u"))

(test "an apostrophe is part of a word, as in Emacs's text-mode, and not in Fundamental mode"
  (test-user:show! "|don't stop")
  (test-user:press! "M-f")
  (check-equal? "don|'t stop" (test-user:text))
  (test-user:show! "|don't stop")
  (modes:set-major-mode text:mode (views:buffer (layout:selected-view)))
  (test-user:press! "M-f")
  (check-equal? "don't| stop" (test-user:text)))
