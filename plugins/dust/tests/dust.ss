#!tuna
(import (tuna) (test) (test-runner) (test-user) (dust) (modes) (prog) (languages) (tables)
        (files) (auto-mode) (mode-icons) (buffers) (layout) (editing) (treesit) (treesit highlight) (treesit-test) (ask) (options))

(test "DUST derives from Prog and supplies an empty keymap and a mode hook"
  (check-equal? (list dust:mode prog:mode) (modes:ancestry dust:mode))
  (check-equal? "DUST" (modes:lighter dust:mode))
  (check-equal? "dust" (languages:of dust:mode))
  (check (eq? dust:mode-hook (tables:ref modes:hooks dust:mode)))
  (check (eq? dust:keymap (tables:ref modes:keymaps dust:mode)))
  (check-equal? '() (tables:entries dust:keymap)))

(test "DUST has the Stardust logo for its icon"
  (check-equal? 'stardust (mode-icons:for-mode dust:mode)))

(test "a .dust file opens for plain editing without a grammar"
  (define path (treesit-test:home-file "example.dust"))
  (treesit-test:write-file! path "(def x 1)\n")
  (let ([b (files:visit path)])
    (check (eq? dust:mode (modes:major-mode b)))
    (check (buffers:with-buffer b (files:require-final-newline)))
    (check-equal? #f (languages:grammar-of "dust"))
    (layout:switch-to-buffer b)
    (test-user:press! "C-e")
    (test-user:type! " ; note")
    (check-equal? "(def x 1) ; note\n" (treesit-test:text-of b))
    (check-equal? '() (treesit-test:spans b))
    (check-equal? #f (auto-mode:by-file-name b "example.dust.txt"))
    (tables:set! auto-mode:file-names "example.dust" modes:fundamental)
    (check (eq? modes:fundamental (auto-mode:by-file-name b path)))))

(test "a missing DUST grammar gives one message and leaves editing available"
  (define path (treesit-test:home-file "missing.dust"))
  (define grammar-file (treesit-test:home-file "missing.so"))
  (define messages '())
  (languages:define-grammar dust (file grammar-file))
  (languages:define-language "dust" (grammar dust))
  (options:set! ask:message-writer (lambda (text) (set! messages (cons text messages))))
  (treesit-test:write-file! path "(def n 2)\n")
  (let ([b (files:visit path)])
    (test-runner:wait-until (lambda () (pair? messages)))
    (check (eq? dust:mode (modes:major-mode b)))
    (buffers:insert! b 1 "; header\n")
    (test-user:settle)
    (check-equal? "; header\n(def n 2)\n" (treesit-test:text-of b))
    (check-equal? '() (treesit-test:spans b))
    (check-equal? (list (string-append "No tree-sitter grammar for dust at " grammar-file)) messages)))

(test "the DUST base query yields to user extensions and replacements"
  (define shipped (string-append (test-runner:plugins-folder) "/dust/src/dust/queries"))
  (define user (treesit-test:home-file ".config/tuna/queries"))
  (define (file folder) (string-append folder "/dust/highlights.scm"))
  (define (selected) (query-files (list user shipped) "dust" "highlights"))
  (check-equal? (list (file shipped)) (selected))
  (treesit-test:write-file! (file user) "; extends\n(prefix) @keyword\n")
  (check-equal? (list (file shipped) (file user)) (selected))
  (treesit-test:write-file! (file user) "(prefix) @keyword\n")
  (check-equal? (list (file user)) (selected)))
