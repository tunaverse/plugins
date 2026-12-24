#!tuna
(import (tuna) (test) (test-user) (buffers) (tables) (options) (modes) (folding) (folding-test))

(test "C-c @ holds outline-minor-mode's folding keys and hs-minor-mode's where outline's are not built"
  (check (eq? folding:prefix-keymap (tables:ref folding:keymap "C-c @" #f)))
  (for-each
    (lambda (binding) (check-equal? binding (cons (car binding) (tables:ref folding:prefix-keymap (car binding) #f))))
    (list (cons "C-d" folding:hide-subtree) (cons "C-s" folding:show-subtree) (cons "C-i" folding:show-children)
          (cons "TAB" folding:show-children) (cons "C-t" folding:hide-body) (cons "C-q" folding:hide-sublevels)
          (cons "C-a" folding:show-all) (cons "C-h" folding:hide-block) (cons "C-c" folding:toggle-block)
          (cons "C-e" folding:toggle-block) (cons "C-M-h" folding:hide-all-blocks) (cons "C-M-s" folding:show-all-blocks))))

(test "folding:mode is off by default, as outline-minor-mode, so C-c @ is unbound"
  (check-equal? #f (folding:mode))
  (check (not (modes:on? folding:mode (folding-test:view)))))

(test "M-x offers the folding commands while folding:mode is off"
  (check (for-all (lambda (c) (modes:command-for-view? c (folding-test:view)))
                  (list folding:hide-subtree folding:show-all folding:cycle folding:toggle-block))))
