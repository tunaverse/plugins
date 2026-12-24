#!tuna
(import (tuna) (test) (test-user) (views) (layout) (document) (buffers) (echo-area) (editing) (markdown) (markdown-test commands))

(test "M-= counts a Markdown buffer's words by markdown-mode's word characters, as Emacs's count-words-region does there"
  (markdown-test/commands:show! "# Title\n\nIt's a *bold* move: café, naïve 42.\n- item_one [link](https://x.example/a-b)\n|")
  (let* ([b (views:buffer (layout:selected-view))] [n (document:length (buffers:document b))])
    (check-equal? 17 (editing:word-count b (list (cons 1 (- n 1)))))
    (test-user:press! "C-u M-=")
    (check-equal? "Buffer has 4 lines, 17 words, and 86 characters" (echo-area:current-message))))
