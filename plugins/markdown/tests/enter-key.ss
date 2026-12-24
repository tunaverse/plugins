#!tuna
(import (tuna) (test) (test-user) (modes) (markdown) (buffers) (layout) (views) (options))

(define (after-return text)
  (test-user:show! text)
  (modes:set-major-mode markdown:mode (views:buffer (layout:selected-view)))
  (test-user:press! "RET")
  (test-user:text))

(test "RET keeps the blanks before the break, so a hard break's two spaces stay, and indents the new line to the line it ends, as markdown-enter-key"
  (check-equal? "  foo  \n  |bar" (after-return "  foo  |bar"))
  (check-equal? "- item  \n|" (after-return "- item  |"))
  (check-equal? "  a\n  b  \n  |" (after-return "  a\n  b  |"))
  (check-equal? "\n|" (after-return "|")))

(test "the blanks after the break go as the new line is indented, as indent-line-to does"
  (check-equal? "foo\n|bar" (after-return "foo|   bar")))

(test "with markdown:indent-on-enter off, RET only breaks the line, keeping every blank"
  (options:set! markdown:indent-on-enter #f)
  (check-equal? "  foo  \n|bar" (after-return "  foo  |bar"))
  (check-equal? "foo\n|   bar" (after-return "foo|   bar"))
  (options:set! markdown:indent-on-enter #t))

(test "RET breaks the line at each cursor"
  (test-user:show! "  a  |\n  b  \n")
  (modes:set-major-mode markdown:mode (views:buffer (layout:selected-view)))
  (let ([view (layout:selected-view)]) (views:add-cursor! view (+ (views:point view) 6)))
  (test-user:press! "RET")
  (check-equal? "  a  \n  |\n  b  \n  \n" (test-user:text)))
