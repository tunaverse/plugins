#!tuna
(import (tuna) (test) (djot) (treesit-install-test installed))

(test "Djot is coloured by nvim-treesitter's queries once the fork's grammar is built"
  (treesit-install-test/installed:runs-become djot:mode
    "# Title\n\nSome _emphasis_, *strong* and `code`.\n\n- [x] a [link](https://djot.net){% note %}\n"
    '(("# Title\n" markup.heading.1) ("_emphasis_" markup.italic) ("*strong*" markup.strong) ("`code`" markup.raw)
      ("- [" markup.list.checked) ("x" (constant.builtin markup.list.checked)) ("] " markup.list.checked)
      ("[link]" markup.link) ("(https://djot.net)" markup.link.url) ("% note %" comment))))
