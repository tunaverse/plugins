#!tuna
(import (tuna) (test) (d2) (treesit-install-test installed))

(test "D2 is coloured by its grammar's queries once it is built"
  (treesit-install-test/installed:runs-become d2:mode
    "# Flow.\napi: \"The API\" {\n  shape: cylinder\n  style.opacity: 0.5\n}\napi -> db: reads\n"
    '(("# Flow." comment) ("api" function) ("\"The API\"" string) ("shape" function.builtin)
      ("cylinder" string.special) ("style" function.builtin) ("opacity" function.builtin) ("0.5" number.float)
      ("api" function) ("db" function) ("reads" string))))
