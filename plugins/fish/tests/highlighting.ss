#!tuna
(import (tuna) (test) (fish) (treesit-install-test installed))

(test "fish is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become fish:mode
    "# Greets.\nfunction greet --argument name\n    set -l count 2\n    if test -n \"$name\"\n        echo 'hi' $name\n    end\nend\n"
    '(("# Greets." comment) ("function" keyword.function) ("greet" function) ("--argument" variable.parameter)
      ("set" function.builtin) ("-l" variable.parameter) ("2" number) ("if" keyword.conditional)
      ("test" function.builtin) ("-n" variable.parameter) ("\"" string) ("$" punctuation.special) ("\"" string)
      ("echo" function.builtin) ("'hi'" string) ("$" punctuation.special) ("end" keyword.conditional)
      ("end" keyword.function))))
