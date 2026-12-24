#!tuna
(import (tuna) (test) (swift) (treesit-install-test installed))

(test "Swift is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become swift:mode
    "// Greets.\nimport Foundation\n\nstruct Greeter {\n  let name: String = \"Jay\"\n  func greet() -> Int {\n    print(\"hi \\(name)\")\n    return 42\n  }\n}\n"
    '(("// Greets." comment) ("import" keyword.import) ("struct" keyword.type) ("Greeter" type) ("let" keyword)
      ("String" type) ("\"Jay\"" string) ("func" keyword.function) ("greet" function.method) ("Int" type)
      ("\"hi " string) ("\\(" punctuation.special) (")" punctuation.special) ("\"" string) ("return" keyword.return)
      ("42" number))))
