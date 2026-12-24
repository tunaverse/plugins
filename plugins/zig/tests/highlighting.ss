#!tuna
(import (tuna) (test) (zig) (treesit-install-test installed))

(test "Zig is coloured by nvim-treesitter's queries once its grammar is built"
  (treesit-install-test/installed:runs-become zig:mode
    "// Greets.\nconst std = @import(\"std\");\n\npub fn main() void {\n    const n: u32 = 42;\n    std.debug.print(\"hi {d}\\n\", .{n});\n}\n"
    '(("// Greets." comment) ("const" keyword) ("@import" keyword.import) ("\"std\"" string) ("pub" keyword.modifier)
      ("fn" keyword.function) ("main" function) ("void" type.builtin) ("const" keyword) ("u32" type.builtin)
      ("42" number) ("\"hi {d}" string) ("\\n" (string.escape string)) ("\"" string))))
