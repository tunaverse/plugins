# racket

The major mode for Racket: it declares the language `"racket"` with `languages`, lexes it with the plain library `(racket lexer)`, so the sexp commands, `show-paren` and `strict-balance` read Racket's comments, strings and character literals, and indents as racket-mode does. A rule for a form of your own goes in `racket:indent-rules`. Its language server is racket-langserver: `raco pkg install racket-langserver`.
