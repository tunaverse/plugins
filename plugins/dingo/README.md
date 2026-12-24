# dingo

The major mode for Dingo pages: `.dm`, and files whose `#!` line names a language in `dingo:languages`. It reads the text with `at-syntax` and the Chez Scheme inside it with `(chez-scheme lexer)`. A language whose commands start with another character is an entry:

```scheme
(tables:set! dingo:languages "notes/page" #\◊)
```
