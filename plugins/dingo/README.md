# dingo

The major mode for Dingo pages: `.dm`, and files whose first line is `#!dingo`. It reads the text with `at-syntax` and the Chez Scheme inside it with `(chez-scheme lexer)`. Commands start with `@`. Pages that write them with another character need an entry under the name after `#!dingo`, here for `#!dingo guide`:

```scheme
(tables:set! dingo:languages "guide" #\◊)
```
