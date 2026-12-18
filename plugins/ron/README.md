# ron

`auto-mode` opens `.ron` files in `ron:mode` for Stardust’s Readable Object Notation. The mode derives from `prog:mode`, which adds a missing final newline on save. Without a grammar you can edit the file in plain text.

`ron:lexer` gives `syntax` RON’s comments, strings and brackets, so `comment`, `sexp`, `show-paren` and `strict-balance` work in RON buffers with or without a grammar.

For highlighting, load `treesit` and replace `(use-plugin ron)` in `init.ss` with the following, using the absolute path to your trusted native Stardust grammar. The Rusty Object Notation grammar is incompatible.

```scheme
(use-plugin ron
  (config
    (languages:define-grammar ron (file "/path/to/libtree-sitter-ron.so"))
    (languages:define-language "ron" (grammar ron))))
```

Run the highlighting and undo tests from the repository root with that same grammar:

```sh
RON_GRAMMAR=/path/to/libtree-sitter-ron.so tuna --test plugins/ron/local/tests
```

Compare the lexer with the same grammar, over the test’s own cases and any `.ron` files, or `.md` files’ `ron` blocks, under the colon-separated paths in `RON_CORPUS`:

```sh
RON_GRAMMAR=/path/to/libtree-sitter-ron.so RON_CORPUS=/path/to/project tuna --test plugins/ron/tests/reference.ss
```
