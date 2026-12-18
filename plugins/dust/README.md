# dust

`auto-mode` opens `.dust` files in `dust:mode` for Stardust’s DUST language. The mode derives from `prog:mode`, which adds a missing final newline on save. You can edit files without a grammar. Opening a file runs no DUST code.

`dust:lexer` gives `syntax` DUST’s comments, strings and brackets, so `comment`, `sexp`, `show-paren` and `strict-balance` work in DUST buffers with or without a grammar.

For highlighting, load `treesit` and replace `(use-plugin dust)` in `init.ss` with the following, using the absolute path to your trusted native DUST grammar:

```scheme
(use-plugin dust
  (config
    (languages:define-grammar dust (file "/path/to/libtree-sitter-dust.so"))
    (languages:define-language "dust" (grammar dust))))
```

Quoted templates have one string face. Muted forms (`\` or `#mute`) have the comment face, with inner tokens retaining their own faces. By default `treesit` leaves calls and variable references plain.

Run the highlighting and undo tests from the repository root with the same grammar:

```sh
DUST_GRAMMAR=/path/to/libtree-sitter-dust.so tuna --test plugins/dust/local/tests
```

Compare the lexer with the same grammar, over the test’s own cases and any `.dust` files, or `.md` files’ `dust` blocks, under the colon-separated paths in `DUST_CORPUS`:

```sh
DUST_GRAMMAR=/path/to/libtree-sitter-dust.so DUST_CORPUS=/path/to/project tuna --test plugins/dust/tests/reference.ss
```

The mode's icon is the Stardust logo, `src/dust/icons/stardust.svg`, copied unmodified from https://www.stardustdb.com/assets/stardust-logo-26d20ffecf9b4974380794fb1bf9ccc63b27030b23d1fd26479991681d5ce89a.svg on 2026-12-18.
