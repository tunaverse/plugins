# dust

`auto-mode` opens `.dust` files in `dust:mode` for Stardust’s DUST language. The mode derives from `prog:mode`, which adds a missing final newline on save. You can edit files without a grammar. Opening a file runs no DUST code.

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
