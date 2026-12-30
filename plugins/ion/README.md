# ion

`auto-mode` opens `.ion` files in `ion:mode` for the Ion language. Its server is the `ion` program's own, `ion editor`, through the `lsp` plugin: add `lsp:ensure` to `ion:mode-hook` for diagnostics, completion, hover, formatting and code lenses. `ion` must be on Tuna's `PATH`, or `ion:program` names it:

```scheme
(options:set! ion:program '("/opt/ion/bin/ion"))
```

Opening, typing, formatting and saving run no Ion code; only the keys below and a click on an Evaluate lens do.

| Key | Command | Does |
|---|---|---|
| `C-c C-c` | `ion:evaluate` | evaluates the region, or the top-level form at point |
| `C-c C-e` | `ion:evaluate-form` | evaluates the top-level form at point |
| `C-c C-r` | `ion:evaluate-region` | evaluates the region |
| `C-c C-k` | `ion:evaluate-buffer` | evaluates the whole buffer |
| `C-c C-d` | `ion:describe` | shows in `*Docs*` what the server knows of the thing at point |
| `C-c C-f` | `lsp:format-buffer` | formats the buffer |
| `C-c C-t` | `ion:toggle-docs` | hides or shows the docs in the project's code |
| `C-c C-a` | `ion:help` | looks up any name `ion help` knows |
| `C-c M-c` | `ion:connect` | serves the project's Ion buffers from a running `ion live` |
| `C-c C-q` | `ion:disconnect` | serves them from a local server again |

Each value shows at the end of its line and in the echo area; the file is not edited. Evaluating again replaces it, and editing its line removes it. With `ion:comment-values?` true, each value is written below its line as a `;; =>` comment instead, replacing the one an earlier evaluation left, as one undo step; `C-u` before an evaluate key does the other. A failed evaluation shows the values before the failure, then says why it failed.

`*Docs*` follows point while it is open, and the echo area shows one line of it: the signature, or the result type. It draws what Ion says of the thing at point as one page. A command's or function's entry is its signature in use with the argument at point in bold, its summary, its body, a table of the arguments that are described, its examples with their `;; =>` results, its errors, its fields and its links; for a command with only a doc comment, such as `set`, the comment's `args:` and `fields:` lines describe the table. A `$name` shows the line it was set or named on, its expression, the value the session has for it once evaluated, maps and lists as an indented list, and how its type fits the argument it fills. A `#tag` shows its type, and a package its commands and those of the packages below it. Code is coloured as Ion. What the server's hover says of the same thing is not shown twice. An evaluation asks the docs again, so an open `*Docs*` shows the new value.

`M-x ion:help`, on `C-c C-a` in Ion buffers, reads any of the names `ion help` lists, each beside its kind and summary, with the name at point the default, and shows its docs in `*Docs*`, where they stay until the next docs are asked for or found as point rests. The list is asked for once a session, and again when the program's file changes.

`C-c C-t` hides docs: each block of docs of more than one line, as the server says where they are, folds to its summary, as in `{ Adds two numbers. … }`, in every Ion buffer of the current project, and in files visited later until Tuna ends. The text never changes. Docs show by default, after a restart too. A block you open yourself, by a click on it or by moving into it, stays open until you show the docs and hide them again, and so does one that holds point when a file is first shown, as when a search jumps into it. The choice holds across `C-c M-c` and `C-c C-q` and needs no evaluation. A file with a syntax error folds nothing new until it can be read. A view hiding docs keeps up with changes made in another view or on disk, and a fold such a change reaches while the file cannot be read opens. Doc guide and doc book pages stay as they are.

`RET`, `TAB`, a closing bracket typed first on its line and indenting a region give a line the column `ion --format` gives it, a step being 2 unless EditorConfig says otherwise. They read the text alone, so a file that does not parse yet indents too. A line indented further than the statement above goes on with it, as Ion reads it, and stays one step in; to start such a line, type the two spaces. The lines of `"…"` and `'''…'''` strings are never moved.

In an Ion buffer a `(` or `{` inserted as a pair, by `M-(` or `strict-balance`, after `#` gets no space before it, so `#(` and `#{` stay whole.

`ion live` prints the port it listens on; `C-c M-c` asks for it, on 127.0.0.1 only, for this session. The live session receives the text of the project's Ion buffers, unsaved edits included. `M-x ion:status` says its status: how many evaluations the session has run, how long the last took, and the server's other fields by their names. While a lost connection is not made again, the status line names it as lost; a click on it connects again. `C-c C-q` leaves it running. A lost connection is not made again until asked, and nothing is evaluated elsewhere meanwhile.

The server formats each save with 2 spaces, as Ion's editors do, and `C-c C-f` formats the same. A file with a syntax error is saved as it is, and so is one whose server is missing, fails or takes more than half a second. `(options:set! lsp:ignored-capabilities (lsp:capabilities save-edits))` saves every file as it is, and set locally it does so in one buffer.

Compare the lexer with the server's semantic tokens, and the ends of its syntax trees' nodes with the text, over a folder of `.ion` files:

```sh
ION_PROGRAM=/path/to/bin/ion ION_FILES=/path/to/examples tuna --test plugins/ion/tests/reference.ss plugins/ion/tests/tree-reference.ss
```
