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
| `C-c C-d` | `ion:describe` | shows the docs of what is at point in `*Docs*` |
| `C-c C-f` | `lsp:format-buffer` | formats the buffer |
| `C-c M-c` | `ion:connect` | serves the project's Ion buffers from a running `ion live` |
| `C-c C-q` | `ion:disconnect` | serves them from a local server again |

Each value shows at the end of its line and in the echo area; the file is not edited. Evaluating again replaces it, and editing its line removes it. With `ion:comment-values?` true, each value is written below its line as a `;; =>` comment instead, replacing the one an earlier evaluation left, as one undo step; `C-u` before an evaluate key does the other. A failed evaluation shows the values before the failure, then says why it failed.

`ion live` prints the port it listens on; `C-c M-c` asks for it, on 127.0.0.1 only, for this session. The live session receives the text of the project's Ion buffers, unsaved edits included. `M-x ion:status` says its status. `C-c C-q` leaves it running. A lost connection is not made again until asked, and nothing is evaluated elsewhere meanwhile.

`ion:format-on-save?`, true by default, formats each save; a server that is missing, fails or takes more than a second leaves the text as it is and the save goes on.

Compare the lexer with the server's semantic tokens over a folder of `.ion` files:

```sh
ION_PROGRAM=/path/to/bin/ion ION_FILES=/path/to/examples tuna --test plugins/ion/tests/reference.ss
```
