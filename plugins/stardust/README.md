# stardust

Connects the DUST files of a Stardust project to a running `stardust run`, through its `lsp` plugin, only when asked, and evaluates, loads and publishes their unsaved text there. Opening a file connects nothing.

`C-c M-c` in a DUST buffer asks where the project's Stardust listens. The project is the folder holding `config.dust`; the port a file in that folder names (`stardust:port-files`, by default `.stardust-lsp-port`) is the default answer. Another machine's address is confirmed first, since the connection is neither encrypted nor authenticated. The project's DUST buffers join the connection, and so does each one opened later, until `C-c C-q` disconnects. After a restart or a lost connection nothing connects until asked again.

| Key | Command | Does |
|---|---|---|
| `C-c C-e` | `stardust:evaluate-last-form` | evaluates the form before point |
| `C-M-x` | `stardust:evaluate-top-level-form` | evaluates the top-level form at point |
| `C-c C-r` | `stardust:evaluate-region` | evaluates the region's forms |
| `C-c C-b` | `stardust:evaluate-buffer` | evaluates the whole buffer |
| `C-c C-l` | `stardust:load-namespace` | loads the namespace into this connection only |
| `C-c C-s` | `stardust:publish` | saves the namespace to the database, for every client |
| `C-c M-c` | `stardust:connect` | connects the project |
| `C-c C-q` | `stardust:disconnect` | disconnects it; the server keeps running |

Values show as the server's hints after each form and in the echo area; the file is not edited. With `C-u`, an evaluate key has the server write each value after its form as a comment. The server's Evaluate and Subscribe lenses and code actions follow the same rule. Subscribe, or `stardust:subscribe` at a `defquery`, opens a read-only buffer of the query's latest rows with a Stop button. After a publish, Stardust rewrites the file in its canonical form.
