# stardust

Starts `stardust run` for a Stardust project, or connects to one already running, through its `lsp` plugin, only when asked, and evaluates, loads and publishes the unsaved text of the project's DUST files there. Opening a file starts and connects nothing.

`C-c M-j` in a DUST buffer runs `stardust run` in the project, the folder holding `config.dust`, in a read-only log buffer, `*stardust run: ~/proj/*`. It reads the port from the server's first line, then serves the project's DUST buffers from it, and each one opened later joins. With `C-u` it asks for `config.dust`, a temporary database or another configuration file; `stardust:jack-in-temporary` starts a temporary one directly, with every capability granted, which disconnecting stops. Where no `config.dust` is above the file, `stardust run` would make one, and may add `namespaces/`, `sdks/`, `.agents/` and `stardust.db`, in the file's folder; `stardust:jack-in-without-config` says whether to `ask` first, the default, `refuse` or `start`. A server that says no port within `stardust:jack-in-timeout` seconds, 15 by default, is stopped and its log shown. `stardust` must be on Tuna's `PATH`, or `stardust:program` names it:

```scheme
(options:set! stardust:program '("/opt/stardust/bin/stardust"))
```

The server is a held run, so it outlives a restart or a crash of Tuna, and the next Tuna serves the project's buffers from it again, by the port its kept output names. It outlives `C-x C-c` too unless `stardust:stop-servers-on-quit?` is true; then the servers stop before `ending:confirm-exit?`'s last question, so a no there leaves Tuna running without them. `C-u C-c C-q`, `C-c C-k` in the log, or killing the log after a question, stops it with `SIGTERM`, which lets it close its database, and after 10 seconds with `runs:stop`; `C-c M-r`, or `g` in the log, restarts it and connects to its new port. `M-x stardust:list-servers` lists every project's server and connection: `RET` shows the log, `c` connects, `x` disconnects, `k` stops, `r` restarts, `g` redraws; a server Tuna did not start is not stopped or restarted from there. The status line says `Stardust starting`, `Stardust ended` or `Stardust running, not connected` in the project's DUST buffers.

`C-c M-c` connects to a Stardust Tuna did not start. It asks where it listens, offering the endpoint chosen before, else the port of the server Tuna started, else the port a file in the project's folder names (`stardust:port-files`, by default `.stardust-lsp-port`), else `127.0.0.1:1980`. Another machine's address is confirmed first, since the connection is neither encrypted nor authenticated. Such a connection lasts until `C-c C-q` disconnects it, and a lost one is not made again until asked.

| Key | Command | Does |
|---|---|---|
| `C-c C-e` | `stardust:evaluate-last-form` | evaluates the form before point |
| `C-M-x` | `stardust:evaluate-top-level-form` | evaluates the top-level form at point |
| `C-c C-r` | `stardust:evaluate-region` | evaluates the region's forms |
| `C-c C-b` | `stardust:evaluate-buffer` | evaluates the whole buffer |
| `C-c C-l` | `stardust:load-namespace` | loads the namespace into this connection only |
| `C-c C-s` | `stardust:publish` | saves the namespace to the database, for every client |
| `C-c M-j` | `stardust:jack-in` | starts `stardust run` and connects |
| `C-c M-r` | `stardust:restart-server` | restarts the server Tuna started |
| `C-c M-c` | `stardust:connect` | connects to a running server |
| `C-c C-q` | `stardust:disconnect` | disconnects; with `C-u`, also stops a server Tuna started |

Values show as the server's hints after each form and in the echo area; the file is not edited. With `stardust:comment-values?` true, the server writes each value after its form as a comment instead; `C-u` before an evaluate key does the other. The server's Evaluate and Subscribe lenses and code actions follow the same rule. Subscribe, or `stardust:subscribe` at a `defquery`, opens a read-only buffer of the query's latest rows with a Stop button. After a publish, Stardust rewrites the file in its canonical form. A server that answers that a file is outside its namespace folder is named, with the project, since it is often another project's server.

The log, list and live-query buffers' icon is the Stardust logo, `src/stardust/icons/stardust.svg`, copied unmodified from https://www.stardustdb.com/assets/stardust-logo-26d20ffecf9b4974380794fb1bf9ccc63b27030b23d1fd26479991681d5ce89a.svg on 2026-12-18.
