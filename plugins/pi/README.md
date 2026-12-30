# pi

Chats with Pi, the coding agent. Runs Pi in its mode for editors, one process per chat, and draws its replies, tool calls, questions, queue and an extension's widgets. `!command` runs a shell command and tells the model, `!!command` does not tell it. Needs Pi 1.5.0 or later. Each Pi loads `extension/tuna-tree.js`, which lets a chat move in the session's tree and label it.

`(pi client)` alone gives Pi's conversations, state, questions and queue as Tuna records, with no user interface.

`(pi/client:start folder #f (pi/client:access read-only))` starts a chat whose Pi has `read`, `grep`, `find` and `ls` alone and no MCP server. The chat keeps that through restarts, and its session when it is opened again.
