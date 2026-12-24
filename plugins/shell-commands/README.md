# shell-commands

Runs command lines the user types through the shell: `compile` and `recompile` in a build's buffer, `M-!` and `M-|`, which wait for the program and show its output, put it at each cursor or replace each region, and `M-&`, whose output streams into a buffer of its own. In a folder listing or a file tree, `!` and `&` run a line on the files chosen. Builds and `M-&` are runs of the `runs` plugin. Beside a file on another computer, all of these run there, in `/bin/sh`.
