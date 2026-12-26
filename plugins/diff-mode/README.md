# diff-mode

The major mode for files that hold diffs, `.diff`, `.diffs`, `.patch`, `.rej`, `.dif` and `.pat`: their lines coloured by kind, motion between hunks and files, a hunk's source line, applying and reversing hunks, and hunk headers kept right while you edit. `diff-mode:compare-files` shows how two files differ, by the program `diff`. It knows no version control system. A block of code marked `diff` or `patch` in other text, as in a chat or a Markdown file, takes the same colours; there a line that starts with `+` or `-` has its colour without a hunk header.
