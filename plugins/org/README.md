# org

`org:mode` colours `.org` files, including source blocks in their own languages, and supplies headings to the outline. `TAB` cycles a heading or toggles a drawer, block or list item. `S-TAB` cycles the whole outline.

After `C-c`, `C-n` and `C-p` move by visible heading, `C-f` and `C-b` by sibling and `C-u` to the parent. `C-c C-o` or a click follows a web, file, `denote:`, `#custom-id` or `*heading` link. The brackets stay visible.

`org:todo-keywords` defaults to `("TODO" "DONE")`. A `"|"` separates active and finished words; without it the last word is finished. The file's sequences take precedence.

`C-c C-t` cycles the task word. `C-c C-c` or a click toggles a box and updates the parent boxes and counts. `M-left` and `M-right` change a heading's or item's level; hold Shift to include its children. `M-up` and `M-down` move sections or items among siblings.

`M-RET` starts a heading or item. `M-S-RET` adds a task word or an unchecked box. `C-RET` starts a heading after the section. In a table `TAB`, `S-TAB` and `RET` align the columns and move forward, back or down a cell.
