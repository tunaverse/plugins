# denote

Notes as plain files that say in their names what they are, `20240305T143009==1a--a-title__key_word.md`, with front matter and links that name the identifier, so a renamed or moved note is still found. Markdown, Org and plain text; files made by Emacs's Denote work unchanged, and Emacs's Denote reads these. Notes are kept in `~/Documents/notes/`, or in `denote/notes:folders`; there is no database, and any other program may change the files.

After `(keys:bind! keys:global "C-c n" denote:keymap)`, `C-c n n` makes a note, `f` finds one by title, keyword or date, `s` searches their text, `d` lists them, `b` shows what links here, `l` inserts a link (or type `[[`), `r` renames with a preview of every change, `+` and `-` change keywords, `j` opens today's journal note and `c` adds a line to it without leaving your place. In the list, `/` filters as you type, `s` then `d`, `t`, `k` or `f` sorts, `m` marks, `R`, `+` and `-` rename or keyword the marked notes and `L` links them into a note. In a note `C-c C-o` or a click follows a link; a link to a note that is gone is drawn dashed. `C-c n r` in dired and the file tree renames the marked files, and dired colours the parts of the names.

`denote/panel:buffer` is the panel of the links of the note you are in, for a sidebar, and `denote/picker:buffer-source` offers the open notes in `C-x b` (`n` to narrow):

```scheme
(use-plugin denote
  (config
    (keys:bind! keys:global "C-c n" denote:keymap)
    (sidebar:add! "Links" 'references denote/panel:buffer)
    (options:set! buffer-picker:sources (append (buffer-picker:sources) (list denote/picker:buffer-source)))))
```

Searching needs `rg`, as `grep` does.
