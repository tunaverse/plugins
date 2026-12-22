# git-changes

Source control in a panel: the repository's changed files in groups, Merge, Staged, Changes and Untracked, as a list or as a tree of folders. `s` stages, `u` unstages and `k` discards the file at point, the marked files, a folder or a whole group, and so do the buttons a row shows under the pointer and at point; `S` stages everything and `U` unstages it. `RET` or a click shows a file's diff, `o` opens the file, `v` turns the list into a tree, `c` commits and `?` shows the other Git commands. The panel's icon counts the changes. It follows the file you are editing to its repository, and what other programs do there. A second view, the graph, shows the commits of the current branch and its upstream, with `git-log`'s keys and buttons to fetch, pull and push.

```scheme
(use-plugin git-changes
  (config
    (sidebar:add! "Source Control" 'source-control git-changes:buffer (sidebar:collapsed git-changes:graph))))
```
