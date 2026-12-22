# git-changes

Source control in a panel: the repository's changed files in groups, Merge, Staged, Changes and Untracked. `s` stages, `u` unstages and `k` discards the file at point, the marked files or a whole group, as the buttons on each row do for that file; `S` stages everything and `U` unstages it; `RET` or a click shows a file's diff, `o` opens the file and `c` commits. It follows the file you are editing to its repository. A second view, the graph, shows the commits of the current branch and its upstream, with `git-log`'s keys and buttons to fetch, pull and push.

```scheme
(use-plugin git-changes
  (config
    (sidebar:add! "Source Control" 'source-control git-changes:buffer (sidebar:collapsed git-changes:graph))))
```
